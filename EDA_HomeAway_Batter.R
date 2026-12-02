# EDA 2 (visuals)
# DS 5110 - Environmental Influences on MLB Performance
# Script: home_away_outcomes.R
# Compares home vs. away batter outcomes, 2021-2025: batted-ball distance,
# strikeout rate, outcome mix, plate discipline, contact quality,
# wOBA vs. xwOBA, and home run spray charts.
# Box plots are used where the spread across balls or batters is meaningful;
# the white diamond in each box marks the mean.
# Input:  data/processed/statcast_clean_<year>.rds
# Output: output/figures/home_away/*.png, output/home_away_summary.csv,
#         output/home_away_tests.csv
# Both teams bat in the same park every game, so overall home/away
# comparisons are already balanced across ballparks.

library(tidyverse)
theme_set(theme_minimal(base_size = 12))

fig_dir <- "output/figures/home_away"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
context_colors <- c(Home = "#1B6CA8", Away = "#D1495B")

save_plot <- function(p, name, width = 8, height = 5) {
  print(p)
  ggsave(file.path(fig_dir, paste0(name, ".png")), p,
         width = width, height = height, dpi = 300, bg = "white")}

# Proportion with a 95% normal-approximation CI (x successes out of n).
add_rate_ci <- function(df) {
  df %>% mutate(rate = x / n, se = sqrt(rate * (1 - rate) / n),
                lo = rate - 1.96 * se, hi = rate + 1.96 * se)}

# Shared box-plot layers: dodged boxes by home/away plus a white mean diamond.
box_layers <- function(show_outliers = TRUE) {
  list(geom_boxplot(width = 0.6, position = position_dodge(0.75),
                    outlier.shape = if (show_outliers) 19 else NA,
                    outlier.alpha = 0.2, outlier.size = 0.6),
       stat_summary(aes(group = batting_context), fun = mean, geom = "point",
                    shape = 23, size = 2.2, fill = "white", position = position_dodge(0.75)),
       scale_fill_manual(values = context_colors))}

# Rate only when the denominator is large enough to be meaningful.
rate_or_na <- function(x, n, min_n) if_else(n >= min_n, x / n, NA_real_)

# Event definitions
strikeout_events <- c("strikeout", "strikeout_double_play")
walk_events <- c("walk", "intent_walk")
# Events that did not end the batter's plate appearance.
non_pa_pattern <- paste(c("caught_stealing", "pickoff", "stolen_base", "truncated_pa",
                          "wild_pitch", "passed_ball", "runner_double_play",
                          "other_advance", "game_advisory"), collapse = "|")
babip_events <- c("single", "double", "triple", "field_out", "force_out",
                  "grounded_into_double_play", "double_play", "triple_play",
                  "fielders_choice", "fielders_choice_out", "field_error",
                  "sac_fly", "sac_fly_double_play")
swing_descriptions <- c("hit_into_play", "foul", "foul_tip", "foul_bunt",
                        "swinging_strike", "swinging_strike_blocked", "missed_bunt",
                        "bunt_foul_tip", "foul_pitchout", "swinging_pitchout")
whiff_descriptions <- c("swinging_strike", "swinging_strike_blocked",
                        "missed_bunt", "swinging_pitchout")

# Load and reduce each season (memory-safe)
processed_files <- sort(list.files("data/processed",
                                   pattern = "^statcast_clean_202[1-5]\\.rds$",
                                   full.names = TRUE))
if (length(processed_files) == 0) {
  stop("No cleaned RDS files in data/processed/. Check getwd() and run clean_statcast.R first.")}

required_cols <- c("game_date", "game_year", "home_team", "batter", "inning", "inning_topbot", "stand",
                   "events", "description", "zone", "type", "bb_type", "launch_speed",
                   "launch_angle", "hit_distance_sc", "woba_value", "woba_denom")
optional_cols <- c("launch_speed_angle", "hc_x", "hc_y", "estimated_woba_using_speedangle")

# Each season is reduced to three small tables so all five seasons
# of pitch-level data never sit in memory at once.
season_tables <- map(processed_files, function(f) {
  message("Reading ", basename(f))
  d <- readRDS(f)
  missing <- setdiff(required_cols, names(d))
  if (length(missing) > 0) stop("Missing in ", basename(f), ": ", paste(missing, collapse = ", "))
  for (col in setdiff(optional_cols, names(d))) d[[col]] <- NA_real_
  
  d <- d %>%
    select(all_of(c(required_cols, optional_cols))) %>%
    mutate(game_year = as.integer(game_year),
           batting_context = factor(if_else(inning_topbot == "Top", "Away", "Home"),
                                    levels = c("Home", "Away")),
           events = na_if(as.character(events), ""),
           description = as.character(description),
           type = as.character(type), zone = as.integer(zone))
  
  pa <- d %>%
    filter(!is.na(events), !str_detect(events, non_pa_pattern)) %>%
    select(game_date, game_year, home_team, batter, batting_context, inning, stand, events,
           woba_value, woba_denom)
  
  # Balls in play only (type "X"); fouls excluded.
  bip <- d %>%
    filter(type == "X") %>%
    select(game_date, game_year, batter, batting_context, stand, events, bb_type, launch_speed,
           launch_angle, launch_speed_angle, hit_distance_sc, hc_x, hc_y, woba_value,
           estimated_woba_using_speedangle)
  
  # Plate discipline counts per batter-season and home/away.
  discipline <- d %>%
    mutate(is_swing = description %in% swing_descriptions,
           is_whiff = description %in% whiff_descriptions,
           in_zone = zone %in% 1:9, out_zone = zone %in% 11:14) %>%
    group_by(game_year, batter, batting_context) %>%
    summarise(swings = sum(is_swing), whiffs = sum(is_whiff),
              zone_pitches = sum(in_zone), zone_swings = sum(in_zone & is_swing),
              chase_opps = sum(out_zone), chases = sum(out_zone & is_swing), .groups = "drop")
  
  rm(d); gc()
  list(pa = pa, bip = bip, discipline = discipline)})

pa <- bind_rows(map(season_tables, "pa"))
bip <- bind_rows(map(season_tables, "bip"))
discipline <- bind_rows(map(season_tables, "discipline"))
rm(season_tables); gc()

outcome_levels <- c("Strikeout", "Walk", "Hit by pitch", "Single", "Double",
                    "Triple", "Home run", "Out in play / other")
pa <- pa %>%
  mutate(outcome = case_when(events %in% strikeout_events ~ "Strikeout",
                             events %in% walk_events ~ "Walk",
                             events == "hit_by_pitch" ~ "Hit by pitch",
                             events == "single" ~ "Single",
                             events == "double" ~ "Double",
                             events == "triple" ~ "Triple",
                             events == "home_run" ~ "Home run",
                             TRUE ~ "Out in play / other"),
         outcome = factor(outcome, levels = outcome_levels),
         is_k = outcome == "Strikeout")

cat("Plate appearances:", nrow(pa), "\nBalls in play:", nrow(bip), "\n")

# Overall home vs. away summary
overall_summary <- pa %>%
  group_by(batting_context) %>%
  summarise(plate_appearances = n(),
            k_pct = mean(outcome == "Strikeout") * 100,
            bb_pct = mean(outcome == "Walk") * 100,
            hr_pct = mean(outcome == "Home run") * 100,
            woba = sum(woba_value, na.rm = TRUE) / sum(woba_denom, na.rm = TRUE),
            babip = sum(events %in% c("single", "double", "triple")) / sum(events %in% babip_events),
            .groups = "drop")
print(overall_summary, width = Inf)
write_csv(overall_summary, "output/home_away_summary.csv")

# HITTING DISTANCE

# Distance distributions for fly balls and line drives
p_density <- bip %>%
  filter(bb_type %in% c("fly_ball", "line_drive"), !is.na(hit_distance_sc)) %>%
  mutate(bb_type = recode(bb_type, fly_ball = "Fly balls", line_drive = "Line drives")) %>%
  ggplot(aes(x = hit_distance_sc, fill = batting_context)) +
  geom_density(alpha = 0.4, color = NA) +
  facet_wrap(~ bb_type) +
  scale_fill_manual(values = context_colors) +
  labs(title = "Batted-Ball Distance: Home vs. Away Batters (2021-2025)",
       x = "Projected Distance (ft)", y = "Density", fill = "Batting")
save_plot(p_density, "distance_density")

# Distance by batted-ball type (box plot of every ball in play)
p_dist <- bip %>%
  filter(!is.na(hit_distance_sc), !is.na(bb_type)) %>%
  mutate(bb_type = factor(str_to_title(str_replace(bb_type, "_", " ")),
                          levels = c("Ground Ball", "Line Drive", "Fly Ball", "Popup"))) %>%
  ggplot(aes(x = bb_type, y = hit_distance_sc, fill = batting_context)) +
  box_layers(show_outliers = FALSE) +
  labs(title = "Projected Distance by Batted-Ball Type",
       x = NULL, y = "Projected Distance (ft)", fill = "Batting")
save_plot(p_dist, "distance_by_bb_type")

# Contact-adjusted distance ("carry"): each ball's distance minus the mean
# for balls at the same exit velocity and launch angle (2-unit bins) in the
# same season, for launch angles of 10-50 degrees. Positive = farther than
# typical for how it was hit.
carry <- bip %>%
  filter(!is.na(hit_distance_sc), !is.na(launch_speed), !is.na(launch_angle),
         between(launch_angle, 10, 50)) %>%
  mutate(ev_bin = floor(launch_speed / 2), la_bin = floor(launch_angle / 2)) %>%
  group_by(game_year, ev_bin, la_bin) %>%
  mutate(n_bin = n(), dist_resid = hit_distance_sc - mean(hit_distance_sc)) %>%
  ungroup() %>%
  filter(n_bin >= 20)

p_carry <- carry %>%
  group_by(game_year, batting_context) %>%
  summarise(n = n(), mean_resid = mean(dist_resid),
            se = sd(dist_resid) / sqrt(n), .groups = "drop") %>%
  ggplot(aes(x = factor(game_year), y = mean_resid, color = batting_context)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_pointrange(aes(ymin = mean_resid - 1.96 * se, ymax = mean_resid + 1.96 * se),
                  position = position_dodge(0.4)) +
  scale_color_manual(values = context_colors) +
  labs(title = "Contact-Adjusted Distance: Home vs. Away",
       x = "Season", y = "Distance Residual (ft)", color = "Batting")
save_plot(p_carry, "contact_adjusted_distance")

# STRIKEOUTS

# Strikeout rate per batter-season (100+ PAs at home or on the road)
p_k_season <- pa %>%
  group_by(game_year, batter, batting_context) %>%
  summarise(n_pa = n(), k_rate = mean(is_k), .groups = "drop") %>%
  filter(n_pa >= 100) %>%
  ggplot(aes(x = factor(game_year), y = k_rate, fill = batting_context)) +
  box_layers() +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(title = "Batter Strikeout Rates: Home vs. Away",
       x = "Season", y = "K%", fill = "Batting")
save_plot(p_k_season, "k_rate_by_season")

# Strikeout rate by inning. The home team doesn't bat in the bottom of the
# 9th when leading, so 9th-inning home PAs are a selected sample.
p_k_inning <- pa %>%
  filter(inning <= 9) %>%
  group_by(inning, batting_context) %>%
  summarise(x = sum(is_k), n = n(), .groups = "drop") %>%
  add_rate_ci() %>%
  ggplot(aes(x = inning, y = rate, color = batting_context, fill = batting_context)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.2, color = NA) +
  geom_line(linewidth = 1) + geom_point() +
  scale_x_continuous(breaks = 1:9) +
  scale_color_manual(values = context_colors) +
  scale_fill_manual(values = context_colors) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 0.1)) +
  labs(title = "Strikeout Rate by Inning",
       x = "Inning", y = "K%", color = "Batting", fill = "Batting")
save_plot(p_k_inning, "k_rate_by_inning")

# Home-minus-away K% gap at each ballpark. Positive = home batters strike
# out more than visitors there. Mixes home-field effects with the home
# roster's own strikeout tendencies.
p_k_park <- pa %>%
  group_by(home_team, batting_context) %>%
  summarise(x = sum(is_k), n = n(), .groups = "drop") %>%
  add_rate_ci() %>%
  select(home_team, batting_context, rate, se) %>%
  pivot_wider(names_from = batting_context, values_from = c(rate, se)) %>%
  mutate(gap_pp = (rate_Home - rate_Away) * 100,
         gap_se = sqrt(se_Home^2 + se_Away^2) * 100) %>%
  ggplot(aes(x = reorder(home_team, gap_pp), y = gap_pp, fill = gap_pp > 0)) +
  geom_col(show.legend = FALSE) +
  geom_errorbar(aes(ymin = gap_pp - 1.96 * gap_se, ymax = gap_pp + 1.96 * gap_se), width = 0.3) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(values = c(`TRUE` = "#D1495B", `FALSE` = "#1B6CA8")) +
  labs(title = "Home-Minus-Away Strikeout Rate by Ballpark (2021-2025)",
       x = "Home Ballpark", y = "K% Gap (percentage points)")
save_plot(p_k_park, "k_gap_by_park", width = 7, height = 9)

# OTHER BATTER OUTCOMES

# How plate appearances end: home minus away share of PAs.
# Blue = more common for home batters; red = more common for visitors.
outcome_diff <- pa %>%
  count(batting_context, outcome) %>%
  group_by(batting_context) %>%
  mutate(n_pa = sum(n), share = n / n_pa) %>%
  ungroup() %>%
  select(-n) %>%
  pivot_wider(names_from = batting_context, values_from = c(share, n_pa)) %>%
  mutate(diff_pp = (share_Home - share_Away) * 100,
         se_pp = 100 * sqrt(share_Home * (1 - share_Home) / n_pa_Home +
                              share_Away * (1 - share_Away) / n_pa_Away))
print(outcome_diff, width = Inf)

p_outcomes <- outcome_diff %>%
  ggplot(aes(x = fct_rev(outcome), y = diff_pp, fill = diff_pp > 0)) +
  geom_col(show.legend = FALSE) +
  geom_errorbar(aes(ymin = diff_pp - 1.96 * se_pp, ymax = diff_pp + 1.96 * se_pp), width = 0.3) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(values = c(`TRUE` = "#1B6CA8", `FALSE` = "#D1495B")) +
  labs(title = "How Plate Appearances End: Home Minus Away",
       x = NULL, y = "Difference in Share of PAs (percentage points)")
save_plot(p_outcomes, "outcome_mix_difference")

# Shared layout for batter-season box plots by season
season_box <- function(df, title) {
  ggplot(df, aes(x = factor(game_year), y = value, fill = batting_context)) +
    box_layers() +
    facet_wrap(~ metric, ncol = 1, scales = "free_y") +
    scale_y_continuous(labels = scales::label_percent()) +
    labs(title = title, x = "Season", y = NULL, fill = "Batting")}

# Plate discipline per batter-season
discipline_long <- discipline %>%
  transmute(game_year, batting_context,
            `Chase rate (swings at pitches outside zone)` = rate_or_na(chases, chase_opps, 150),
            `Zone swing rate` = rate_or_na(zone_swings, zone_pitches, 150),
            `Whiff rate (misses per swing)` = rate_or_na(whiffs, swings, 100)) %>%
  pivot_longer(-c(game_year, batting_context), names_to = "metric", values_to = "value") %>%
  filter(!is.na(value))
save_plot(season_box(discipline_long, "Plate Discipline: Home vs. Away Batters"),
          "plate_discipline", width = 8, height = 9)

# Contact quality per batter-season (50+ balls in play)
contact_long <- bip %>%
  group_by(game_year, batter, batting_context) %>%
  summarise(n_bip = n(),
            `Hard-hit rate (95+ mph)` = mean(launch_speed >= 95, na.rm = TRUE),
            `Barrel rate` = mean(launch_speed_angle == 6, na.rm = TRUE),
            .groups = "drop") %>%
  filter(n_bip >= 50) %>%
  select(-batter, -n_bip) %>%
  pivot_longer(-c(game_year, batting_context), names_to = "metric", values_to = "value") %>%
  filter(is.finite(value))
save_plot(season_box(contact_long, "Contact Quality on Balls in Play: Home vs. Away"),
          "contact_quality", width = 8, height = 7)

# wOBA - xwOBA on contact. Positive = more value than exit velocity and
# launch angle predict (park, defense, luck).
woba_resid_by_season <- bip %>%
  filter(!is.na(woba_value), !is.na(estimated_woba_using_speedangle)) %>%
  mutate(resid = woba_value - estimated_woba_using_speedangle) %>%
  group_by(game_year, batting_context) %>%
  summarise(n = n(), mean_resid = mean(resid), se = sd(resid) / sqrt(n), .groups = "drop")

if (nrow(woba_resid_by_season) > 0) {
  p_woba <- woba_resid_by_season %>%
    ggplot(aes(x = factor(game_year), y = mean_resid, color = batting_context)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_pointrange(aes(ymin = mean_resid - 1.96 * se, ymax = mean_resid + 1.96 * se),
                    position = position_dodge(0.4)) +
    scale_color_manual(values = context_colors) +
    labs(title = "Realized vs. Expected wOBA on Contact",
         x = "Season", y = "wOBA - xwOBA", color = "Batting")
  save_plot(p_woba, "woba_minus_xwoba")}

# Home run spray charts. hc_x/hc_y are image coordinates; converted to
# approximate feet with home plate at (0, 0).
hr_spray <- bip %>%
  filter(events == "home_run", !is.na(hc_x), !is.na(hc_y)) %>%
  mutate(x_ft = 2.5 * (hc_x - 125.42), y_ft = 2.5 * (198.27 - hc_y),
         stand = recode(stand, L = "Left-handed batters", R = "Right-handed batters"))
foul_lines <- tibble(x = 0, y = 0, xend = c(-250, 250), yend = c(250, 250))

if (nrow(hr_spray) > 0) {
  p_spray <- hr_spray %>%
    ggplot(aes(x = x_ft, y = y_ft)) +
    geom_segment(data = foul_lines, aes(x = x, y = y, xend = xend, yend = yend),
                 inherit.aes = FALSE, color = "grey60") +
    geom_point(aes(color = batting_context), alpha = 0.08, size = 0.6) +
    facet_grid(stand ~ batting_context) +
    scale_color_manual(values = context_colors, guide = "none") +
    coord_fixed() +
    labs(title = "Home Run Landing Spots: Home vs. Away (2021-2025)",
         x = "Feet from center line", y = "Feet from home plate")
  save_plot(p_spray, "hr_spray_chart", width = 8, height = 8)}

# Statistical tests (Home minus Away). 
k_counts <- function(df) {
  df %>% group_by(batting_context) %>% summarise(x = sum(is_k), n = n(), .groups = "drop")}
k_tab <- k_counts(pa)
k_tab_1to8 <- k_counts(filter(pa, inning <= 8))  # sensitivity: drop 9th + extras

test_row <- function(metric, test) {
  tibble(metric = metric,
         home = unname(test$estimate[1]), away = unname(test$estimate[2]),
         difference = unname(test$estimate[1] - test$estimate[2]),
         ci_low = test$conf.int[1], ci_high = test$conf.int[2], p_value = test$p.value)}

home_away_tests <- bind_rows(
  test_row("Strikeout rate (all innings)", prop.test(k_tab$x, k_tab$n)),
  test_row("Strikeout rate (innings 1-8)", prop.test(k_tab_1to8$x, k_tab_1to8$n)),
  test_row("Contact-adjusted distance residual (ft)", t.test(dist_resid ~ batting_context, data = carry)),
  test_row("wOBA per PA", t.test(woba_value ~ batting_context,
                                 data = filter(pa, woba_denom == 1, !is.na(woba_value)))))
print(home_away_tests, width = Inf)
write_csv(home_away_tests, "output/home_away_tests.csv")

message("Home vs. away analysis complete. Figures saved to ", fig_dir)

# MONTHLY HOME VS. AWAY

# March games are grouped with April and October games with September,
# since only a few games fall in those months.
month_levels <- c("Apr", "May", "Jun", "Jul", "Aug", "Sep")
add_month <- function(df) {
  df %>% mutate(month = lubridate::month(as.Date(game_date)),
                month = factor(month.abb[pmin(pmax(month, 4), 9)], levels = month_levels))}

pa_month <- add_month(pa)
bip_month <- add_month(bip)
carry_month <- add_month(carry)

# Rate (x out of n) or mean of a numeric column, by month and home/away
monthly_rate <- function(df, success, label) {
  df %>% group_by(month, batting_context) %>%
    summarise(x = sum({{ success }}), n = n(), .groups = "drop") %>%
    add_rate_ci() %>% mutate(metric = label)}

monthly_mean <- function(df, var, label) {
  df %>% group_by(month, batting_context) %>%
    summarise(n = n(), rate = mean({{ var }}), se = sd({{ var }}) / sqrt(n), .groups = "drop") %>%
    mutate(lo = rate - 1.96 * se, hi = rate + 1.96 * se, metric = label)}

monthly_plot <- function(df, title, percent = TRUE) {
  p <- ggplot(df, aes(x = month, y = rate, color = batting_context, group = batting_context)) +
    geom_line(position = position_dodge(0.3)) +
    geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(0.3)) +
    facet_wrap(~ metric, ncol = 2, scales = "free_y") +
    scale_color_manual(values = context_colors) +
    labs(title = title, x = "Month", y = NULL, color = "Batting")
  if (percent) p <- p + scale_y_continuous(labels = scales::label_percent(accuracy = 0.1))
  p}

# Plate appearance outcomes and hard-hit rate by month
monthly_rates <- bind_rows(
  monthly_rate(pa_month, is_k, "Strikeout rate"),
  monthly_rate(pa_month, outcome == "Walk", "Walk rate"),
  monthly_rate(pa_month, outcome == "Home run", "Home run rate"),
  monthly_rate(filter(bip_month, !is.na(launch_speed)), launch_speed >= 95,
               "Hard-hit rate (95+ mph)"))
save_plot(monthly_plot(monthly_rates, "Batter Outcomes by Month: Home vs. Away"),
          "monthly_outcomes", width = 10, height = 7)

# wOBA and contact-adjusted distance by month. Distance residuals show
# whether balls carry farther than expected as the weather warms.
woba_month <- pa_month %>% filter(woba_denom == 1, !is.na(woba_value))
monthly_means <- bind_rows(
  monthly_mean(woba_month, woba_value, "wOBA"),
  monthly_mean(carry_month, dist_resid, "Contact-adjusted distance (ft)"))
save_plot(monthly_plot(monthly_means, "wOBA and Ball Carry by Month: Home vs. Away",
                       percent = FALSE), "monthly_woba_carry", width = 10, height = 4.5)

# Home-field advantage by month: home wOBA minus away wOBA
p_woba_gap <- monthly_mean(woba_month, woba_value, "wOBA") %>%
  select(month, batting_context, rate, se) %>%
  pivot_wider(names_from = batting_context, values_from = c(rate, se)) %>%
  mutate(gap = rate_Home - rate_Away, gap_se = sqrt(se_Home^2 + se_Away^2)) %>%
  ggplot(aes(x = month, y = gap, fill = gap > 0)) +
  geom_col(show.legend = FALSE) +
  geom_errorbar(aes(ymin = gap - 1.96 * gap_se, ymax = gap + 1.96 * gap_se), width = 0.25) +
  geom_hline(yintercept = 0) +
  scale_fill_manual(values = c(`TRUE` = "#1B6CA8", `FALSE` = "#D1495B")) +
  labs(title = "Home-Minus-Away wOBA by Month", x = "Month", y = "wOBA Gap (Home - Away)")
save_plot(p_woba_gap, "monthly_woba_gap")