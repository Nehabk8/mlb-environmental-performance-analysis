# EDA 2 (visuals)
# DS 5110 - Environmental Influences on MLB Performance
# Script: home_away_outcomes.R
# Compares home vs. away batter outcomes, 2021-2025:
#   A. Batted-ball distance (raw and contact-adjusted)
#   B. Strikeout rate (by season, inning, and ballpark)
#   C. Outcome mix, plate discipline, contact quality, wOBA vs. xwOBA, HR spray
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

# 1. Event definitions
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

# 2. Load and reduce each season (memory-safe)
processed_files <- sort(list.files("data/processed",
                                   pattern = "^statcast_clean_202[1-5]\\.rds$",
                                   full.names = TRUE))
if (length(processed_files) == 0) {
  stop("No cleaned RDS files in data/processed/. Check getwd() and run clean_statcast.R first.")}

required_cols <- c("game_year", "home_team", "inning", "inning_topbot", "stand",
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
    select(game_year, home_team, batting_context, inning, stand, events, woba_value, woba_denom)
  
  # Balls in play only (type "X"); fouls excluded.
  bip <- d %>%
    filter(type == "X") %>%
    select(game_year, home_team, batting_context, stand, events, bb_type, launch_speed,
           launch_angle, launch_speed_angle, hit_distance_sc, hc_x, hc_y, woba_value,
           estimated_woba_using_speedangle)
  
  discipline <- d %>%
    mutate(is_swing = description %in% swing_descriptions,
           is_whiff = description %in% whiff_descriptions,
           in_zone = zone %in% 1:9, out_zone = zone %in% 11:14) %>%
    group_by(game_year, batting_context) %>%
    summarise(swings = sum(is_swing), whiffs = sum(is_whiff),
              zone_pitches = sum(in_zone), zone_swings = sum(in_zone & is_swing),
              chase_opps = sum(out_zone), chases = sum(out_zone & is_swing),
              .groups = "drop")
  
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

# 3. Overall home vs. away summary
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

# A. HITTING DISTANCE

# A1. Distance distributions for fly balls and line drives
p_a1 <- bip %>%
  filter(bb_type %in% c("fly_ball", "line_drive"), !is.na(hit_distance_sc)) %>%
  mutate(bb_type = recode(bb_type, fly_ball = "Fly balls", line_drive = "Line drives")) %>%
  ggplot(aes(x = hit_distance_sc, fill = batting_context)) +
  geom_density(alpha = 0.4, color = NA) +
  facet_wrap(~ bb_type) +
  scale_fill_manual(values = context_colors) +
  labs(title = "Batted-Ball Distance: Home vs. Away Batters (2021-2025)",
       x = "Projected Distance (ft)", y = "Density", fill = "Batting")
save_plot(p_a1, "A1_distance_density")

# A2. Mean distance by batted-ball type
distance_by_type <- bip %>%
  filter(!is.na(hit_distance_sc), !is.na(bb_type)) %>%
  group_by(bb_type, batting_context) %>%
  summarise(n = n(), mean_distance = mean(hit_distance_sc),
            se = sd(hit_distance_sc) / sqrt(n), .groups = "drop")
print(distance_by_type)

p_a2 <- distance_by_type %>%
  mutate(bb_type = str_to_title(str_replace(bb_type, "_", " "))) %>%
  ggplot(aes(x = bb_type, y = mean_distance, fill = batting_context)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_errorbar(aes(ymin = mean_distance - 1.96 * se, ymax = mean_distance + 1.96 * se),
                position = position_dodge(0.8), width = 0.2) +
  scale_fill_manual(values = context_colors) +
  labs(title = "Mean Projected Distance by Batted-Ball Type",
       subtitle = "Error bars show 95% confidence intervals",
       x = NULL, y = "Mean Distance (ft)", fill = "Batting")
save_plot(p_a2, "A2_distance_by_bb_type")

# A3. Contact-adjusted distance ("carry"): each ball's distance minus the
# mean for balls at the same exit velocity and launch angle (2-unit bins)
# in the same season. Positive = farther than typical for how it was hit.
carry <- bip %>%
  filter(!is.na(hit_distance_sc), !is.na(launch_speed), !is.na(launch_angle),
         between(launch_angle, 10, 50)) %>%
  mutate(ev_bin = floor(launch_speed / 2), la_bin = floor(launch_angle / 2)) %>%
  group_by(game_year, ev_bin, la_bin) %>%
  mutate(n_bin = n(), dist_resid = hit_distance_sc - mean(hit_distance_sc)) %>%
  ungroup() %>%
  filter(n_bin >= 20)

p_a3 <- carry %>%
  group_by(game_year, batting_context) %>%
  summarise(n = n(), mean_resid = mean(dist_resid),
            se = sd(dist_resid) / sqrt(n), .groups = "drop") %>%
  ggplot(aes(x = factor(game_year), y = mean_resid, color = batting_context)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_pointrange(aes(ymin = mean_resid - 1.96 * se, ymax = mean_resid + 1.96 * se),
                  position = position_dodge(0.4)) +
  scale_color_manual(values = context_colors) +
  labs(title = "Contact-Adjusted Distance: Home vs. Away",
       subtitle = "Distance relative to balls with the same exit velocity and launch angle (10-50 deg)",
       x = "Season", y = "Distance Residual (ft)", color = "Batting")
save_plot(p_a3, "A3_contact_adjusted_distance")

# B. STRIKEOUTS

# B1. Strikeout rate by season
k_by_season <- pa %>%
  group_by(game_year, batting_context) %>%
  summarise(x = sum(is_k), n = n(), .groups = "drop") %>%
  add_rate_ci()
print(k_by_season)

p_b1 <- k_by_season %>%
  ggplot(aes(x = factor(game_year), y = rate, color = batting_context, group = batting_context)) +
  geom_line(position = position_dodge(0.3)) +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(0.3)) +
  scale_color_manual(values = context_colors) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 0.1)) +
  labs(title = "Strikeout Rate: Home vs. Away Batters",
       subtitle = "Strikeouts per plate appearance, 95% confidence intervals",
       x = "Season", y = "K%", color = "Batting")
save_plot(p_b1, "B1_k_rate_by_season")

# B2. Strikeout rate by inning. The home team doesn't bat in the bottom
# of the 9th when leading, so 9th-inning home PAs are a selected sample.
p_b2 <- pa %>%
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
       subtitle = "Bottom-9th home PAs only occur when the home team is tied or trailing",
       x = "Inning", y = "K%", color = "Batting", fill = "Batting")
save_plot(p_b2, "B2_k_rate_by_inning")

# B3. Home-minus-away K% gap at each ballpark. Positive = home batters
# strike out more than visitors there. Mixes home-field effects with the
# home roster's own strikeout tendencies.
k_by_park <- pa %>%
  group_by(home_team, batting_context) %>%
  summarise(x = sum(is_k), n = n(), .groups = "drop") %>%
  add_rate_ci() %>%
  select(home_team, batting_context, rate, se) %>%
  pivot_wider(names_from = batting_context, values_from = c(rate, se)) %>%
  mutate(gap_pp = (rate_Home - rate_Away) * 100,
         gap_se = sqrt(se_Home^2 + se_Away^2) * 100)

p_b3 <- k_by_park %>%
  ggplot(aes(x = reorder(home_team, gap_pp), y = gap_pp, fill = gap_pp > 0)) +
  geom_col(show.legend = FALSE) +
  geom_errorbar(aes(ymin = gap_pp - 1.96 * gap_se, ymax = gap_pp + 1.96 * gap_se), width = 0.3) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(values = c(`TRUE` = "#D1495B", `FALSE` = "#1B6CA8")) +
  labs(title = "Home-Minus-Away Strikeout Rate by Ballpark (2021-2025)",
       subtitle = "Positive: home batters strike out more often than visitors at that park",
       x = "Home Ballpark", y = "K% Gap (percentage points)")
save_plot(p_b3, "B3_k_gap_by_park", width = 7, height = 9)

# C. OTHER BATTER OUTCOMES

# C1. How plate appearances end: home minus away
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

p_c1 <- outcome_diff %>%
  ggplot(aes(x = fct_rev(outcome), y = diff_pp, fill = diff_pp > 0)) +
  geom_col(show.legend = FALSE) +
  geom_errorbar(aes(ymin = diff_pp - 1.96 * se_pp, ymax = diff_pp + 1.96 * se_pp), width = 0.3) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(values = c(`TRUE` = "#1B6CA8", `FALSE` = "#D1495B")) +
  labs(title = "How Plate Appearances End: Home Minus Away",
       subtitle = "Blue = more common for home batters; red = more common for visitors",
       x = NULL, y = "Difference in Share of PAs (percentage points)")
save_plot(p_c1, "C1_outcome_mix_difference")

# Shared layout for the rate-by-season plots (C2, C3)
rate_plot <- function(df, title) {
  ggplot(df, aes(x = factor(game_year), y = rate, color = batting_context)) +
    geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(0.4)) +
    facet_wrap(~ metric, ncol = 1, scales = "free_y") +
    scale_color_manual(values = context_colors) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 0.1)) +
    labs(title = title, x = "Season", y = NULL, color = "Batting")}

rate_rows <- function(df, metric, num, den) {
  df %>% transmute(game_year, batting_context, metric = metric, x = {{ num }}, n = {{ den }})}

# C2. Plate discipline: chase, zone swing, and whiff rates
discipline_long <- bind_rows(
  rate_rows(discipline, "Chase rate (swings at pitches outside zone)", chases, chase_opps),
  rate_rows(discipline, "Zone swing rate", zone_swings, zone_pitches),
  rate_rows(discipline, "Whiff rate (misses per swing)", whiffs, swings)) %>%
  add_rate_ci()
save_plot(rate_plot(discipline_long, "Plate Discipline: Home vs. Away Batters"),
          "C2_plate_discipline", width = 8, height = 9)

# C3. Contact quality: hard-hit and barrel rates
contact_long <- bind_rows(
  bip %>% filter(!is.na(launch_speed)) %>%
    group_by(game_year, batting_context) %>%
    summarise(x = sum(launch_speed >= 95), n = n(), .groups = "drop") %>%
    mutate(metric = "Hard-hit rate (95+ mph)"),
  bip %>% filter(!is.na(launch_speed_angle)) %>%
    group_by(game_year, batting_context) %>%
    summarise(x = sum(launch_speed_angle == 6), n = n(), .groups = "drop") %>%
    mutate(metric = "Barrel rate")) %>%
  filter(n > 0) %>%
  add_rate_ci()
save_plot(rate_plot(contact_long, "Contact Quality on Balls in Play: Home vs. Away"),
          "C3_contact_quality", width = 8, height = 7)

# C4. wOBA - xwOBA on contact. Positive = more value than exit velocity
# and launch angle predict (park, defense, luck).
woba_resid_by_season <- bip %>%
  filter(!is.na(woba_value), !is.na(estimated_woba_using_speedangle)) %>%
  mutate(resid = woba_value - estimated_woba_using_speedangle) %>%
  group_by(game_year, batting_context) %>%
  summarise(n = n(), mean_resid = mean(resid), se = sd(resid) / sqrt(n), .groups = "drop")

if (nrow(woba_resid_by_season) > 0) {
  p_c4 <- woba_resid_by_season %>%
    ggplot(aes(x = factor(game_year), y = mean_resid, color = batting_context)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_pointrange(aes(ymin = mean_resid - 1.96 * se, ymax = mean_resid + 1.96 * se),
                    position = position_dodge(0.4)) +
    scale_color_manual(values = context_colors) +
    labs(title = "Realized vs. Expected wOBA on Contact",
         subtitle = "Mean (wOBA - xwOBA) on balls in play",
         x = "Season", y = "wOBA - xwOBA", color = "Batting")
  save_plot(p_c4, "C4_woba_minus_xwoba")}

# C5. Home run spray charts. hc_x/hc_y are image coordinates; converted
# to approximate feet with home plate at (0, 0).
hr_spray <- bip %>%
  filter(events == "home_run", !is.na(hc_x), !is.na(hc_y)) %>%
  mutate(x_ft = 2.5 * (hc_x - 125.42), y_ft = 2.5 * (198.27 - hc_y),
         stand = recode(stand, L = "Left-handed batters", R = "Right-handed batters"))
foul_lines <- tibble(x = 0, y = 0, xend = c(-250, 250), yend = c(250, 250))

if (nrow(hr_spray) > 0) {
  p_c5 <- hr_spray %>%
    ggplot(aes(x = x_ft, y = y_ft)) +
    geom_segment(data = foul_lines, aes(x = x, y = y, xend = xend, yend = yend),
                 inherit.aes = FALSE, color = "grey60") +
    geom_point(aes(color = batting_context), alpha = 0.08, size = 0.6) +
    facet_grid(stand ~ batting_context) +
    scale_color_manual(values = context_colors, guide = "none") +
    coord_fixed() +
    labs(title = "Home Run Landing Spots: Home vs. Away (2021-2025)",
         x = "Feet from center line", y = "Feet from home plate")
  save_plot(p_c5, "C5_hr_spray_chart", width = 8, height = 8)}

# 4. Statistical tests (Home minus Away). With this many PAs even tiny
# differences are "significant," so focus on effect size and intervals.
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