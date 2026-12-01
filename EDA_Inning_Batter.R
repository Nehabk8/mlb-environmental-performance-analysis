# Looks at in-game and between-game fatigue for batters, 2021-2025:
#   F1-F2. Bat speed, swing length, and exit velocity by PA of the game
#          (compared with each batter's own season average)
#   F3-F5. Strikeouts, walks, discipline, and velocity faced by inning,
#          split by facing the starter vs. a reliever
#   F6.    wOBA by PA of the game
#   F7.    Days of rest before the game
# Input:  data/processed/statcast_clean_<year>.rds
# Output: output/figures/batter_fatigue/*.png, output/batter_fatigue_models.csv
# Late innings mean fresh relievers who throw harder, so pitcher type is
# tracked throughout to separate batter fatigue from who is pitching.

library(tidyverse)
theme_set(theme_minimal(base_size = 12))

fig_dir <- "output/figures/batter_fatigue"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
facing_colors <- c("Facing starter" = "#2A9D8F", "Facing reliever" = "#E76F51")

save_plot <- function(p, name, width = 8, height = 5) {
  print(p)
  ggsave(file.path(fig_dir, paste0(name, ".png")), p,
         width = width, height = height, dpi = 300, bg = "white")}

# Proportion with a 95% CI (x successes out of n).
add_rate_ci <- function(df) {
  df %>% mutate(est = x / n, se = sqrt(est * (1 - est) / n),
                lo = est - 1.96 * se, hi = est + 1.96 * se)}

# Mean of a numeric column with a 95% CI (use after group_by).
mean_ci <- function(df, var) {
  df %>%
    summarise(n = n(), est = mean({{ var }}), se = sd({{ var }}) / sqrt(n), .groups = "drop") %>%
    mutate(lo = est - 1.96 * se, hi = est + 1.96 * se)}

#  Event definitions
strikeout_events <- c("strikeout", "strikeout_double_play")
walk_events <- c("walk", "intent_walk")
non_pa_pattern <- paste(c("caught_stealing", "pickoff", "stolen_base", "truncated_pa",
                          "wild_pitch", "passed_ball", "runner_double_play",
                          "other_advance", "game_advisory"), collapse = "|")
swing_descriptions <- c("hit_into_play", "foul", "foul_tip", "foul_bunt",
                        "swinging_strike", "swinging_strike_blocked", "missed_bunt",
                        "bunt_foul_tip", "foul_pitchout", "swinging_pitchout")
whiff_descriptions <- c("swinging_strike", "swinging_strike_blocked",
                        "missed_bunt", "swinging_pitchout")
pa_labels <- c("1st", "2nd", "3rd", "4th", "5th+")
rest_levels <- c("0 days", "1 day", "2 days", "3-10 days")

#  Load and reduce each season (memory-safe)
processed_files <- sort(list.files("data/processed",
                                   pattern = "^statcast_clean_202[1-5]\\.rds$",
                                   full.names = TRUE))
if (length(processed_files) == 0) {
  stop("No cleaned RDS files in data/processed/. Check getwd() and run clean_statcast.R first.")}

required_cols <- c("game_pk", "game_year", "inning", "inning_topbot", "at_bat_number",
                   "pitch_number", "batter", "pitcher", "events", "description", "zone",
                   "type", "pitch_type", "release_speed", "launch_speed",
                   "woba_value", "woba_denom")
# Bat tracking and rest columns only exist for recent seasons.
optional_cols <- c("bat_speed", "swing_length", "batter_days_since_prev_game")

season_tables <- map(processed_files, function(f) {
  message("Reading ", basename(f))
  d <- readRDS(f)
  missing <- setdiff(required_cols, names(d))
  if (length(missing) > 0) stop("Missing in ", basename(f), ": ", paste(missing, collapse = ", "))
  for (col in setdiff(optional_cols, names(d))) d[[col]] <- NA_real_
  
  d <- d %>%
    select(all_of(c(required_cols, optional_cols))) %>%
    mutate(game_year = as.integer(game_year), events = na_if(as.character(events), ""),
           description = as.character(description), type = as.character(type),
           zone = as.integer(zone), pitch_type = as.character(pitch_type))
  
  # Starter = first pitcher used by the fielding team in each game.
  starters <- d %>%
    arrange(game_pk, inning_topbot, at_bat_number, pitch_number) %>%
    distinct(game_pk, inning_topbot, .keep_all = TRUE) %>%
    select(game_pk, inning_topbot, starter = pitcher)
  
  d <- d %>%
    left_join(starters, by = c("game_pk", "inning_topbot")) %>%
    group_by(game_pk, batter) %>%
    mutate(pa_number = dense_rank(at_bat_number)) %>%   # batter's 1st, 2nd, ... PA of the game
    ungroup() %>%
    mutate(facing = factor(if_else(pitcher == starter, "Facing starter", "Facing reliever"),
                           levels = names(facing_colors)),
           pa_group = factor(pmin(pa_number, 5), levels = 1:5, labels = pa_labels),
           rest_group = case_when(batter_days_since_prev_game == 0 ~ "0 days",
                                  batter_days_since_prev_game == 1 ~ "1 day",
                                  batter_days_since_prev_game == 2 ~ "2 days",
                                  between(batter_days_since_prev_game, 3, 10) ~ "3-10 days"),
           rest_group = factor(rest_group, levels = rest_levels))
  
  keys <- c("game_year", "batter", "inning", "facing", "pa_group", "rest_group")
  
  pa <- d %>%
    filter(!is.na(events), !str_detect(events, non_pa_pattern)) %>%
    transmute(across(all_of(keys)), is_k = events %in% strikeout_events,
              is_bb = events %in% walk_events, woba_value, woba_denom)
  
  bip <- d %>%
    filter(type == "X", !is.na(launch_speed)) %>%
    select(all_of(keys), launch_speed)
  
  # Bat speed under 50 mph is mostly bunts and checked swings.
  swings <- d %>%
    filter(!is.na(bat_speed), bat_speed >= 50) %>%
    select(all_of(keys), bat_speed, swing_length)
  
  discipline <- d %>%
    filter(inning <= 9) %>%
    mutate(is_swing = description %in% swing_descriptions,
           is_whiff = description %in% whiff_descriptions,
           in_zone = zone %in% 1:9, out_zone = zone %in% 11:14) %>%
    group_by(inning, facing) %>%
    summarise(swings = sum(is_swing), whiffs = sum(is_whiff),
              chase_opps = sum(out_zone), chases = sum(out_zone & is_swing), .groups = "drop")
  
  ff <- d %>%
    filter(pitch_type == "FF", !is.na(release_speed), inning <= 9) %>%
    select(inning, facing, release_speed)
  
  rm(d); gc()
  list(pa = pa, bip = bip, swings = swings, discipline = discipline, ff = ff)})

pa <- bind_rows(map(season_tables, "pa"))
bip <- bind_rows(map(season_tables, "bip"))
swings <- bind_rows(map(season_tables, "swings"))
ff <- bind_rows(map(season_tables, "ff"))
discipline <- bind_rows(map(season_tables, "discipline")) %>%
  group_by(inning, facing) %>%
  summarise(across(everything(), sum), .groups = "drop")
rm(season_tables); gc()

# Within-batter deviations: each value minus that batter's own season
# average, so comparisons aren't driven by which hitters bat late.
# Batter-seasons with little data are dropped.
bip <- bip %>%
  group_by(batter, game_year) %>%
  filter(n() >= 50) %>%
  mutate(ev_dev = launch_speed - mean(launch_speed)) %>%
  ungroup()

swings <- swings %>%
  group_by(batter, game_year) %>%
  filter(n() >= 50) %>%
  mutate(bat_speed_dev = bat_speed - mean(bat_speed),
         swing_length_dev = swing_length - mean(swing_length, na.rm = TRUE)) %>%
  ungroup()

cat("Plate appearances:", nrow(pa), "\nBalls in play:", nrow(bip),
    "\nTracked swings:", nrow(swings), "\n")

# Shared layout: estimate by PA of the game, colored by pitcher faced.
pa_plot <- function(df, title, subtitle, y_lab, zero_line = TRUE) {
  ggplot(df, aes(x = pa_group, y = est, color = facing)) +
    {if (zero_line) geom_hline(yintercept = 0, linetype = "dashed", color = "grey50")} +
    geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(0.4)) +
    scale_color_manual(values = facing_colors) +
    labs(title = title, subtitle = subtitle, x = "Batter's PA of the Game",
         y = y_lab, color = NULL)}

# Shared layout: rate by inning, colored by pitcher faced.
inning_plot <- function(df, title, subtitle = NULL) {
  ggplot(df, aes(x = inning, y = est, color = facing, fill = facing)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.2, color = NA) +
    geom_line(linewidth = 1) + geom_point() +
    facet_wrap(~ metric, ncol = 1, scales = "free_y") +
    scale_x_continuous(breaks = 1:9) +
    scale_color_manual(values = facing_colors) +
    scale_fill_manual(values = facing_colors) +
    labs(title = title, subtitle = subtitle, x = "Inning", y = NULL, color = NULL, fill = NULL)}

#  Bat speed and swing length by PA of the game
if (nrow(swings) > 0) {
  swing_by_pa <- bind_rows(
    swings %>% group_by(pa_group, facing) %>% mean_ci(bat_speed_dev) %>%
      mutate(metric = "Bat speed (mph)"),
    swings %>% filter(!is.na(swing_length_dev)) %>% group_by(pa_group, facing) %>%
      mean_ci(swing_length_dev) %>% mutate(metric = "Swing length (ft)")) %>%
    filter(n >= 200)
  
  p_f1 <- pa_plot(swing_by_pa, "Swing Mechanics Across a Batter's Game",
                  "Difference from each batter's own season average (bat tracking seasons only)",
                  "Difference from Batter Average") +
    facet_wrap(~ metric, ncol = 1, scales = "free_y")
  save_plot(p_f1, "F1_swing_by_pa_number", height = 7)}

#  Exit velocity by PA of the game
p_f2 <- bip %>%
  group_by(pa_group, facing) %>% mean_ci(ev_dev) %>% filter(n >= 200) %>%
  pa_plot("Exit Velocity Across a Batter's Game",
          "Balls in play; difference from each batter's own season average",
          "Exit Velocity Difference (mph)")
save_plot(p_f2, "F2_exit_velo_by_pa_number")

#  Strikeout and walk rates by inning
pa_by_inning <- bind_rows(
  pa %>% filter(inning <= 9) %>% group_by(inning, facing) %>%
    summarise(x = sum(is_k), n = n(), .groups = "drop") %>% mutate(metric = "Strikeout rate"),
  pa %>% filter(inning <= 9) %>% group_by(inning, facing) %>%
    summarise(x = sum(is_bb), n = n(), .groups = "drop") %>% mutate(metric = "Walk rate")) %>%
  filter(n >= 200) %>%
  add_rate_ci()

p_f3 <- inning_plot(pa_by_inning, "Strikeouts and Walks by Inning",
                    "Points with fewer than 200 PAs are hidden") +
  scale_y_continuous(labels = scales::label_percent(accuracy = 0.1))
save_plot(p_f3, "F3_k_bb_by_inning", height = 7)

# Whiff and chase rates by inning
discipline_long <- bind_rows(
  discipline %>% transmute(inning, facing, metric = "Whiff rate (misses per swing)",
                           x = whiffs, n = swings),
  discipline %>% transmute(inning, facing, metric = "Chase rate (swings outside zone)",
                           x = chases, n = chase_opps)) %>%
  filter(n >= 200) %>%
  add_rate_ci()

p_f4 <- inning_plot(discipline_long, "Plate Discipline by Inning") +
  scale_y_continuous(labels = scales::label_percent(accuracy = 0.1))
save_plot(p_f4, "F4_discipline_by_inning", height = 7)

#  Four-seam velocity batters face by inning (the reliever confound)
p_f5 <- ff %>%
  group_by(inning, facing) %>% mean_ci(release_speed) %>% filter(n >= 200) %>%
  mutate(metric = "Four-seam fastball velocity faced (mph)") %>%
  inning_plot("Fastball Velocity Faced by Inning")
save_plot(p_f5, "F5_velocity_faced_by_inning")

#  wOBA by PA of the game (mean wOBA value per wOBA-eligible PA)
p_f6 <- pa %>%
  filter(woba_denom == 1, !is.na(woba_value)) %>%
  group_by(pa_group, facing) %>% mean_ci(woba_value) %>% filter(n >= 200) %>%
  pa_plot("wOBA Across a Batter's Game",
          "wOBA",
          zero_line = FALSE)
save_plot(p_f6, "F6_woba_by_pa_number")

# Days of rest before the game
rest_long <- bind_rows(
  swings %>% filter(!is.na(rest_group)) %>% group_by(rest_group) %>%
    mean_ci(bat_speed_dev) %>% mutate(metric = "Bat speed vs. batter average (mph)"),
  bip %>% filter(!is.na(rest_group)) %>% group_by(rest_group) %>%
    mean_ci(ev_dev) %>% mutate(metric = "Exit velocity vs. batter average (mph)"),
  pa %>% filter(!is.na(rest_group)) %>% group_by(rest_group) %>%
    summarise(x = sum(is_k), n = n(), .groups = "drop") %>% add_rate_ci() %>%
    mutate(metric = "Strikeout rate")) %>%
  filter(n >= 200)

if (nrow(rest_long) > 0) {
  p_f7 <- rest_long %>%
    ggplot(aes(x = rest_group, y = est)) +
    geom_pointrange(aes(ymin = lo, ymax = hi), color = "darkblue") +
    facet_wrap(~ metric, ncol = 1, scales = "free_y") +
    labs(title = "Batter Outcomes by Days Since Previous Game",
         subtitle = "0 days = second game of a doubleheader; longer layoffs (>10 days) excluded",
         x = "Days Since Batter's Previous Game", y = NULL)
  save_plot(p_f7, "F7_rest_days", height = 8)}

#  change per additional PA in the game, with and without
# controlling for facing a reliever. Strikeout model is a linear
# probability model, so its slope is a change in K probability.
model_rows <- function(label, model) {
  ci <- confint(model)
  tibble(model = label, term = names(coef(model)), estimate = unname(coef(model)),
         ci_low = ci[, 1], ci_high = ci[, 2]) %>%
    filter(term != "(Intercept)")}

swings <- swings %>% mutate(pa_num = as.integer(pa_group))
bip <- bip %>% mutate(pa_num = as.integer(pa_group))
pa <- pa %>% mutate(pa_num = as.integer(pa_group))

fatigue_models <- bind_rows(
  model_rows("Exit velocity dev ~ PA number", lm(ev_dev ~ pa_num, data = bip)),
  model_rows("Exit velocity dev ~ PA number + facing", lm(ev_dev ~ pa_num + facing, data = bip)),
  model_rows("Strikeout ~ PA number + facing", lm(is_k ~ pa_num + facing, data = pa)))

if (nrow(swings) > 0) {
  fatigue_models <- bind_rows(
    model_rows("Bat speed dev ~ PA number", lm(bat_speed_dev ~ pa_num, data = swings)),
    model_rows("Bat speed dev ~ PA number + facing", lm(bat_speed_dev ~ pa_num + facing, data = swings)),
    fatigue_models)}

print(fatigue_models, width = Inf)
write_csv(fatigue_models, "output/batter_fatigue_models.csv")

message("Batter fatigue analysis complete. Figures saved to ", fig_dir)

## plot again 

# Rest days, with every outcome compared to the batter's own usual
pa_k <- pa %>%
  filter(!is.na(rest_group)) %>%
  group_by(batter, game_year) %>%
  filter(n() >= 100) %>%
  mutate(k_dev = (is_k - mean(is_k)) * 100) %>%   # percentage points
  ungroup()

rest_clear <- bind_rows(
  swings %>% filter(!is.na(rest_group)) %>% group_by(rest_group) %>% mean_ci(bat_speed_dev) %>%
    mutate(metric = "Bat speed\n(mph vs. batter's usual)"),
  bip %>% filter(!is.na(rest_group)) %>% group_by(rest_group) %>% mean_ci(ev_dev) %>%
    mutate(metric = "Exit velocity\n(mph vs. batter's usual)"),
  pa_k %>% group_by(rest_group) %>% mean_ci(k_dev) %>%
    mutate(metric = "Strikeout rate\n(% points vs. batter's usual)")) %>%
  mutate(clear = if_else(lo > 0 | hi < 0, "Clearly different from usual", "Within normal range"))

p_f7b <- ggplot(rest_clear, aes(x = rest_group, y = est, color = clear)) +
  geom_hline(yintercept = 0, linewidth = 0.8, color = "grey40") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15) +
  geom_point(size = 3) +
  facet_wrap(~ metric, nrow = 1, scales = "free_y") +
  scale_x_discrete(labels = c("0 days" = "Same day\n(doubleheader)", "1 day" = "1",
                              "2 days" = "2", "3-10 days" = "3-10")) +
  scale_color_manual(values = c("Clearly different from usual" = "darkorange",
                                "Within normal range" = "grey60")) +
  labs(title = "Does Rest Change How Batters Perform?",
       subtitle = "Each batter compared with their own season average; the line at 0 is their normal",
       x = "Days off before the game", y = "Difference from batter's usual", color = NULL) +
  theme(legend.position = "bottom")
save_plot(p_f7b, "F7b_rest_days_vs_usual", width = 10, height = 4.5)