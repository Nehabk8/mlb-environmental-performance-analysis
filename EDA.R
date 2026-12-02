# ============================================================
# DS 5110 - Environmental Influences on MLB Performance
# Script: eda_statcast.R
#
# Purpose: Exploratory data analysis of cleaned 2021-2025 Statcast data.
#
# Input:  data/processed/statcast_clean_<year>.rds
# Output: output/figures/*.png, output/season_eda_summary.csv
# ============================================================

library(tidyverse)


# 1. Locate Cleaned Season Files

processed_files <- sort(list.files(
  "data/processed",
  pattern = "^statcast_clean_202[1-5]\\.rds$",
  full.names = TRUE
))

if (length(processed_files) == 0) {
  stop("No cleaned RDS files found in data/processed/. Run clean_statcast.R first.")
}

validation_file <- "data/processed/cleaning_validation_summary.csv"
if (file.exists(validation_file)) {
  validation_summary <- read_csv(validation_file, show_col_types = FALSE)
  print(validation_summary, width = Inf)
}

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)


# 2. Helper to Engineer EDA Features Within a Season

# Pitch descriptions that count as a swing.
swing_descriptions <- c(
  "hit_into_play", "foul", "foul_tip", "foul_bunt",
  "swinging_strike", "swinging_strike_blocked",
  "missed_bunt", "bunt_foul_tip", "foul_pitchout", "swinging_pitchout"
)

add_eda_features <- function(df) {
  
  # Columns added to Statcast in later seasons may be absent from
  # older files; create them as NA so every season has the same shape.
  if (!"bat_speed" %in% names(df)) df$bat_speed <- NA_real_
  if (!"n_thruorder_pitcher" %in% names(df)) df$n_thruorder_pitcher <- NA_integer_
  
  df %>%
    mutate(
      batting_context = if_else(inning_topbot == "Top", "Away", "Home"),
      pitching_context = if_else(inning_topbot == "Top", "Home", "Away"),
      
      # bat_score/fld_score exist in every season (bat_score_diff does not).
      score_diff = bat_score - fld_score,
      late_and_close = if_else(
        inning >= 7 & abs(score_diff) <= 3,
        "High Leverage",
        "Standard"
      ),
      
      # Balls in play only: launch_speed is also recorded on fouls.
      in_play = coalesce(type == "X", FALSE),
      is_swing = description %in% swing_descriptions,
      
      # xwOBA is only defined for balls in play.
      woba_diff = if_else(
        in_play,
        woba_value - estimated_woba_using_speedangle,
        NA_real_
      ),
      is_hard_hit = in_play & coalesce(launch_speed >= 95, FALSE)
    )
}


# 3. Season-by-Season Summary (Memory-Safe)
season_eda_summary <- purrr::map_dfr(processed_files, function(f) {
  
  d <- readRDS(f) %>% add_eda_features()
  bip <- d %>% filter(in_play)
  
  out <- tibble(
    game_year = as.integer(str_extract(basename(f), "20[0-9]{2}")),
    total_pitches = nrow(d),
    swings = sum(d$is_swing),
    batted_balls = nrow(bip),
    pct_swings_with_bat_speed = mean(!is.na(d$bat_speed[d$is_swing])) * 100,
    mean_exit_velo = mean(bip$launch_speed, na.rm = TRUE),
    mean_launch_angle = mean(bip$launch_angle, na.rm = TRUE),
    mean_hit_distance = mean(bip$hit_distance_sc, na.rm = TRUE),
    hard_hit_pct = mean(bip$launch_speed >= 95, na.rm = TRUE) * 100,
    mean_woba_diff = mean(bip$woba_diff, na.rm = TRUE),
    mean_ff_speed = mean(
      d$release_speed[which(d$pitch_type == "FF")],
      na.rm = TRUE
    )
  )
  
  rm(d, bip)
  gc()
  out
})

print(season_eda_summary, width = Inf)
write_csv(season_eda_summary, "output/season_eda_summary.csv")


# 4. Home vs. Away Batted-Ball Summary (2024 Example Season)
df_2024 <- readRDS("data/processed/statcast_clean_2024.rds") %>%
  add_eda_features()

bip_2024 <- df_2024 %>% filter(in_play)

home_away_2024 <- bip_2024 %>%
  group_by(batting_context) %>%
  summarise(
    batted_balls = n(),
    mean_exit_velo = mean(launch_speed, na.rm = TRUE),
    mean_launch_angle = mean(launch_angle, na.rm = TRUE),
    mean_distance = mean(hit_distance_sc, na.rm = TRUE),
    woba_on_contact = mean(woba_value, na.rm = TRUE),
    xwoba_on_contact = mean(estimated_woba_using_speedangle, na.rm = TRUE),
    woba_residual = mean(woba_diff, na.rm = TRUE),
    .groups = "drop"
  )

print(home_away_2024, width = Inf)


# 5. Starter Visualizations (2024 Sample)
# Plot 1: Ballpark carry for hard-hit fly balls & line drives
p1 <- bip_2024 %>%
  filter(
    home_team %in% c("COL", "SEA", "SF", "NYY", "BOS"),
    bb_type %in% c("fly_ball", "line_drive"),
    is_hard_hit,
    !is.na(hit_distance_sc)
  ) %>%
  ggplot(aes(x = launch_speed, y = hit_distance_sc, color = home_team)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 1.1) +
  labs(
    title = "Projected Distance vs. Exit Velocity by Home Ballpark (2024)",
    subtitle = "Hard-hit fly balls and line drives (exit velocity >= 95 mph)",
    x = "Exit Velocity (mph)",
    y = "Projected Distance (ft)",
    color = "Home Team"
  ) +
  theme_minimal()

print(p1)
ggsave("output/figures/distance_vs_ev_by_park_2024.png", p1,
       width = 8, height = 5, dpi = 300)

# Plot 2: 4-seam velocity by times through the order.
# Restricted to pitcher-games that reached a third time through the
# order, so relievers (who mostly appear in TTO 1) don't skew the comparison.
p2 <- df_2024 %>%
  filter(pitch_type == "FF", !is.na(n_thruorder_pitcher), !is.na(release_speed)) %>%
  group_by(game_pk, pitcher) %>%
  filter(max(n_thruorder_pitcher) >= 3) %>%
  ungroup() %>%
  filter(n_thruorder_pitcher <= 3) %>%
  ggplot(aes(
    x = factor(n_thruorder_pitcher),
    y = release_speed,
    fill = pitching_context
  )) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.15) +
  labs(
    title = "4-Seam Fastball Velocity by Times Through Order (2024)",
    subtitle = "Pitchers who faced the lineup at least three times in a game",
    x = "Times Through the Order",
    y = "Release Speed (mph)",
    fill = "Pitcher Context"
  ) +
  theme_minimal()

print(p2)
ggsave("output/figures/ff_velo_by_tto_2024.png", p2,
       width = 8, height = 5, dpi = 300)

# Plot 3: Mean (wOBA - xwOBA) on contact by home ballpark
p3 <- bip_2024 %>%
  filter(!is.na(woba_diff), !is.na(home_team)) %>%
  group_by(home_team) %>%
  summarise(
    mean_woba_diff = mean(woba_diff),
    n_events = n(),
    .groups = "drop"
  ) %>%
  filter(n_events >= 500) %>%
  ggplot(aes(
    x = reorder(home_team, mean_woba_diff),
    y = mean_woba_diff,
    fill = mean_woba_diff > 0
  )) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  labs(
    title = "Realized vs. Expected wOBA on Contact by Home Ballpark (2024)",
    subtitle = "Positive values: actual wOBA exceeds xwOBA from exit velocity and launch angle",
    x = "Home Ballpark",
    y = "Mean (wOBA - xwOBA)"
  ) +
  theme_minimal()

print(p3)
ggsave("output/figures/woba_residual_by_park_2024.png", p3,
       width = 7, height = 8, dpi = 300)