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

validation_summary <- read_csv(
  "data/processed/cleaning_validation_summary.csv",
  show_col_types = FALSE
)
print(validation_summary, width = Inf)

# 2. Helper to Engineer EDA Features Within a Season
add_eda_features <- function(df) {
  df %>%
    mutate(
      batting_context = if_else(inning_topbot == "Top", "Away", "Home"),
      pitching_context = if_else(inning_topbot == "Top", "Home", "Away"),
      late_and_close = if_else(
        inning >= 7 & abs(bat_score_diff) <= 3,
        "High Leverage",
        "Standard"
      ),
      woba_diff = woba_value - estimated_woba_using_speedangle,
      is_hard_hit = launch_speed >= 95
    )
}

# 3. Season-by-Season Summary (Memory-Safe)
season_eda_summary <- purrr::map_dfr(processed_files, function(f) {
  d <- readRDS(f) %>% add_eda_features()
  
  out <- tibble(
    game_year = unique(d$game_year)[1],
    total_pitches = nrow(d),
    batted_balls = sum(!is.na(d$launch_speed)),
    pct_bat_speed_non_na = mean(!is.na(d$bat_speed)) * 100,
    mean_exit_velo = mean(d$launch_speed, na.rm = TRUE),
    mean_launch_angle = mean(d$launch_angle, na.rm = TRUE),
    mean_hit_distance = mean(d$hit_distance_sc, na.rm = TRUE),
    mean_woba_diff = mean(d$woba_diff, na.rm = TRUE),
    mean_ff_speed = mean(d$release_speed[d$pitch_type == "FF"], na.rm = TRUE)
  )
  
  rm(d)
  gc()
  out
})

print(season_eda_summary, width = Inf)

# 4. Home vs. Away Batted-Ball Summary (Using 2024 as Example Season)
df_2024 <- readRDS("data/processed/statcast_clean_2024.rds") %>%
  add_eda_features()

home_away_2024 <- df_2024 %>%
  filter(!is.na(launch_speed)) %>%
  group_by(batting_context) %>%
  summarise(
    batted_balls = n(),
    mean_exit_velo = mean(launch_speed, na.rm = TRUE),
    mean_launch_angle = mean(launch_angle, na.rm = TRUE),
    mean_distance = mean(hit_distance_sc, na.rm = TRUE),
    actual_woba = mean(woba_value, na.rm = TRUE),
    expected_woba = mean(estimated_woba_using_speedangle, na.rm = TRUE),
    woba_residual = mean(woba_diff, na.rm = TRUE),
    .groups = "drop"
  )

print(home_away_2024, width = Inf)

# 5. Starter Visualizations (2024 Sample)
# Plot 1: Ballpark carry across selected venues for hard-hit fly balls & line drives
df_2024 %>%
  filter(
    home_team %in% c("COL", "SEA", "SF", "NYY", "BOS"),
    bb_type %in% c("fly_ball", "line_drive"),
    is_hard_hit
  ) %>%
  ggplot(aes(x = launch_speed, y = hit_distance_sc, color = home_team)) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
  labs(
    title = "Projected Distance vs. Exit Velocity by Home Ballpark (2024)",
    subtitle = "Hard-hit fly balls and line drives (exit velocity >= 95 mph)",
    x = "Exit Velocity (mph)",
    y = "Projected Distance (ft)",
    color = "Home Team"
  ) +
  theme_minimal()

# Plot 2: 4-seam fastball velocity by times through the order and home/away context
df_2024 %>%
  filter(
    pitch_type == "FF",
    !is.na(n_thruorder_pitcher),
    n_thruorder_pitcher <= 3
  ) %>%
  ggplot(aes(
    x = factor(n_thruorder_pitcher),
    y = release_speed,
    fill = pitching_context
  )) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.15) +
  labs(
    title = "4-Seam Fastball Velocity by Times Through Order (2024)",
    x = "Times Through the Order",
    y = "Release Speed (mph)",
    fill = "Pitcher Context"
  ) +
  theme_minimal()

# Plot 3: Mean (wOBA - xwOBA) by home stadium
df_2024 %>%
  filter(!is.na(woba_diff), !is.na(home_team)) %>%
  group_by(home_team) %>%
  summarise(
    mean_woba_diff = mean(woba_diff, na.rm = TRUE),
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
    title = "Realized vs. Expected wOBA by Home Ballpark (2024)",
    subtitle = "Positive values indicate higher actual wOBA than xwOBA from contact quality alone",
    x = "Home Ballpark",
    y = "Mean (wOBA - xwOBA)"
  ) +
  theme_minimal()