# ------------------------------------------------------------
# DS 5110 - Pitcher Performance Modeling
# 1. Inspect Variables for Pitch Velocity Regression
# ------------------------------------------------------------

library(tidyverse)

# Load cleaned Statcast data for all five seasons (2021-2025)
years <- 2021:2025

files <- file.path(
  "data/processed",
  paste0("statcast_clean_", years, ".rds")
)

# Verify that all five files exist
stopifnot(all(file.exists(files)))

# Combine only the four-seam fastballs from all five seasons
df <- purrr::map_dfr(files, function(f) {
  season_data <- readRDS(f)
  
  season_data %>%
    filter(pitch_type == "FF") %>%
    select(
      game_pk, game_date, game_year, pitcher,
      pitch_type, release_speed, inning,
      inning_topbot, home_team, away_team,
      pitcher_days_since_prev_game
    )
})

cat("\nCombined dataset dimensions:\n")
print(dim(df))

cat("\nPitches by season:\n")
print(df %>% count(game_year))

# Variables needed for the initial model.
model_columns <- c(
  "game_pk",
  "game_date",
  "pitcher",
  "pitch_type",
  "release_speed",
  "inning",
  "inning_topbot",
  "home_team",
  "away_team",
  "pitcher_days_since_prev_game"
)

# Check column availability.
column_check <- tibble(
  variable = model_columns,
  available = model_columns %in% names(df)
)

print(column_check, n = Inf)

# Inspect missing values.
available_columns <- intersect(model_columns, names(df))

missing_summary <- df %>%
  summarise(
    across(
      all_of(available_columns),
      ~ sum(is.na(.x))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing_count"
  ) %>%
  mutate(
    missing_percent = round(
      100 * missing_count / nrow(df),
      2
    )
  )

cat("\nMissing Values:\n")
print(missing_summary, n = Inf)

# Inspect pitch types.
cat("\nMost Common Pitch Types:\n")
print(
  df %>%
    count(pitch_type, sort = TRUE) %>%
    head(10)
)

# Inspect pitch velocity distribution.
cat("\nPitch Velocity Summary:\n")
print(summary(df$release_speed))

# ------------------------------------------------------------
# 2. Prepare Four-Seam Fastball Modeling Data
# ------------------------------------------------------------

fastball_data <- df %>%
  filter(
    pitch_type == "FF",
    !is.na(release_speed),
    !is.na(pitcher),
    inning_topbot %in% c("Top", "Bot"),
    !is.na(inning),
    !is.na(game_date)
  ) %>%
  transmute(
    game_pk,
    game_year = factor(game_year),
    stadium = factor(home_team),
    pitcher = factor(pitcher),
    release_speed,
    inning,
    month = factor(format(as.Date(game_date), "%m")),
    pitching_context = factor(
      if_else(inning_topbot == "Top", "Home", "Away"),
      levels = c("Away", "Home")
    )
  )

# Check modeling dataset size.
cat("\nModeling data dimensions:\n")
print(dim(fastball_data))

# Check home and away observations.
cat("\nHome/Away fastball counts:\n")
print(fastball_data %>% count(pitching_context))

# Check monthly coverage.
cat("\nMonthly fastball counts:\n")
print(fastball_data %>% count(month))

# Check pitcher representation.
cat("\nUnique pitchers:\n")
print(n_distinct(fastball_data$pitcher))

# Check velocity distribution in the modeling subset.
cat("\nFastball velocity summary:\n")
print(summary(fastball_data$release_speed))


# ------------------------------------------------------------
# 3. Create Game-Level Training and Testing Sets
# ------------------------------------------------------------

set.seed(5110)

# Identify all unique games.
game_ids <- unique(fastball_data$game_pk)

# Randomly allocate 80% of games to training.
train_game_ids <- sample(
  game_ids,
  size = floor(0.8 * length(game_ids))
)

# Separate training and testing observations.
train_data <- fastball_data %>%
  filter(game_pk %in% train_game_ids)

test_data <- fastball_data %>%
  filter(!game_pk %in% train_game_ids)

# Confirm dataset sizes.
cat("\nTraining observations:\n")
print(nrow(train_data))

cat("\nTesting observations:\n")
print(nrow(test_data))

# Confirm no games appear in both datasets.
shared_games <- intersect(
  unique(train_data$game_pk),
  unique(test_data$game_pk)
)

cat("\nGames appearing in both sets:\n")
print(length(shared_games))

# Check whether the same pitchers appear in both sets.
cat("\nPitchers in training:\n")
print(n_distinct(train_data$pitcher))

cat("\nPitchers in testing:\n")
print(n_distinct(test_data$pitcher))

# Check for pitchers appearing only in testing.
new_pitchers <- setdiff(
  unique(as.character(test_data$pitcher)),
  unique(as.character(train_data$pitcher))
)

cat("\nPitchers appearing only in testing:\n")
print(length(new_pitchers))



# ------------------------------------------------------------
# 4. Evaluate Baseline Pitch Velocity Prediction
# ------------------------------------------------------------

# Compute mean training velocity.
baseline_velocity <- mean(train_data$release_speed)

# Predict the same training mean for every test pitch.
baseline_predictions <- rep(
  baseline_velocity,
  nrow(test_data)
)

# Calculate prediction errors.
baseline_rmse <- sqrt(
  mean((test_data$release_speed - baseline_predictions)^2)
)

baseline_mae <- mean(
  abs(test_data$release_speed - baseline_predictions)
)

# Display baseline results.
cat("\nBaseline Model Results:\n")

cat("Training mean velocity:",
    round(baseline_velocity, 3), "mph\n")

cat("Test RMSE:",
    round(baseline_rmse, 3), "mph\n")

cat("Test MAE:",
    round(baseline_mae, 3), "mph\n")



# ------------------------------------------------------------
# 5. Initial Pitch Velocity Regression
# ------------------------------------------------------------

velocity_model <- lm(
  release_speed ~ pitching_context + inning + month,
  data = train_data
)

# View regression results
summary(velocity_model)



# ------------------------------------------------------------
# 6. Evaluate Context Regression
# ------------------------------------------------------------

velocity_predictions <- predict(
  velocity_model,
  newdata = test_data
)

context_rmse <- sqrt(
  mean((test_data$release_speed - velocity_predictions)^2)
)

context_mae <- mean(
  abs(test_data$release_speed - velocity_predictions)
)

cat("\nContext Regression Test Results:\n")
cat("RMSE:", round(context_rmse, 3), "mph\n")
cat("MAE:", round(context_mae, 3), "mph\n")

cat("\nBaseline vs Regression:\n")
print(data.frame(
  Model = c("Baseline", "Context Regression"),
  RMSE = c(baseline_rmse, context_rmse),
  MAE = c(baseline_mae, context_mae)
))


# ------------------------------------------------------------
# 7. Stadium-Adjusted Pitch Velocity Regression
# ------------------------------------------------------------

stadium_model <- lm(
  release_speed ~ pitching_context + inning + month + stadium,
  data = train_data
)

# View regression results
summary(stadium_model)


# ------------------------------------------------------------
# 8. Evaluate Stadium-Adjusted Regression
# ------------------------------------------------------------

stadium_predictions <- predict(
  stadium_model,
  newdata = test_data
)

stadium_rmse <- sqrt(
  mean((test_data$release_speed - stadium_predictions)^2)
)

stadium_mae <- mean(
  abs(test_data$release_speed - stadium_predictions)
)

cat("\nModel Comparison:\n")

print(data.frame(
  Model = c(
    "Baseline",
    "Context Regression",
    "Stadium Regression"
  ),
  RMSE = c(
    baseline_rmse,
    context_rmse,
    stadium_rmse
  ),
  MAE = c(
    baseline_mae,
    context_mae,
    stadium_mae
  )
))


# ------------------------------------------------------------
# 9. Prepare Test Data for Pitcher-Adjusted Comparison
# ------------------------------------------------------------

test_seen <- test_data %>%
  filter(!as.character(pitcher) %in% new_pitchers)

cat("\nTest pitches from previously seen pitchers:\n")
print(nrow(test_seen))

cat("\nExcluded test pitches:\n")
print(nrow(test_data) - nrow(test_seen))

cat("\nPitcher levels in training and test subset:\n")
print(n_distinct(train_data$pitcher))


# ------------------------------------------------------------
# 10. Pitcher-Adjusted Velocity Regression
# ------------------------------------------------------------

pitcher_model <- lm(
  release_speed ~ pitching_context + inning + month +
    stadium + pitcher,
  data = train_data
)

# View model fit statistics
cat("\nPitcher-Adjusted Model Fit:\n")

print(c(
  R_squared = summary(pitcher_model)$r.squared,
  Adjusted_R_squared = summary(pitcher_model)$adj.r.squared
))

# Examine the home/away coefficient
cat("\nHome/Away Coefficient:\n")



# ------------------------------------------------------------
# 11. Visualize Model Comparison
# ------------------------------------------------------------

model_results <- as_tibble(
  comparison,
  rownames = "Model"
)

model_results_long <- model_results %>%
  pivot_longer(
    cols = c(RMSE, MAE),
    names_to = "Metric",
    values_to = "Error"
  )

model_plot <- ggplot(
  model_results_long,
  aes(x = Model, y = Error, fill = Model)
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = round(Error, 3)),
    vjust = -0.4
  ) +
  facet_wrap(~ Metric) +
  labs(
    title = "Pitch Velocity Model Comparison",
    subtitle = "2021 MLB Four-Seam Fastballs",
    x = "Model",
    y = "Prediction Error (mph)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(model_plot)


# ------------------------------------------------------------
# 12. Evaluate Pitcher-Adjusted Regression
# ------------------------------------------------------------

pitcher_predictions <- predict(
  pitcher_model,
  newdata = test_seen
)

pitcher_rmse <- sqrt(
  mean((test_seen$release_speed - pitcher_predictions)^2)
)

pitcher_mae <- mean(
  abs(test_seen$release_speed - pitcher_predictions)
)

cat("\nPitcher-Adjusted Test Results:\n")
cat("RMSE:", round(pitcher_rmse, 3), "mph\n")


# ------------------------------------------------------------
# 13. Fair Comparison of All Four Models
# ------------------------------------------------------------

# Predictions on the same test observations
baseline_seen <- rep(
  baseline_velocity,
  nrow(test_seen)
)

context_seen <- predict(
  velocity_model,
  newdata = test_seen
)

stadium_seen <- predict(
  stadium_model,
  newdata = test_seen
)

# Function to calculate prediction errors
calculate_errors <- function(actual, predicted) {
  c(
    RMSE = sqrt(mean((actual - predicted)^2)),
    MAE = mean(abs(actual - predicted))
  )
}

# Compare the models
comparison <- rbind(
  Baseline = calculate_errors(
    test_seen$release_speed, baseline_seen
  ),
  Context = calculate_errors(
    test_seen$release_speed, context_seen
  ),
  Stadium = calculate_errors(
    test_seen$release_speed, stadium_seen
  ),
  Pitcher_Adjusted = calculate_errors(
    test_seen$release_speed, pitcher_predictions
  )
)

print(round(comparison, 3))



# ------------------------------------------------------------
# 14. Home vs Away Fastball Velocity
# ------------------------------------------------------------

home_away_plot <- ggplot(
  fastball_data,
  aes(x = pitching_context,
      y = release_speed,
      fill = pitching_context)
) +
  geom_boxplot(outlier.alpha = 0.15) +
  labs(
    title = "Four-Seam Fastball Velocity: Home vs Away",
    subtitle = "2021 MLB Regular Season",
    x = "Pitching Location",
    y = "Release Velocity (mph)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(home_away_plot)


# ------------------------------------------------------------
# 15. Average Fastball Velocity by Stadium
# ------------------------------------------------------------

stadium_summary <- fastball_data %>%
  group_by(stadium) %>%
  summarise(
    mean_velocity = mean(release_speed),
    median_velocity = median(release_speed),
    pitch_count = n(),
    .groups = "drop"
  ) %>%
  arrange(mean_velocity)

# Inspect numerical results
print(stadium_summary, n = Inf)

# Visualize average velocity
stadium_plot <- ggplot(
  stadium_summary,
  aes(
    x = reorder(stadium, mean_velocity),
    y = mean_velocity
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  coord_cartesian(ylim = c(92, 96)) +
  labs(
    title = "Average Four-Seam Fastball Velocity by Venue",
    subtitle = "2021 MLB Regular Season | Zoomed scale: 92–96 mph",
    x = "Home Team (Venue Proxy)",
    y = "Average Release Velocity (mph)"
  ) +
  theme_minimal()

print(stadium_plot)


# ------------------------------------------------------------
# 16. Average Fastball Velocity by Month
# ------------------------------------------------------------

monthly_summary <- fastball_data %>%
  group_by(month) %>%
  summarise(
    mean_velocity = mean(release_speed),
    median_velocity = median(release_speed),
    pitch_count = n(),
    .groups = "drop"
  )

print(monthly_summary)

monthly_plot <- ggplot(
  monthly_summary,
  aes(x = month, y = mean_velocity, group = 1)
) +
  geom_line(color = "pink", linewidth = 1) +
  geom_point(color = "blue", size = 3) +
  scale_x_discrete(
    labels = c(
      "04" = "Apr",
      "05" = "May",
      "06" = "Jun",
      "07" = "Jul",
      "08" = "Aug",
      "09" = "Sep",
      "10" = "Oct"
    )
  ) +
  labs(
    title = "Average Four-Seam Fastball Velocity by Month",
    subtitle = "2021 MLB Regular Season",
    x = "Month",
    y = "Average Release Velocity (mph)"
  ) +
  theme_minimal()

print(monthly_plot)


# ------------------------------------------------------------
# 17. Within-Pitcher Home vs Away Velocity
# ------------------------------------------------------------

pitcher_home_away <- fastball_data %>%
  group_by(pitcher, pitching_context) %>%
  summarise(
    mean_velocity = mean(release_speed),
    pitch_count = n(),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = pitching_context,
    values_from = c(mean_velocity, pitch_count)
  ) %>%
  filter(
    !is.na(mean_velocity_Home),
    !is.na(mean_velocity_Away),
    pitch_count_Home >= 20,
    pitch_count_Away >= 20
  ) %>%
  mutate(
    velocity_difference =
      mean_velocity_Home - mean_velocity_Away
  )

cat("\nWithin-Pitcher Home/Away Summary:\n")
print(summary(pitcher_home_away$velocity_difference))
cat("Pitchers included:", nrow(pitcher_home_away), "\n")

# Plot the distribution of home-away differences
pitcher_difference_plot <- ggplot(
  pitcher_home_away,
  aes(x = velocity_difference)
) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Home vs Away Fastball Velocity Within Pitchers",
    subtitle = "2021 MLB | Minimum 20 fastballs in each setting",
    x = "Mean Home Velocity - Mean Away Velocity (mph)",
    y = "Number of Pitchers"
  ) +
  theme_minimal()

print(pitcher_difference_plot)