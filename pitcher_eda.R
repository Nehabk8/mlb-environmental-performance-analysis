# ------------------------------------------------------------
# 1. Inspect Variables for Pitcher-Specific EDA
# ------------------------------------------------------------

library(tidyverse)

statcast_2021 <- readRDS(
  "data/processed/statcast_clean_2021.rds"
)

required_columns <- c(
  "game_pk",
  "game_date",
  "game_year",
  "pitcher",
  "pitcher_1",
  "home_team",
  "away_team",
  "inning_topbot",
  "at_bat_number",
  "pitch_number",
  "events",
  "release_speed",
  "pitch_type"
)

column_check <- tibble(
  column = required_columns,
  available = required_columns %in% names(statcast_2021)
)

print(column_check, n = Inf)

cat("\nDataset dimensions:\n")
print(dim(statcast_2021))

cat("\nPlate appearance event examples:\n")
print(
  statcast_2021 %>%
    filter(!is.na(events)) %>%
    count(events, sort = TRUE) %>%
    head(15)
)


# ------------------------------------------------------------
# 2. Calculate Pitcher Performance by Home/Away Context
# ------------------------------------------------------------

# Define strikeout and walk events.
strikeout_events <- c(
  "strikeout",
  "strikeout_double_play"
)

walk_events <- c(
  "walk",
  "intent_walk"
)

# Exclude events that do not represent completed
# plate appearances.
non_pa_events <- c(
  "caught_stealing",
  "pickoff",
  "stolen_base",
  "truncated_pa",
  "wild_pitch",
  "passed_ball",
  "runner_double_play",
  "other_advance",
  "game_advisory"
)

# Keep completed plate appearances.
pitcher_pa_2021 <- statcast_2021 %>%
  filter(
    !is.na(events),
    !is.na(pitcher),
    !is.na(inning_topbot),
    !(events %in% non_pa_events)
  ) %>%
  arrange(game_pk, at_bat_number, desc(pitch_number)) %>%
  distinct(game_pk, at_bat_number, .keep_all = TRUE) %>%
  mutate(
    pitching_context = case_when(
      inning_topbot == "Top" ~ "Home",
      inning_topbot == "Bot" ~ "Away",
      TRUE ~ NA_character_
    ),
    is_strikeout = events %in% strikeout_events,
    is_walk = events %in% walk_events
  ) %>%
  filter(!is.na(pitching_context))

# Check the number of plate appearances.
cat("\nCompleted plate appearances:\n")
print(nrow(pitcher_pa_2021))

# Calculate each pitcher's statistics at home and away.
pitcher_stats_2021 <- pitcher_pa_2021 %>%
  group_by(pitcher, pitching_context) %>%
  summarise(
    plate_appearances = n(),
    strikeouts = sum(is_strikeout),
    walks = sum(is_walk),
    k_rate = 100 * strikeouts / plate_appearances,
    bb_rate = 100 * walks / plate_appearances,
    .groups = "drop"
  )

# Keep pitcher-context groups with at least
# 30 completed plate appearances.
pitcher_stats_2021 <- pitcher_stats_2021 %>%
  filter(plate_appearances >= 30)

# Display the results.
cat("\nPitcher statistics (2021):\n")

print(
  pitcher_stats_2021 %>%
    arrange(desc(plate_appearances)) %>%
    head(10),
  width = Inf
)

# Check how many pitchers have observations
# in both home and away contexts.
pitchers_both <- pitcher_stats_2021 %>%
  count(pitcher) %>%
  filter(n == 2)

cat("\nPitchers with home and away observations:\n")
print(nrow(pitchers_both))


# ------------------------------------------------------------
# 3. Compare Pitcher Strikeout Rates at Home and Away
# ------------------------------------------------------------

# Retain pitchers with qualifying observations in both contexts.

pitcher_comparison_2021 <- pitcher_stats_2021 %>%
  semi_join(pitchers_both, by = "pitcher")

# Create paired home and away strikeout rates.

pitcher_k_comparison <- pitcher_comparison_2021 %>%
  select(
    pitcher,
    pitching_context,
    plate_appearances,
    k_rate
  ) %>%
  pivot_wider(
    names_from = pitching_context,
    values_from = c(plate_appearances, k_rate)
  ) %>%
  mutate(
    k_difference = k_rate_Home - k_rate_Away
  )

# Display summary statistics.

cat("\nHome vs. Away Strikeout Rate Differences:\n")

print(
  pitcher_k_comparison %>%
    summarise(
      pitchers = n(),
      mean_home_k = mean(k_rate_Home),
      mean_away_k = mean(k_rate_Away),
      mean_difference = mean(k_difference),
      median_difference = median(k_difference)
    ),
  width = Inf
)

# Create output directory.

dir.create(
  "output/figures/pitcher",
  recursive = TRUE,
  showWarnings = FALSE
)

# Plot each pitcher's home and away strikeout rates.

p_k_home_away <- pitcher_k_comparison %>%
  ggplot(
    aes(
      x = k_rate_Away,
      y = k_rate_Home
    )
  ) +
  geom_point(
    alpha = 0.35,
    color = "blue"
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "red"
  ) +
  coord_equal() +
  labs(
    title = "Pitcher Strikeout Rates: Home vs. Away (2021)",
    subtitle = "Each point represents one pitcher with at least 30 plate appearances in each context",
    x = "Away Strikeout Rate (%)",
    y = "Home Strikeout Rate (%)"
  ) +
  theme_minimal()

# Display the plot.

print(p_k_home_away)

# Save the plot.

ggsave(
  "output/figures/pitcher/pitcher_k_home_away_2021.png",
  plot = p_k_home_away,
  width = 8,
  height = 6,
  dpi = 300
)


# ------------------------------------------------------------
# 4. Compare Pitcher Walk Rates at Home and Away
# ------------------------------------------------------------

# Use the same 591 pitchers from the strikeout analysis.
# Each pitcher has at least 30 plate appearances
# in both home and away contexts.

pitcher_bb_comparison <- pitcher_comparison_2021 %>%
  select(
    pitcher,
    pitching_context,
    plate_appearances,
    bb_rate
  ) %>%
  pivot_wider(
    names_from = pitching_context,
    values_from = c(plate_appearances, bb_rate)
  ) %>%
  mutate(
    bb_difference = bb_rate_Home - bb_rate_Away
  )

# Summarize home and away walk rates.

cat("\nHome vs. Away Walk Rate Differences:\n")

print(
  pitcher_bb_comparison %>%
    summarise(
      pitchers = n(),
      mean_home_bb = mean(bb_rate_Home),
      mean_away_bb = mean(bb_rate_Away),
      mean_difference = mean(bb_difference),
      median_difference = median(bb_difference)
    ),
  width = Inf
)

# Create the walk-rate scatter plot.

p_bb_home_away <- pitcher_bb_comparison %>%
  ggplot(
    aes(
      x = bb_rate_Away,
      y = bb_rate_Home
    )
  ) +
  geom_point(
    alpha = 0.35,
    color = "purple"
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "pink"
  ) +
  coord_equal() +
  labs(
    title = "Pitcher Walk Rates: Home vs. Away (2021)",
    subtitle = "Each point represents one pitcher with at least 30 plate appearances in each context",
    x = "Away Walk Rate (%)",
    y = "Home Walk Rate (%)"
  ) +
  theme_minimal()

# Display the plot.

print(p_bb_home_away)

# Save the plot.

ggsave(
  "output/figures/pitcher/pitcher_bb_home_away_2021.png",
  plot = p_bb_home_away,
  width = 8,
  height = 6,
  dpi = 300
)


# ------------------------------------------------------------
# 5. Pitcher Performance Across Seasons (2021-2025)
# ------------------------------------------------------------

# Identify the five cleaned seasonal datasets.

season_files <- sort(list.files(
  "data/processed",
  pattern = "^statcast_clean_202[1-5]\\.rds$",
  full.names = TRUE
))

if (length(season_files) != 5) {
  stop("Expected five cleaned Statcast season files.")
}

# Process one season at a time to limit memory usage.

all_pitcher_stats <- purrr::map_dfr(
  season_files,
  function(file) {
    
    message("Processing: ", basename(file))
    
    d <- readRDS(file)
    
    # Keep the columns required for pitcher analysis.
    
    d <- d %>%
      select(
        game_year,
        game_pk,
        pitcher,
        inning_topbot,
        at_bat_number,
        pitch_number,
        events
      )
    
    # Identify completed plate appearances.
    
    pa <- d %>%
      filter(
        !is.na(events),
        !is.na(pitcher),
        inning_topbot %in% c("Top", "Bot"),
        !(events %in% non_pa_events)
      ) %>%
      arrange(
        game_pk,
        at_bat_number,
        desc(pitch_number)
      ) %>%
      distinct(
        game_pk,
        at_bat_number,
        .keep_all = TRUE
      ) %>%
      mutate(
        pitching_context = if_else(
          inning_topbot == "Top",
          "Home",
          "Away"
        ),
        is_strikeout = events %in% strikeout_events,
        is_walk = events %in% walk_events
      )
    
    # Summarize pitcher performance.
    
    result <- pa %>%
      group_by(
        game_year,
        pitcher,
        pitching_context
      ) %>%
      summarise(
        plate_appearances = n(),
        strikeouts = sum(is_strikeout),
        walks = sum(is_walk),
        k_rate = 100 * strikeouts / plate_appearances,
        bb_rate = 100 * walks / plate_appearances,
        .groups = "drop"
      ) %>%
      filter(plate_appearances >= 30)
    
    rm(d, pa)
    gc()
    
    return(result)
  }
)

# Retain pitcher-season combinations with
# observations in both home and away games.

qualified_pitchers <- all_pitcher_stats %>%
  count(game_year, pitcher) %>%
  filter(n == 2) %>%
  select(game_year, pitcher)

paired_pitcher_stats <- all_pitcher_stats %>%
  semi_join(
    qualified_pitchers,
    by = c("game_year", "pitcher")
  )

# Summarize strikeout and walk rates by season.

pitcher_season_summary <- paired_pitcher_stats %>%
  group_by(game_year, pitching_context) %>%
  summarise(
    pitchers = n_distinct(pitcher),
    mean_k_rate = mean(k_rate),
    mean_bb_rate = mean(bb_rate),
    .groups = "drop"
  )

cat("\nPitcher Performance Summary (2021-2025):\n")

print(pitcher_season_summary, n = Inf, width = Inf)

# Reshape data for plotting.

pitcher_season_long <- pitcher_season_summary %>%
  pivot_longer(
    cols = c(mean_k_rate, mean_bb_rate),
    names_to = "metric",
    values_to = "rate"
  ) %>%
  mutate(
    metric = recode(
      metric,
      mean_k_rate = "Strikeout Rate (K%)",
      mean_bb_rate = "Walk Rate (BB%)"
    )
  )

# Plot home and away pitcher performance by season.

p_pitcher_seasons <- pitcher_season_long %>%
  ggplot(
    aes(
      x = factor(game_year),
      y = rate,
      color = pitching_context,
      group = pitching_context
    )
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  facet_wrap(
    ~metric,
    scales = "free_y",
    ncol = 1
  ) +
  labs(
    title = "Pitcher Performance: Home vs. Away (2021-2025)",
    subtitle = "Mean pitcher rates; minimum 30 plate appearances per context per season",
    x = "Season",
    y = "Mean Rate (%)",
    color = "Pitching Context"
  ) +
  theme_minimal()

# Display the plot.

print(p_pitcher_seasons)

# Save the plot.

ggsave(
  "output/figures/pitcher/pitcher_performance_2021_2025.png",
  plot = p_pitcher_seasons,
  width = 9,
  height = 7,
  dpi = 300
)

# Save the summary for further analysis.

write_csv(
  pitcher_season_summary,
  "output/pitcher_season_summary.csv"
)

message("Five-season pitcher EDA completed.")


# ------------------------------------------------------------
# 6. Monthly Pitcher Performance (2021-2025)
# ------------------------------------------------------------

# Compare pitcher strikeout and walk rates by month.
# Use April-September across the five regular seasons.

month_labels <- c(
  "April", "May", "June",
  "July", "August", "September"
)

# Process one season at a time to reduce memory usage.

monthly_pitcher_data <- purrr::map_dfr(
  season_files,
  function(file) {
    
    message("Processing monthly data: ", basename(file))
    
    d <- readRDS(file) %>%
      select(
        game_year,
        game_date,
        game_pk,
        pitcher,
        inning_topbot,
        at_bat_number,
        pitch_number,
        events
      )
    
    # Identify completed plate appearances.
    
    pa <- d %>%
      filter(
        !is.na(events),
        !is.na(pitcher),
        inning_topbot %in% c("Top", "Bot"),
        !(events %in% non_pa_events)
      ) %>%
      arrange(
        game_pk,
        at_bat_number,
        desc(pitch_number)
      ) %>%
      distinct(
        game_pk,
        at_bat_number,
        .keep_all = TRUE
      ) %>%
      mutate(
        month = as.integer(
          format(as.Date(game_date), "%m")
        ),
        pitching_context = if_else(
          inning_topbot == "Top",
          "Home",
          "Away"
        ),
        is_strikeout = events %in% strikeout_events,
        is_walk = events %in% walk_events
      ) %>%
      filter(month %in% 4:9)
    
    # Use pitcher-season combinations that qualified
    # for the earlier home/away analysis.
    
    pa <- pa %>%
      semi_join(
        qualified_pitchers,
        by = c("game_year", "pitcher")
      )
    
    # Aggregate within each season before combining.
    
    result <- pa %>%
      group_by(
        game_year,
        month,
        pitching_context
      ) %>%
      summarise(
        plate_appearances = n(),
        strikeouts = sum(is_strikeout),
        walks = sum(is_walk),
        .groups = "drop"
      )
    
    rm(d, pa)
    gc()
    
    result
  }
)

# Combine counts across the five seasons.

monthly_pitcher_summary <- monthly_pitcher_data %>%
  group_by(month, pitching_context) %>%
  summarise(
    plate_appearances = sum(plate_appearances),
    strikeouts = sum(strikeouts),
    walks = sum(walks),
    .groups = "drop"
  ) %>%
  mutate(
    k_rate = 100 * strikeouts / plate_appearances,
    bb_rate = 100 * walks / plate_appearances,
    month_name = factor(
      month_labels[month - 3],
      levels = month_labels
    )
  )

# Display monthly statistics.

cat("\nMonthly Pitcher Performance (2021-2025):\n")

print(
  monthly_pitcher_summary,
  n = Inf,
  width = Inf
)

# Convert results to long format for plotting.

monthly_pitcher_long <- monthly_pitcher_summary %>%
  select(
    month_name,
    pitching_context,
    k_rate,
    bb_rate
  ) %>%
  pivot_longer(
    cols = c(k_rate, bb_rate),
    names_to = "metric",
    values_to = "rate"
  ) %>%
  mutate(
    metric = recode(
      metric,
      k_rate = "Strikeout Rate (K%)",
      bb_rate = "Walk Rate (BB%)"
    )
  )

# Create monthly performance visualization.

p_pitcher_monthly <- monthly_pitcher_long %>%
  ggplot(
    aes(
      x = month_name,
      y = rate,
      color = pitching_context,
      group = pitching_context
    )
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  facet_wrap(
    ~ metric,
    ncol = 1,
    scales = "free_y"
  ) +
  labs(
    title = "Monthly Pitcher Performance (2021-2025)",
    subtitle = "Pooled strikeout and walk rates, April-September",
    x = "Month",
    y = "Rate (%)",
    color = "Pitching Context"
  ) +
  theme_minimal()

# Display the plot.

print(p_pitcher_monthly)

# Save the visualization.

ggsave(
  "output/figures/pitcher/pitcher_monthly_2021_2025.png",
  plot = p_pitcher_monthly,
  width = 9,
  height = 7,
  dpi = 300
)

# Save summary data.

write_csv(
  monthly_pitcher_summary,
  "output/pitcher_monthly_summary.csv"
)

message("Monthly pitcher EDA completed.")