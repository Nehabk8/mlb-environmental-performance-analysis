
# ============================================================
# DS 5110 - Environmental Influences on MLB Performance
# Script: clean_statcast.R
#
# Purpose:
# Clean and validate MLB Statcast data collected from
# Baseball Savant using the baseballr package.
#
# Data collection period: 2021-2025 MLB regular seasons
#
# Raw data: data/raw/
# Cleaned data: data/processed/
#
# This script:
# - Reads downloaded daily Statcast datasets.
# - Combines daily records by season.
# - Retains regular-season observations.
# - Preserves available Statcast variables.
# - Checks missing values and duplicate pitch identifiers.
# - Saves cleaned datasets for subsequent analysis.
# ============================================================


# ------------------------------------------------------------
# 1. Load Required Libraries
# ------------------------------------------------------------

# Install packages if not already installed.
# install.packages("tidyverse")

library(tidyverse)


# ------------------------------------------------------------
# 2. Create Directory for Processed Data
# ------------------------------------------------------------

# Create the output directory if it does not exist.

dir.create(
  "data/processed",
  recursive = TRUE,
  showWarnings = FALSE
)


# ------------------------------------------------------------
# 3. Identify Raw Statcast Files
# ------------------------------------------------------------

# Locate daily datasets from the 2021-2025 seasons.

raw_files <- list.files(
  "data/raw",
  pattern = "^statcast_202[1-5]-[0-9]{2}-[0-9]{2}\\.rds$",
  full.names = TRUE
)

# Stop if no raw datasets are available.

if (length(raw_files) == 0) {
  stop("No Statcast RDS files found in data/raw/")
}

# Display the number of available files.

cat("Raw files found:", length(raw_files), "\n")


# ------------------------------------------------------------
# 4. Define Seasons and Validation Storage
# ------------------------------------------------------------

# Process each season independently to reduce memory usage.

seasons <- 2021:2025

# Store season-level data quality summaries.

validation_results <- list()



# ------------------------------------------------------------
# 5. Clean and Combine Daily Statcast Data
# ------------------------------------------------------------

for (season in seasons) {
  
  message("Processing season: ", season)
  
  # Identify daily files belonging to the current season.
  
  season_files <- raw_files[
    grepl(
      paste0("^statcast_", season, "-"),
      basename(raw_files)
    )
  ]
  
  if (length(season_files) == 0) {
    warning("No files found for season: ", season)
    next
  }
  
  # Read daily datasets and standardize variable types.
  
  season_data <- purrr::map(
    season_files,
    function(f) {
      
      d <- readRDS(f)
      
      required_columns <- c(
        "game_date",
        "game_type"
      )
      
      if (!all(required_columns %in% names(d))) {
        stop(
          "Required columns missing from: ",
          basename(f)
        )
      }
      
      # Ignore datasets without observations.
      # Empty days do not contribute regular-season records.
      
      if (nrow(d) == 0) {
        return(NULL)
      }
      
      # Standardize data types before combining files.
      
      d <- d %>%
        mutate(
          pitch_type = as.character(pitch_type),
          game_type = as.character(game_type),
          game_date = as.Date(game_date)
        )
      
      # Retain regular-season observations only.
      
      d %>%
        filter(game_type == "R")
    }
  )
  
  # Remove empty datasets from the list.
  
  season_data <- purrr::compact(season_data)
  
  if (length(season_data) == 0) {
    warning(
      "No regular-season records found for: ",
      season
    )
    next
  }
  
  # Combine all daily datasets for the season.
  # Preserve the available Statcast variables.
  
  season_data <- dplyr::bind_rows(season_data)
  
  # ----------------------------------------------------------
  # 6. Validate Cleaned Season Data
  # ----------------------------------------------------------
  
  total_rows <- nrow(season_data)
  total_columns <- ncol(season_data)
  
  missing_dates <- sum(
    is.na(season_data$game_date)
  )
  
  non_regular <- sum(
    is.na(season_data$game_type) |
      season_data$game_type != "R"
  )
  
  # Check for repeated pitch identifiers.
  # Report duplicates without deleting records.
  
  pitch_keys <- c(
    "game_pk",
    "at_bat_number",
    "pitch_number"
  )
  
  if (all(pitch_keys %in% names(season_data))) {
    
    duplicate_pitches <- season_data %>%
      filter(
        if_all(
          all_of(pitch_keys),
          ~ !is.na(.x)
        )
      ) %>%
      count(across(all_of(pitch_keys))) %>%
      summarise(
        duplicates = sum(pmax(n - 1L, 0L))
      ) %>%
      pull(duplicates)
    
  } else {
    
    duplicate_pitches <- NA_integer_
    
  }
  
  # Store data quality results for the current season.
  
  validation_results[[as.character(season)]] <- tibble(
    season = season,
    daily_files = length(season_files),
    records = total_rows,
    columns = total_columns,
    missing_game_dates = missing_dates,
    non_regular_records = non_regular,
    duplicate_pitch_keys = duplicate_pitches
  )
  
  # ----------------------------------------------------------
  # 7. Save Cleaned Season Data
  # ----------------------------------------------------------
  
  output_file <- file.path(
    "data/processed",
    paste0("statcast_clean_", season, ".rds")
  )
  
  saveRDS(
    season_data,
    output_file,
    compress = TRUE
  )
  
  message(
    "Saved ", season, ": ",
    total_rows, " records"
  )
  
  # Release memory before processing the next season.
  
  rm(season_data)
  
  gc()
}



# ------------------------------------------------------------
# 8. Summarize Data Quality Across Seasons
# ------------------------------------------------------------

# Combine validation results into one summary table.

validation_summary <- dplyr::bind_rows(
  validation_results
)

print(
  validation_summary,
  width = Inf,
  n = Inf
)

# Save validation results for reproducibility.

write_csv(
  validation_summary,
  "data/processed/cleaning_validation_summary.csv"
)


# ------------------------------------------------------------
# 9. Confirm Processed Files
# ------------------------------------------------------------

processed_files <- list.files(
  "data/processed",
  pattern = "^statcast_clean_202[1-5]\\.rds$",
  full.names = TRUE
)

cat(
  "Processed season files:",
  length(processed_files),
  "\n"
)

cat(
  "Total regular-season records:",
  sum(validation_summary$records),
  "\n"
)

message("Statcast cleaning pipeline completed.")
