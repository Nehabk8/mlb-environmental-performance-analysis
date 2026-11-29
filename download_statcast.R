
# ============================================================
# DS 5110 - Environmental Influences on MLB Performance
# Script: download_statcast.R
#
# Purpose:
# Retrieve, store, and validate MLB Statcast data using the
# baseballr package in R.
#
# Data is downloaded in daily batches to avoid truncation
# caused by Baseball Savant's 25,000-row CSV export limit.
#
# Data collection period: 2021-2025 MLB regular seasons
#
# Downloaded datasets are stored in data/raw/ as RDS files.
# ============================================================


# ------------------------------------------------------------
# 1. Load Required Libraries
# ------------------------------------------------------------

# Install packages if not already installed
# install.packages(c("baseballr", "tidyverse"))

library(baseballr)
library(tidyverse)


# ------------------------------------------------------------
# 2. Data Retrieval and Export Limit Testing
# ------------------------------------------------------------

# A multi-day Statcast query can exceed Baseball Savant's
# 25,000-row CSV export limit, resulting in truncated data.
# Daily queries are used to retrieve records in smaller batches.
#
# The original query is retained for reference but is not
# executed, avoiding an unnecessary large download.

# statcast_test <- statcast_search(
#   start_date = "2025-04-01",
#   end_date = "2025-04-07",
#   player_type = "batter"
# )

# dim(statcast_test)
# View(statcast_test)


# ------------------------------------------------------------
# 3. Create Directory for Raw Data
# ------------------------------------------------------------

# Store downloaded datasets in the project's data/raw folder.
# Existing directories are preserved.

dir.create(
  "data/raw",
  recursive = TRUE,
  showWarnings = FALSE
)



# ------------------------------------------------------------
# 4. Define Data Collection Period
# ------------------------------------------------------------

# Define regular-season calendar windows for 2021-2025.

season_ranges <- data.frame(
  year = 2021:2025,
  start = as.Date(c(
    "2021-04-01",
    "2022-04-07",
    "2023-03-30",
    "2024-03-20",
    "2025-03-18"
  )),
  end = as.Date(c(
    "2021-10-03",
    "2022-10-05",
    "2023-10-01",
    "2024-09-30",
    "2025-09-28"
  ))
)

# Generate daily dates across all five seasons.

dates <- as.Date(unlist(
  Map(
    function(start, end) {
      as.character(seq(start, end, by = "day"))
    },
    season_ranges$start,
    season_ranges$end
  )
))





# ------------------------------------------------------------
# 5. Daily Data Collection to Prevent Truncation
# ------------------------------------------------------------

# Retrieve pitch-level Statcast data for each date.
#
# The download process:
# - Requests one day at a time.
# - Preserves all variables returned by Statcast.
# - Skips files that have already been downloaded.
# - Retries failed or invalid requests up to three times.
# - Checks for possible truncation at 25,000 rows.
# - Saves daily datasets as compressed RDS files.
# - Records failed and empty downloads for inspection.

failed_dates <- character()
empty_dates <- character()

max_attempts <- 3

for (day in as.character(dates)) {
  
  # Define the output filename.
  filename <- file.path(
    "data/raw",
    paste0("statcast_", day, ".rds")
  )
  
  # Skip files that already exist.
  if (file.exists(filename)) {
    message("Already downloaded: ", day)
    next
  }
  
  # Initialize the daily dataset.
  daily_data <- NULL
  
  # Retry failed or invalid downloads.
  for (attempt in seq_len(max_attempts)) {
    
    message(
      "Downloading ", day,
      " (attempt ", attempt, "/", max_attempts, ")"
    )
    
    daily_data <- tryCatch(
      statcast_search(
        start_date = day,
        end_date = day,
        player_type = "batter"
      ),
      error = function(e) {
        message(
          "Download error for ", day, ": ",
          conditionMessage(e)
        )
        NULL
      }
    )
    
    # Check whether a valid dataset was returned.
    valid_data <- is.data.frame(daily_data) &&
      nrow(daily_data) < 25000 &&
      all(c("game_date", "game_type") %in% names(daily_data))
    
    if (valid_data) {
      break
    }
    
    # Wait before retrying.
    if (attempt < max_attempts) {
      Sys.sleep(5)
    }
  }
  
  # Record dates that failed after all attempts.
  if (!valid_data) {
    failed_dates <- c(failed_dates, day)
    message("Failed after all attempts: ", day)
    next
  }
  
  # Record dates with no returned observations.
  if (nrow(daily_data) == 0) {
    empty_dates <- c(empty_dates, day)
    message("No records returned: ", day)
  }
  
  # Save the raw dataset.
  save_success <- tryCatch({
    
    saveRDS(
      daily_data,
      filename,
      compress = TRUE
    )
    
    TRUE
    
  }, error = function(e) {
    
    message(
      "Failed to save ", day, ": ",
      conditionMessage(e)
    )
    
    FALSE
  })
  
  # Record unsuccessful saves.
  if (!save_success) {
    failed_dates <- c(failed_dates, day)
    next
  }
  
  message(
    "Saved ", day, ": ",
    nrow(daily_data), " rows"
  )
}

# Save download information for inspection.

download_status <- list(
  failed_dates = failed_dates,
  empty_dates = empty_dates
)

saveRDS(
  download_status,
  "data/download_status.rds"
)

# Display download status.

cat("Failed downloads:", length(failed_dates), "\n")
cat("Empty downloads:", length(empty_dates), "\n")

if (length(failed_dates) > 0) {
  print(failed_dates)
}

if (length(empty_dates) > 0) {
  print(empty_dates)
}


# ------------------------------------------------------------
# 6. Validate Downloaded Files and Record Counts
# ------------------------------------------------------------

# Identify saved daily datasets from the 2021-2025 seasons.

files <- list.files(
  "data/raw",
  pattern = "^statcast_202[1-5]-[0-9]{2}-[0-9]{2}\\.rds$",
  full.names = TRUE
)

# Count the saved files.
length(files)

# Display saved filenames.
basename(files)

# Calculate total number of downloaded records.
total_records <- sum(
  sapply(files, function(f) nrow(readRDS(f)))
)

print(total_records)


# Verify that every requested date has a saved dataset.

expected_files <- file.path(
  "data/raw",
  paste0("statcast_", as.character(dates), ".rds")
)

missing_files <- expected_files[
  !file.exists(expected_files)
]

cat("Expected files:", length(expected_files), "\n")
cat("Saved files:", sum(file.exists(expected_files)), "\n")
cat("Missing files:", length(missing_files), "\n")

# Display dates with missing data files.
if (length(missing_files) > 0) {
  print(basename(missing_files))
}


# ------------------------------------------------------------
# 7. Inspect Statcast Variables
# ------------------------------------------------------------

# Load one saved dataset to inspect its structure.

if (length(files) > 0) {
  
  sample_data <- readRDS(files[1])
  
  # Count the available variables.
  print(length(names(sample_data)))
  
  # Display all available variable names.
  print(names(sample_data))
  
  # Preview the first few observations.
  print(head(sample_data))
}


# ------------------------------------------------------------
# 8. Review Failed Downloads
# ------------------------------------------------------------

# Display the dates that encountered download errors.

if (length(failed_dates) > 0) {
  
  message(
    "Failed downloads: ",
    paste(failed_dates, collapse = ", ")
  )
  
} else {
  
  message("No download errors were recorded.")
}




# ------------------------------------------------------------
# 9. Validate Statcast Data
# ------------------------------------------------------------

# Read all saved Statcast files from 2021-2025.

validation <- purrr::map_dfr(files, function(f) {
  
  d <- readRDS(f)
  
  expected_date <- sub(
    "^statcast_(.*)\\.rds$",
    "\\1",
    basename(f)
  )
  
  tibble(
    file = basename(f),
    rows = nrow(d),
    columns = ncol(d),
    non_regular = sum(
      is.na(d$game_type) | d$game_type != "R"
    ),
    mismatched_dates = sum(
      is.na(d$game_date) |
        as.character(d$game_date) != expected_date
    )
  )
})

# Summarize downloaded files and records.

validation_summary <- validation %>%
  summarise(
    total_files = n(),
    total_rows = sum(rows),
    empty_files = sum(rows == 0),
    files_with_other_game_types = sum(non_regular > 0),
    files_with_mismatched_dates = sum(mismatched_dates > 0),
    minimum_columns = min(columns),
    maximum_columns = max(columns)
  )

print(validation_summary, width = Inf)

# Identify files requiring inspection.

files_to_review <- validation %>%
  filter(
    rows == 0 |
      non_regular > 0 |
      mismatched_dates > 0
  )

print(files_to_review, n = Inf)

