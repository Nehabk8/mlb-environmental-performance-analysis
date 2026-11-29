
# Environmental Influences on MLB Performance

DS5110 — Essentials of Data Science

## Dataset

MLB Statcast pitch-level data covering the 2021–2025 regular seasons.

## Requirements

- R
- RStudio (recommended)
- baseballr
- tidyverse

Install the required packages:

```r
install.packages(c("baseballr", "tidyverse"))
```

## Data Collection

Run the following script from the project root:

```r
source("download_statcast.R")
```

The script downloads daily Statcast datasets, skips existing files, retries failed requests, and saves raw data in `data/raw/`.

## Data Cleaning

After downloading the data, run:

```r
source("clean_statcast.R")
```

The cleaning pipeline:

- Combines daily data by season.
- Retains regular-season observations.
- Standardizes selected data types.
- Checks duplicate pitch identifiers.
- Saves cleaned season datasets.

## Output

The cleaned files are saved in `data/processed/`:

- statcast_clean_2021.rds
- statcast_clean_2022.rds
- statcast_clean_2023.rds
- statcast_clean_2024.rds
- statcast_clean_2025.rds

Validation results are saved in data/processed/cleaning_validation_summary.csv.

## Notes

Large datasets are excluded from GitHub. Run the scripts to generate them locally.

The pipeline requires an internet connection for data collection.
