# --- 1. Load Libraries ---
# These libraries are needed for data prep
library(dplyr)
library(readr)

# --- 2. Get Data ---
# This app is self-contained. It will check for the data file,
# and if it's missing, it will download it from the TidyTuesday repo.

raw_data_file <- "prizes.csv"
cleaned_data_file <- "prizes_clean.csv"
data_url <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-10-28/prizes.csv"

if (!file.exists(raw_data_file)) {
  message("Downloading TidyTuesday data for 2025-10-28...")
  tryCatch({
    download.file(data_url, raw_data_file)
    message("Download complete.")
  }, error = function(e) {
    stop(paste("Failed to download data. Please check your internet connection or download the file manually from:", data_url))
  })
}

# --- 3. Load and Prep Data ---
prizes_raw <- read_csv(raw_data_file, show_col_types = FALSE)

# Basic data cleaning for filters
prizes_clean <- prizes_raw %>%
  mutate(
    # Replace NAs in filterable columns with "Unknown"
    prize_genre = ifelse(is.na(prize_genre), "Unknown", prize_genre),
    ethnicity_macro = ifelse(is.na(ethnicity_macro), "Unknown", ethnicity_macro),
    gender = ifelse(is.na(gender), "Unknown", gender),
    uk_residence = ifelse(is.na(uk_residence), "Unknown", 
                          ifelse(uk_residence == TRUE, "Yes", "No")),
    person_role = ifelse(is.na(person_role), "Unknown", person_role),
    degree_field_category = ifelse(is.na(degree_field_category), "Unknown", degree_field_category)
  )

# --- 4. Save Cleaned Data ---
write_csv(prizes_clean, cleaned_data_file)

message(paste("Data loading, cleaning, and saving to", cleaned_data_file, "complete."))