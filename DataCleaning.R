# Library Package Load 
suppressPackageStartupMessages({
  library(tidyverse)
  library(janitor)
  library(lubridate)
  library(readr)
  library(scales)
})

# File Paths
zip_path <- "C:/Users/kamra/Downloads/My Project/Data_Exploration_Rawdata.zip"
out_dir  <- "C:/Users/kamra/Downloads/My Project"

# File Paths 
extract_dir <- file.path(out_dir, "Data_Exploration_Rawdata_extracted")
raw_dir     <- file.path(extract_dir, "Lab3_Rawdata")

# Ensure that directories exist
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
if (!dir.exists(extract_dir)) dir.create(extract_dir, recursive = TRUE)

# Unzip the File
if (!file.exists(zip_path)) stop("ZIP not found at: ", zip_path)
utils::unzip(zipfile = zip_path, exdir = extract_dir)

# Load Files
trend_files <- list.files(raw_dir, pattern = "^trends_up_to.*\\.csv$", full.names = TRUE)
if (!length(trend_files)) {
  stop("No 'trends_up_to*.csv' files found in: ", raw_dir)
}
scorecard_path <- file.path(raw_dir, "Most+Recent+Cohorts+(Scorecard+Elements).csv")
id_link_path   <- file.path(raw_dir, "id_name_link.csv")

if (!file.exists(scorecard_path)) stop("Scorecard CSV not found at: ", scorecard_path)
if (!file.exists(id_link_path))   stop("id_name_link.csv not found at: ", id_link_path)

# Use Latin1 to read characters, then combine
scorecard <- readr::read_csv(scorecard_path, locale = locale(encoding = "Latin1"), show_col_types = FALSE) %>% clean_names()
id_link   <- readr::read_csv(id_link_path,   locale = locale(encoding = "Latin1"), show_col_types = FALSE) %>% clean_names()
trends_raw <- trend_files %>%
  map_dfr(~ readr::read_csv(.x, locale = locale(encoding = "Latin1"), show_col_types = FALSE)) %>%
  clean_names()

# Needed columns, helps with ensuring all the data I need is there, parses data from date given
needed <- c("schname", "keyword", "index", "monthorweek")
if (!all(needed %in% names(trends_raw))) {
  stop("Trends missing needed columns. Saw: ", paste(names(trends_raw), collapse=", "))
}
trends_raw <- trends_raw %>%
  mutate(date = suppressWarnings(ymd(str_sub(monthorweek, 1, 10)))) %>%
  filter(!is.na(date))

# Clean data, consolidate and ensure it is grouped by ID
if (!all(c("schname","unitid") %in% names(id_link))) {
  stop("id_name_link.csv must contain 'schname' and 'unitid'. Saw: ", paste(names(id_link), collapse=", "))
}

ambiguous_names <- id_link %>%
  distinct(schname, unitid) %>%
  count(schname, name = "n_unitids") %>%
  filter(n_unitids > 1) %>%
  pull(schname)

trends_filt <- trends_raw %>%
  filter(!schname %in% ambiguous_names)

# Group trends by keyword; aggregate to school-week
trends_filt <- trends_filt %>%
  mutate(index = suppressWarnings(as.numeric(index))) %>%
  filter(!is.na(index))

# z-score within keyword as the prompt specifies
trends_filt <- trends_filt %>%
  group_by(keyword) %>%
  mutate(index_std = {
    m <- mean(index, na.rm = TRUE)
    s <- sd(index, na.rm = TRUE)
    ifelse(is.finite(s) & s > 0, (index - m) / s, 0)
  }) %>%
  ungroup()

# Make Monday as week start
trends_filt <- trends_filt %>%
  mutate(week = floor_date(date, unit = "week", week_start = 1))
trends_weekly <- trends_filt %>%
  group_by(schname, week) %>%
  summarise(
    trend_index_std = mean(index_std, na.rm = TRUE),
    n_keywords      = n_distinct(keyword),
    .groups = "drop"
  )

# Save cleaned as new DF
trends_clean <- trends_weekly %>%
  rename(date = week) %>%
  arrange(schname, date)
# Create CSV
write_csv(trends_clean, file.path(out_dir, "trends_clean.csv"))

if ("preddeg" %in% names(scorecard)) {
  scorecard <- scorecard %>% filter(preddeg == 3)
}

earn_candidates <- c(
  "md_earn_wne_p10_reported_earnings",
  "md_earn_wne_p10",
  "md_earn_wne_p6"
)
earn_col <- earn_candidates[earn_candidates %in% names(scorecard)][1]
if (is.na(earn_col)) {
  stop("Could not find an earnings column. Looked for: ",
       paste(earn_candidates, collapse=", "), "\nAvailable: ",
       paste(names(scorecard), collapse=", "))
}

score_keep <- scorecard %>%
  transmute(
    unitid,
    instnm,
    earnings = suppressWarnings(as.numeric(.data[[earn_col]])) # 'PrivacySuppressed' -> NA
  )

# Merge the trends/data
id_link_uni <- id_link %>%
  distinct(schname, unitid, .keep_all = TRUE)

merged <- trends_weekly %>%
  inner_join(id_link_uni %>% select(schname, unitid), by = "schname") %>%
  inner_join(score_keep, by = "unitid")
scorecard_release <- ymd("2015-09-12")

merged <- merged %>%
  mutate(
    post          = as.integer(week >= scorecard_release),
    high_earnings = {
      med <- median(earnings, na.rm = TRUE)
      as.integer(earnings >= med)
    }
  )

# Save merged file
write_csv(merged, file.path(out_dir, "merged_analysis.csv"))

# Outputs to folder
message("Saved files to: ", out_dir)
message("  - trends_clean.csv       (", comma(nrow(trends_clean)), " rows)")
message("  - merged_analysis.csv    (", comma(nrow(merged)), " rows)")
message("Trends coverage: ", min(trends_clean$date, na.rm=TRUE), " to ", max(trends_clean$date, na.rm=TRUE))
message("Merged coverage: ", min(merged$week, na.rm=TRUE), " to ", max(merged$week, na.rm=TRUE))
message("Unique schools in merged: ", dplyr::n_distinct(merged$schname))
message("Share post-Scorecard weeks: ", round(mean(merged$post, na.rm=TRUE), 3))
