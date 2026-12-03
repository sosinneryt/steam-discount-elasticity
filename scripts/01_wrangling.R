# Script 01: Data Ingestion, Cleaning & Merging
# Swastik Pandey (25112323) - Steam Discount Elasticity & Retention Analysis

library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(data.table)

# Verify working directory contains required raw source files and folders
required_paths <- c(
  "applicationInformation.csv",
  "applicationGenres.csv",
  "applicationPublishers.csv",
  "PriceHistory",
  "PlayerCountHistoryPart1",
  "PlayerCountHistoryPart2"
)
missing_paths <- required_paths[!file.exists(required_paths)]
if (length(missing_paths) > 0) {
  stop("Missing required dataset files/folders in working directory: ", paste(missing_paths, collapse = ", "))
}

# 1. Read and filter game metadata
raw_info <- read.csv(
  "applicationInformation.csv",
  fileEncoding = "CP1252",
  na.strings = c("", "NA", "N/A"),
  stringsAsFactors = FALSE
)

clean_info <- raw_info %>%
  mutate(
    appid = as.integer(appid),
    name = str_trim(iconv(name, from = "CP1252", to = "UTF-8", sub = "")),
    releasedate = suppressWarnings(dmy(releasedate)),
    release_year = year(releasedate),
    freetoplay = as.integer(freetoplay)
  ) %>%
  filter(type == "game", freetoplay == 0, !is.na(releasedate))

# 2. Clean genres and publishers tables
genre_lines <- iconv(readLines("applicationGenres.csv", warn = FALSE), from = "CP1252", to = "UTF-8", sub = "")

genres_long <- tibble(raw_line = genre_lines) %>%
  filter(str_trim(raw_line) != "") %>%
  mutate(
    appid = as.integer(str_extract(raw_line, "^[0-9]+")),
    genre_str = str_remove(raw_line, "^[0-9]+,?")
  ) %>%
  filter(genre_str != "") %>%
  separate_longer_delim(genre_str, delim = ",") %>%
  mutate(genre = str_trim(genre_str)) %>%
  select(appid, genre)

genres_summary <- genres_long %>%
  group_by(appid) %>%
  summarise(
    genre_count = n(),
    is_indie = if_else(any(genre == "Indie"), "Indie", "Non-Indie"),
    primary_genre = first(genre),
    all_genres = paste(genre, collapse = "; "),
    .groups = "drop"
  )

pub_lines <- iconv(readLines("applicationPublishers.csv", warn = FALSE), from = "CP1252", to = "UTF-8", sub = "")

pubs_clean <- tibble(raw_line = pub_lines) %>%
  filter(str_trim(raw_line) != "") %>%
  mutate(
    appid = as.integer(str_extract(raw_line, "^[0-9]+")),
    pub_raw = str_remove(raw_line, "^[0-9]+,?"),
    primary_publisher = str_trim(str_remove_all(pub_raw, '\"'))
  ) %>%
  filter(primary_publisher != "") %>%
  select(appid, primary_publisher)

master_meta <- clean_info %>%
  inner_join(genres_summary, by = "appid") %>%
  left_join(pubs_clean, by = "appid") %>%
  mutate(
    primary_publisher = replace_na(primary_publisher, "Self-Published / Unknown"),
    game_age_years = round(as.numeric(difftime(as.Date("2020-08-12"), releasedate, units = "days")) / 365.25, 2)
  )

# 3. Stratified sample (150 Indie + 150 Non-Indie) and batch read via lapply
price_files <- list.files("PriceHistory", pattern = "\\.csv$", full.names = TRUE)
price_appids <- as.integer(str_remove(basename(price_files), "\\.csv$"))

player_files <- c(
  list.files("PlayerCountHistoryPart1", pattern = "\\.csv$", full.names = TRUE),
  list.files("PlayerCountHistoryPart2", pattern = "\\.csv$", full.names = TRUE)
)
player_appids <- as.integer(str_remove(basename(player_files), "\\.csv$"))

valid_appids <- Reduce(intersect, list(master_meta$appid, price_appids, player_appids))

set.seed(2026)
sampled_meta <- master_meta %>%
  filter(appid %in% valid_appids) %>%
  group_by(is_indie) %>%
  slice_sample(n = 150) %>%
  ungroup()

sampled_ids <- sampled_meta$appid
target_price_files <- price_files[price_appids %in% sampled_ids]
target_player_files <- player_files[player_appids %in% sampled_ids]

read_price_file <- function(filepath) {
  id <- as.integer(str_remove(basename(filepath), "\\.csv$"))
  dt <- fread(filepath, showProgress = FALSE)
  if (nrow(dt) == 0) return(NULL)
  
  dt[, `:=`(
    appid = id,
    Date = as.Date(Date),
    Initialprice = as.numeric(Initialprice),
    Finalprice = as.numeric(Finalprice),
    Discount = as.integer(Discount),
    is_discounted = ifelse(Discount > 0, 1L, 0L)
  )]
  as.data.frame(dt[!is.na(Date) & !is.na(Initialprice) & Initialprice > 0])
}

price_panel <- bind_rows(lapply(target_price_files, read_price_file))

read_player_daily <- function(filepath) {
  id <- as.integer(str_remove(basename(filepath), "\\.csv$"))
  dt <- fread(filepath, showProgress = FALSE)
  if (nrow(dt) == 0) return(NULL)
  
  dt[, date_str := substr(Time, 1, 10)]
  dt[, Playercount := as.numeric(Playercount)]
  
  agg <- dt[, .(
    daily_mean_players = mean(Playercount, na.rm = TRUE),
    daily_peak_players = ifelse(all(is.na(Playercount)), NA_real_, max(Playercount, na.rm = TRUE)),
    missing_intervals = sum(is.na(Playercount))
  ), by = date_str]
  
  agg[, `:=`(
    appid = id,
    Date = as.Date(date_str),
    daily_mean_players = ifelse(is.nan(daily_mean_players), NA_real_, daily_mean_players)
  )]
  agg[, date_str := NULL]
  as.data.frame(agg)
}

player_daily_panel <- bind_rows(lapply(target_player_files, read_player_daily))

# 4. Merge panels and fill isolated missing days
daily_panel <- price_panel %>%
  inner_join(player_daily_panel, by = c("appid", "Date")) %>%
  arrange(appid, Date) %>%
  group_by(appid) %>%
  fill(daily_mean_players, daily_peak_players, .direction = "downup") %>%
  ungroup() %>%
  filter(!is.na(daily_mean_players)) %>%
  inner_join(sampled_meta, by = "appid")

# 5. Save processed artifacts and audit funnel counts
dir.create("processed_data", showWarnings = FALSE)
saveRDS(sampled_meta, "processed_data/master_meta.rds")
saveRDS(genres_long, "processed_data/genres_long.rds")
saveRDS(daily_panel, "processed_data/daily_panel.rds")

funnel_summary <- data.frame(
  Stage = c(
    "Raw applicationInformation.csv",
    "Paid full games (valid release date)",
    "Matched with genre records",
    "Matched with Price & Player telemetry",
    "Stratified sample (150 Indie / 150 Non-Indie)",
    "Final daily_panel game-day rows"
  ),
  Count = c(
    nrow(raw_info),
    nrow(clean_info),
    nrow(master_meta),
    length(valid_appids),
    n_distinct(daily_panel$appid),
    nrow(daily_panel)
  )
)

saveRDS(funnel_summary, "processed_data/funnel_summary.rds")
print(funnel_summary)
print(table(daily_panel %>% distinct(appid, is_indie) %>% pull(is_indie)))