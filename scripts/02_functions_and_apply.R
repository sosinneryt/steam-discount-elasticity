# Script 02: Custom Functions, Apply-Family Summaries & Reshaping
# Swastik Pandey (25112323) - Steam Discount Elasticity & Retention Analysis

library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)

# Verify required intermediate artifacts from Script 01 exist
required_rds <- c(
  "processed_data/daily_panel.rds",
  "processed_data/master_meta.rds",
  "processed_data/genres_long.rds"
)
missing_rds <- required_rds[!file.exists(required_rds)]
if (length(missing_rds) > 0) {
  stop("Missing intermediate files. Run 01_wrangling.R first: ", paste(missing_rds, collapse = ", "))
}

daily_panel <- readRDS("processed_data/daily_panel.rds")
master_meta <- readRDS("processed_data/master_meta.rds")
genres_long <- readRDS("processed_data/genres_long.rds")

# 1. Game-level pricing and engagement summary
game_summary <- daily_panel %>%
  group_by(appid, name, is_indie, primary_genre, primary_publisher, release_year, game_age_years) %>%
  summarise(
    total_days = n(),
    base_price = max(Initialprice, na.rm = TRUE),
    discount_days = sum(is_discounted == 1),
    discount_freq_pct = round((discount_days / total_days) * 100, 2),
    avg_discount_depth = ifelse(
      discount_days > 0,
      round(mean(Discount[is_discounted == 1], na.rm = TRUE), 2),
      0
    ),
    max_discount_depth = max(Discount, na.rm = TRUE),
    overall_mean_players = round(mean(daily_mean_players, na.rm = TRUE), 2),
    overall_median_players = round(median(daily_mean_players, na.rm = TRUE), 2),
    full_price_players = ifelse(
      sum(is_discounted == 0) > 0,
      median(daily_mean_players[is_discounted == 0], na.rm = TRUE),
      NA_real_
    ),
    sale_players = ifelse(
      sum(is_discounted == 1) > 0,
      median(daily_mean_players[is_discounted == 1], na.rm = TRUE),
      NA_real_
    ),
    .groups = "drop"
  ) %>%
  mutate(
    sale_surge_ratio = ifelse(
      !is.na(sale_players) & !is.na(full_price_players),
      round((sale_players + 1) / (full_price_players + 1), 3),
      NA_real_
    )
  )

# 2. Function 1: Classify pricing strategy per game
classify_pricing_archetype <- function(base_price, freq_pct, avg_depth) {
  stopifnot(
    length(base_price) == length(freq_pct),
    length(freq_pct) == length(avg_depth)
  )
  
  n <- length(base_price)
  archetype <- character(n)
  
  for (i in seq_len(n)) {
    p <- base_price[i]
    f <- freq_pct[i]
    d <- avg_depth[i]
    
    if (is.na(f) || is.na(d)) {
      archetype[i] <- "Unclassified"
    } else if (f < 5 || d == 0) {
      archetype[i] <- "Evergreen Full-Price"
    } else if (d >= 65 && f >= 25) {
      archetype[i] <- "Chronic Deep-Discounter"
    } else if (d >= 50) {
      archetype[i] <- "Aggressive Event Discounter"
    } else if (p <= 15) {
      archetype[i] <- "Budget Tactical Discounter"
    } else {
      archetype[i] <- "Premium Moderate Discounter"
    }
  }
  archetype
}

game_summary <- game_summary %>%
  mutate(pricing_archetype = classify_pricing_archetype(base_price, discount_freq_pct, avg_discount_depth))

# 3. Function 2: Calculate 14-day post-sale player retention across game splits
compute_post_sale_retention <- function(df_game) {
  stopifnot(all(c("appid", "Date", "is_discounted", "daily_mean_players") %in% names(df_game)))
  
  df_game <- df_game %>% arrange(Date)
  n <- nrow(df_game)
  sale_end_idx <- which(df_game$is_discounted == 0 & lag(df_game$is_discounted, default = 0) == 1)
  
  empty_row <- data.frame(
    appid = df_game$appid[1],
    valid_sale_cycles = 0L,
    pre_sale_baseline = NA_real_,
    post_sale_14d_players = NA_real_,
    post_sale_retention_ratio = NA_real_
  )
  
  if (length(sale_end_idx) == 0) return(empty_row)
  
  retention_ratios <- numeric(0)
  pre_vals <- numeric(0)
  post_vals <- numeric(0)
  
  for (idx in sale_end_idx) {
    if (idx > 21 && (idx + 13) <= n) {
      post_window <- df_game$is_discounted[idx:(idx + 13)]
      if (all(post_window == 0)) {
        lookback <- df_game[(idx - 21):(idx - 1), ]
        pre_full <- lookback$daily_mean_players[lookback$is_discounted == 0]
        
        if (length(pre_full) >= 3) {
          pre_mean <- mean(pre_full, na.rm = TRUE)
          post_mean <- mean(df_game$daily_mean_players[idx:(idx + 13)], na.rm = TRUE)
          
          pre_vals <- c(pre_vals, pre_mean)
          post_vals <- c(post_vals, post_mean)
          retention_ratios <- c(retention_ratios, (post_mean + 1) / (pre_mean + 1))
        }
      }
    }
  }
  
  if (length(retention_ratios) == 0) return(empty_row)
  
  data.frame(
    appid = df_game$appid[1],
    valid_sale_cycles = length(retention_ratios),
    pre_sale_baseline = round(mean(pre_vals, na.rm = TRUE), 2),
    post_sale_14d_players = round(mean(post_vals, na.rm = TRUE), 2),
    post_sale_retention_ratio = round(median(retention_ratios, na.rm = TRUE), 3)
  )
}

game_splits <- split(daily_panel, daily_panel$appid)
retention_df <- bind_rows(lapply(game_splits, compute_post_sale_retention))

game_master <- game_summary %>%
  left_join(retention_df, by = "appid")

# 4. Group comparisons and metric audit using tapply and sapply
surge_by_segment <- tapply(game_master$sale_surge_ratio, game_master$is_indie, median, na.rm = TRUE)
print(round(surge_by_segment, 3))

depth_by_archetype <- tapply(game_master$avg_discount_depth, game_master$pricing_archetype, mean, na.rm = TRUE)
print(round(depth_by_archetype, 2))

custom_metric_audit <- function(x) {
  x_clean <- x[!is.na(x)]
  m <- mean(x_clean)
  s <- sd(x_clean)
  med <- median(x_clean)
  iqr_val <- IQR(x_clean)
  skew <- mean(((x_clean - m) / s)^3)
  c(
    N = length(x_clean),
    Mean = round(m, 2),
    SD = round(s, 2),
    Median = round(med, 2),
    IQR = round(iqr_val, 2),
    Skewness = round(skew, 2)
  )
}

numeric_cols <- game_master %>%
  select(
    base_price,
    discount_freq_pct,
    avg_discount_depth,
    overall_mean_players,
    sale_surge_ratio,
    post_sale_retention_ratio
  )

diagnostic_matrix <- t(sapply(numeric_cols, custom_metric_audit))
print(diagnostic_matrix)

# 5. Reshape regime trajectories with pivot_longer and pivot_wider
regime_long <- game_master %>%
  filter(!is.na(pre_sale_baseline), !is.na(sale_players), !is.na(post_sale_14d_players)) %>%
  select(
    appid, name, is_indie, pricing_archetype,
    Pre_Sale = pre_sale_baseline,
    Active_Sale = sale_players,
    Post_Sale_14d = post_sale_14d_players
  ) %>%
  pivot_longer(
    cols = c(Pre_Sale, Active_Sale, Post_Sale_14d),
    names_to = "Pricing_Regime",
    values_to = "Concurrent_Players"
  ) %>%
  mutate(
    Pricing_Regime = factor(Pricing_Regime, levels = c("Pre_Sale", "Active_Sale", "Post_Sale_14d"))
  )

regime_wider_summary <- regime_long %>%
  group_by(is_indie, Pricing_Regime) %>%
  summarise(Median_Players = round(median(Concurrent_Players, na.rm = TRUE), 2), .groups = "drop") %>%
  pivot_wider(
    names_from = Pricing_Regime,
    values_from = Median_Players
  ) %>%
  mutate(
    Surge_Pct = round(((Active_Sale - Pre_Sale) / Pre_Sale) * 100, 1),
    Net_Retention_Pct = round(((Post_Sale_14d - Pre_Sale) / Pre_Sale) * 100, 1)
  )

print(regime_wider_summary)

# 6. Save artifacts for Script 03 and formal report tables
apply_summaries <- list(
  surge_by_segment = surge_by_segment,
  depth_by_archetype = depth_by_archetype,
  diagnostic_matrix = as.data.frame(diagnostic_matrix)
)

saveRDS(game_master, "processed_data/game_master.rds")
saveRDS(regime_long, "processed_data/regime_long.rds")
saveRDS(regime_wider_summary, "processed_data/regime_wider_summary.rds")
saveRDS(diagnostic_matrix, "processed_data/diagnostic_matrix.rds")
saveRDS(apply_summaries, "processed_data/apply_summaries.rds")