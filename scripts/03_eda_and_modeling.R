# Script 03: Exploratory Data Analysis, Statistical Modeling & Visuals
# Swastik Pandey (25112323) - Steam Discount Elasticity & Retention Analysis

library(MASS)      # Load before dplyr to prevent MASS::select() masking dplyr::select()
library(dplyr)
library(tidyr)
library(ggplot2)

# Verify required intermediate artifacts from Script 02 exist
required_rds <- c(
  "processed_data/game_master.rds",
  "processed_data/regime_long.rds",
  "processed_data/regime_wider_summary.rds",
  "processed_data/diagnostic_matrix.rds"
)
missing_rds <- required_rds[!file.exists(required_rds)]
if (length(missing_rds) > 0) {
  stop("Missing intermediate files. Run 02_functions_and_apply.R first: ", paste(missing_rds, collapse = ", "))
}

game_master <- readRDS("processed_data/game_master.rds")
regime_long <- readRDS("processed_data/regime_long.rds")
regime_wider_summary <- readRDS("processed_data/regime_wider_summary.rds")
diagnostic_matrix <- readRDS("processed_data/diagnostic_matrix.rds")

dir.create("processed_data/plots", showWarnings = FALSE, recursive = TRUE)

# 1. Segment breakdown, Chi-Square / Fisher's Exact test & Wilcoxon tests
archetype_crosstab <- table(game_master$is_indie, game_master$pricing_archetype)
print(archetype_crosstab)
print(round(prop.table(archetype_crosstab, margin = 1) * 100, 1))

chisq_archetype <- chisq.test(archetype_crosstab)
fisher_archetype <- fisher.test(archetype_crosstab)
print(chisq_archetype)
print(fisher_archetype)

wilcox_surge <- wilcox.test(sale_surge_ratio ~ is_indie, data = game_master)
wilcox_retention <- wilcox.test(post_sale_retention_ratio ~ is_indie, data = game_master)
wilcox_depth <- wilcox.test(avg_discount_depth ~ is_indie, data = game_master)

print(wilcox_surge)
print(wilcox_retention)
print(wilcox_depth)

# 2. Fit Log-Normal vs Exponential distributions on concurrent players
positive_players <- game_master$overall_mean_players[game_master$overall_mean_players > 0]

fit_lnorm <- fitdistr(positive_players, densfun = "lognormal")
fit_exp <- fitdistr(positive_players, densfun = "exponential")

print(round(fit_lnorm$estimate, 4))
print(c(LogNormal_AIC = round(AIC(fit_lnorm), 2), Exponential_AIC = round(AIC(fit_exp), 2)))

# 3. Pearson correlations and multiple linear regression models
cor_data <- game_master %>%
  filter(!is.na(sale_surge_ratio), !is.na(post_sale_retention_ratio), overall_mean_players > 0) %>%
  mutate(
    log_players = log(overall_mean_players + 1),
    log_surge = log(sale_surge_ratio),
    log_retention = log(post_sale_retention_ratio)
  )

cor_test_surge <- cor.test(cor_data$avg_discount_depth, cor_data$log_surge, method = "pearson")
cor_test_ret <- cor.test(cor_data$log_surge, cor_data$log_retention, method = "pearson")
cor_test_price <- cor.test(cor_data$base_price, cor_data$log_players, method = "pearson")

print(cor_test_surge)
print(cor_test_ret)
print(cor_test_price)

lm_engagement <- lm(
  log_players ~ base_price + discount_freq_pct + avg_discount_depth + is_indie + game_age_years,
  data = cor_data
)
print(summary(lm_engagement))

lm_retention <- lm(
  log_retention ~ log_surge + avg_discount_depth + base_price + is_indie,
  data = cor_data
)
print(summary(lm_retention))

# 4. Standard OLS residual diagnostics (normality, skewness & heteroskedasticity checks)
check_ols_residuals <- function(model, model_name) {
  res <- residuals(model)
  fit <- fitted(model)
  # Breusch-Pagan style auxiliary regression: squared residuals on fitted values
  bp_aux <- lm(res^2 ~ fit)
  bp_p <- summary(bp_aux)$coefficients[2, 4]
  sw_test <- shapiro.test(res)
  
  data.frame(
    Model = model_name,
    Residual_Mean = round(mean(res), 6),
    Residual_SD = round(sd(res), 4),
    Residual_Skew = round(mean(((res - mean(res)) / sd(res))^3), 3),
    Shapiro_W = round(as.numeric(sw_test$statistic), 4),
    Shapiro_p = signif(sw_test$p.value, 4),
    Aux_BP_p = signif(bp_p, 4)
  )
}

ols_diagnostics <- bind_rows(
  check_ols_residuals(lm_engagement, "Model 1: log_players"),
  check_ols_residuals(lm_retention, "Model 2: log_retention")
)
print(ols_diagnostics)

# 5. Generate publication-grade ggplot2 charts (300 DPI)
theme_academic <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13, color = "#111827"),
    plot.subtitle = element_text(size = 10, color = "#4B5563"),
    strip.text = element_text(face = "bold", size = 11),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

# Figure 3: Fitted Log-Normal density on natural log scale ln(Players)
p1 <- ggplot(data.frame(log_p = log(positive_players)), aes(x = log_p)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#1F2937", color = "white", alpha = 0.85) +
  stat_function(
    fun = dnorm,
    args = list(mean = fit_lnorm$estimate["meanlog"], sd = fit_lnorm$estimate["sdlog"]),
    color = "#DC2626", linewidth = 1.2
  ) +
  labs(
    title = "Empirical Distribution & Fitted Log-Normal Density of Concurrent Players",
    subtitle = sprintf("MLE Fit on log(Players): meanlog = %.2f, sdlog = %.2f (Log-Normal AIC = %.0f vs Exponential AIC = %.0f)",
                       fit_lnorm$estimate["meanlog"], fit_lnorm$estimate["sdlog"], AIC(fit_lnorm), AIC(fit_exp)),
    x = "Natural Log of Mean Daily Concurrent Players, ln(Players)",
    y = "Probability Density"
  ) +
  theme_academic

ggsave("processed_data/plots/fig1_lognormal_fit.png", p1, width = 8.5, height = 5, dpi = 300)

# Figure 2: Pricing regime boxplots across segments
p2 <- ggplot(regime_long, aes(x = Pricing_Regime, y = Concurrent_Players + 1, fill = is_indie)) +
  geom_boxplot(outlier.alpha = 0.25, width = 0.55) +
  facet_wrap(~ is_indie) +
  scale_y_log10(labels = scales::comma) +
  scale_fill_manual(values = c("Indie" = "#4B5563", "Non-Indie" = "#111827")) +
  labs(
    title = "Player Engagement Trajectory Across Steam Pricing Regimes",
    subtitle = "Comparison of Pre-Sale Baseline, Active Discount Window, and 14-Day Post-Sale Retention (Log10 Scale)",
    x = "Pricing Regime Window",
    y = "Concurrent Players (+1, Log10 Scale)",
    fill = "Market Segment"
  ) +
  theme_academic

ggsave("processed_data/plots/fig2_regime_trajectories.png", p2, width = 9, height = 5.2, dpi = 300)

# Figure 4: Discount depth vs sale surge linear regression
p3 <- ggplot(cor_data, aes(x = avg_discount_depth, y = sale_surge_ratio, color = is_indie)) +
  geom_point(alpha = 0.55, size = 2) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1) +
  facet_wrap(~ is_indie) +
  scale_y_log10() +
  scale_color_manual(values = c("Indie" = "#374151", "Non-Indie" = "#B91C1C")) +
  labs(
    title = "Discount Depth vs. Active Sale Player Surge Ratio",
    subtitle = sprintf("Pearson Correlation (Depth vs. Log Surge): r = %.3f (p = %s)",
                       cor_test_surge$estimate, format.pval(cor_test_surge$p.value, digits = 3)),
    x = "Average Discount Depth When On Sale (%)",
    y = "Sale Surge Ratio (Sale / Full-Price Players, Log Scale)",
    color = "Market Segment"
  ) +
  theme_academic

ggsave("processed_data/plots/fig3_discount_surge_lm.png", p3, width = 9, height = 5.2, dpi = 300)

# Figure 1: Pricing archetype composition by segment
p4 <- game_master %>%
  count(is_indie, pricing_archetype) %>%
  group_by(is_indie) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ggplot(aes(x = is_indie, y = pct, fill = pricing_archetype)) +
  geom_col(width = 0.55, color = "white") +
  geom_text(
    aes(label = ifelse(pct >= 6, sprintf("%.1f%%", pct), ""),
        color = pricing_archetype == "Premium Moderate Discounter"),
    position = position_stack(vjust = 0.5),
    fontface = "bold", size = 3.5, show.legend = FALSE
  ) +
  scale_color_manual(values = c("FALSE" = "white", "TRUE" = "#111827")) +
  scale_fill_brewer(palette = "Greys", direction = -1) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    title = "Distribution of Algorithmic Pricing Archetypes by Segment",
    subtitle = "Classified via Custom User-Defined Control-Flow Function (classify_pricing_archetype)",
    x = "Market Segment",
    y = "Share of Titles (%)",
    fill = "Pricing Archetype"
  ) +
  theme_academic

ggsave("processed_data/plots/fig4_pricing_archetypes.png", p4, width = 8.5, height = 5.4, dpi = 300)

# 6. Export residual diagnostic panel (2x2 grid per model) for portfolio appendix
png("processed_data/plots/fig5_ols_diagnostics.png", width = 10, height = 5, units = "in", res = 300)
par(mfrow = c(1, 2))
plot(lm_engagement, which = 1, main = "Model 1: Residuals vs Fitted")
plot(lm_retention, which = 1, main = "Model 2: Residuals vs Fitted")
dev.off()

# Save all modeling & diagnostic objects
saveRDS(list(
  archetype_crosstab = archetype_crosstab,
  chisq_archetype = chisq_archetype,
  fisher_archetype = fisher_archetype,
  wilcox_surge = wilcox_surge,
  wilcox_retention = wilcox_retention,
  wilcox_depth = wilcox_depth,
  fit_lnorm = fit_lnorm,
  fit_exp = fit_exp,
  lm_engagement = lm_engagement,
  lm_retention = lm_retention,
  ols_diagnostics = ols_diagnostics
), "processed_data/model_results.rds")