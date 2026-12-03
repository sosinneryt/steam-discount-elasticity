# Discount Elasticity and Player Retention Dynamics on Steam: A Comparative Empirical Analysis of Indie and Non-Indie Titles (2019–2020)

**Author:** Swastik Pandey (BSc Economics & Statistics, CHRIST University, Pune Lavasa Campus)  
**Advisor:** Dr. Ramesh Gangavath, Assistant Professor, Department of Statistics and Data Science  
**Interactive Dashboard:** [Launch Live Shiny Explorer](https://pandeyswastik.shinyapps.io/steam-discount-elasticity/)  
**Full Report:** [Download Empirical Report (PDF)](report/Swastik%20Pandey_CIA%203%20Mini%20Data%20Analytics%20Project%20-%20Steam%20Discount%20Elasticity%20and%20Player%20Retention%20Dynamics.pdf)

---

## Executive Summary

Promotional discounting on digital game storefronts presents a core commercial trade-off: steep price reductions generate immediate spikes in concurrent player activity, yet risk eroding long-term pricing power and attracting transient bargain hunters who churn once full pricing resumes.

This study engineers a **144,310-row longitudinal panel** across **300 paid Steam titles** (stratified equally into **150 Indie** and **150 Non-Indie** releases) from raw Windows-1252 metadata, ragged headerless genre/publisher text logs, and high-frequency 5-minute concurrent player histories. Using Maximum Likelihood distribution fitting, non-parametric hypothesis tests, and log-linear Ordinary Least Squares (OLS) regression, the analysis quantifies immediate promotional demand elasticity and 14-day post-sale retention.

---

## Key Empirical Findings

- **Heavy-Tailed Log-Normal Engagement Regime:** Concurrent player engagement across paid Steam titles follows a heavily right-skewed **Log-Normal distribution** ($\mu_{\log} = 4.1939$, $\sigma_{\log} = 2.4882$, $\text{AIC} = 3,918.63$), decisively outperforming an Exponential decay model ($\text{AIC} = 4,812.60$; $\Delta\text{AIC} = -893.97$).
- **Pricing Archetype Composition ($\chi^2$ & Fisher's Exact):** *Aggressive Event Discounters* dominate both Indie (**68.7%**) and Non-Indie (**75.3%**) catalogs. Contingency-table testing shows marginally significant segment divergence ($\chi^2 = 8.2394$, $\text{df} = 4$, $p = 0.0832$; two-sided Fisher's exact $p = 0.0757$), driven by Indie concentration in *Budget Tactical Discounters* (18 Indie vs. 5 Non-Indie titles; standardized residual $= \pm 2.821$).
- **Segment Asymmetry Across Pricing Regimes:** Non-Indie titles capture both a higher median active-sale surge (**+43.5%** vs. **+28.4%** for Indie) and nearly triple the net 14-day post-sale retention lift (**+38.1%** vs. **+12.8%**; Wilcoxon rank-sum $p = 0.0814$).
- **Quality-Signaling vs. Discount-Dilution Paradox (OLS Model 1, $R^2 = 0.3212$):** Each additional $1 in `base_price` is associated with a $+0.0593$ increase in $\log(\text{Mean Players} + 1)$ ($\approx +6.1\%$ engagement, $p = 1.03 \times 10^{-13}$), whereas deeper `avg_discount_depth` negatively correlates with baseline engagement ($\hat{\beta} = -0.0192$, $p = 0.0085$) and `discount_freq_pct` shows no statistically significant effect ($p = 0.3606$).
- **~59% Post-Sale Concurrency Decay & Bargain-Hunter Churn (OLS Model 2, $R^2 = 0.2948$):** Retention elasticity with respect to active-sale surge is $\hat{\beta} = 0.4071$ ($p < 2 \times 10^{-16}$)—meaning a 10% sale spike yields only a **~4.1%** sustained lift 14 days later (~59% post-sale decay). Holding surge constant, deeper discounting actively drags down 14-day retention ($\hat{\beta} = -0.0012$, $p = 0.0370$).

---

## Visual Overview

### 1. Algorithmic Pricing Archetypes by Market Segment
![Pricing Archetypes](figures/fig4_pricing_archetypes.png)

### 2. Player Engagement Trajectory Across Pricing Regimes
![Regime Trajectories](figures/fig2_regime_trajectories.png)

### 3. Fitted Log-Normal Density of Concurrent Players
![Log-Normal Fit](figures/fig1_lognormal_fit.png)

---

## Repository Structure

```text
├── README.md
├── .gitignore
├── app.R                           # Interactive R Shiny dashboard (deployed on shinyapps.io)
├── report/
│   └── Swastik Pandey_CIA 3...pdf  # Complete 39-page empirical PDF report
├── scripts/
│   ├── 01_wrangling.R              # CP1252 transcoding, regex parsing, 5-min downsampling
│   ├── 02_functions_and_apply.R    # Control-flow UDFs, split()+lapply() retention engine
│   └── 03_eda_and_modeling.R       # MLE distribution fitting, Wilcoxon/Chi-sq tests, OLS
├── processed_data/                 # All 10 serialized .rds outputs (~1.07 MB)
│   ├── daily_panel.rds             # 144,310-row clean longitudinal game-day panel
│   ├── game_master.rds             # 300-title summary metrics, archetypes & retention
│   ├── regime_long.rds             # Reshaped Pre-Sale / Active-Sale / Post-Sale 14d panel
│   └── model_results.rds           # Saved fitdistr, Wilcoxon, Chi-sq, Fisher & lm objects
└── figures/                        # Publication-grade 300 DPI ggplot2 & diagnostic visuals
