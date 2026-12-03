# Interactive Shiny Dashboard: Steam Discount Elasticity & Player Retention
# Swastik Pandey (25112323) - CHRIST (Deemed to be University), Pune Lavasa Campus

library(shiny)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# Load lightweight serialized artifacts from processed_data/
game_master <- readRDS("processed_data/game_master.rds")
regime_long <- readRDS("processed_data/regime_long.rds")
daily_panel <- readRDS("processed_data/daily_panel.rds")
diagnostic_matrix <- readRDS("processed_data/diagnostic_matrix.rds")
model_results <- readRDS("processed_data/model_results.rds")

archetype_choices <- c("All Archetypes", sort(unique(game_master$pricing_archetype)))
game_choices <- game_master %>%
  arrange(desc(overall_mean_players)) %>%
  mutate(label = sprintf("%s (%s | $%.2f)", name, is_indie, base_price))

theme_dash <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#111827"),
    plot.subtitle = element_text(size = 11, color = "#4B5563"),
    strip.text = element_text(face = "bold", size = 12),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { font-family: 'Segoe UI', Roboto, Helvetica, Arial, sans-serif; background-color: #F9FAFB; }
      .kpi-card { background: #FFFFFF; border: 1px solid #E5E7EB; border-radius: 8px; padding: 14px 18px; margin-bottom: 14px; box-shadow: 0 1px 2px rgba(0,0,0,0.04); }
      .kpi-title { font-size: 12px; text-transform: uppercase; color: #6B7280; font-weight: 600; letter-spacing: 0.04em; }
      .kpi-value { font-size: 24px; font-weight: 700; color: #111827; margin-top: 4px; }
      .kpi-sub { font-size: 12px; color: #4B5563; margin-top: 2px; }
    "))
  ),
  
  titlePanel(
    div(
      h2("Steam Discount Elasticity & Player Retention Explorer", style = "font-weight: 700; color: #111827; margin-bottom: 2px;"),
      p("Comparative Empirical Analysis of 300 Stratified Indie & Non-Indie Titles (144,310 Game-Day Observations, 2019–2020)",
        style = "color: #4B5563; font-size: 14px; margin-top: 0;")
    ),
    windowTitle = "Steam Discount Elasticity Dashboard | Swastik Pandey"
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Cohort Filters", style = "font-weight: 700; margin-top: 0;"),
      checkboxGroupInput(
        "segment_filter",
        "Market Segment:",
        choices = c("Indie", "Non-Indie"),
        selected = c("Indie", "Non-Indie")
      ),
      selectInput(
        "archetype_filter",
        "Pricing Archetype:",
        choices = archetype_choices,
        selected = "All Archetypes"
      ),
      sliderInput(
        "price_range",
        "Base Price Range ($ USD):",
        min = floor(min(game_master$base_price, na.rm = TRUE)),
        max = ceiling(max(game_master$base_price, na.rm = TRUE)),
        value = c(floor(min(game_master$base_price, na.rm = TRUE)),
                  ceiling(max(game_master$base_price, na.rm = TRUE))),
        step = 1,
        pre = "$"
      ),
      hr(),
      p(strong("Methodology:"), " Stratified sample (150 Indie, 150 Non-Indie) engineered from UNSW Canberra / Mendeley Data telemetry (DOI: 10.17632/ycy3sy3vj2.1).",
        style = "font-size: 12px; color: #4B5563;"),
      tags$a(
        href = "https://github.com/sosinneryt/steam-discount-elasticity",
        target = "_blank",
        class = "btn btn-default btn-sm btn-block",
        "View R Source & PDF Report on GitHub"
      )
    ),
    
    mainPanel(
      width = 9,
      fluidRow(
        column(3, div(class = "kpi-card", div(class = "kpi-title", "Filtered Titles"), div(class = "kpi-value", textOutput("kpi_n")), div(class = "kpi-sub", "Paid Steam Games"))),
        column(3, div(class = "kpi-card", div(class = "kpi-title", "Median Sale Depth"), div(class = "kpi-value", textOutput("kpi_depth")), div(class = "kpi-sub", "When Discounted"))),
        column(3, div(class = "kpi-card", div(class = "kpi-title", "Median Surge Ratio"), div(class = "kpi-value", textOutput("kpi_surge")), div(class = "kpi-sub", "Sale / Full-Price"))),
        column(3, div(class = "kpi-card", div(class = "kpi-title", "14-Day Retention"), div(class = "kpi-value", textOutput("kpi_ret")), div(class = "kpi-sub", "Post-Sale / Pre-Sale")))
      ),
      
      tabsetPanel(
        tabPanel(
          "1. Pricing Regimes & Archetypes",
          br(),
          plotOutput("plot_regimes", height = "370px"),
          hr(),
          plotOutput("plot_archetypes", height = "320px")
        ),
        
        tabPanel(
          "2. Discount Elasticity & Churn",
          br(),
          radioButtons(
            "elasticity_y",
            "Select Outcome Metric:",
            choices = c(
              "Active-Sale Surge Ratio (Sale / Full-Price Players)" = "sale_surge_ratio",
              "14-Day Post-Sale Retention Ratio (Post-Sale / Pre-Sale)" = "post_sale_retention_ratio"
            ),
            selected = "sale_surge_ratio",
            inline = TRUE
          ),
          plotOutput("plot_elasticity", height = "420px")
        ),
        
        tabPanel(
          "3. Individual Game Telemetry",
          br(),
          selectizeInput(
            "selected_appid",
            "Search & Select Any Title from the 300-Game Panel:",
            choices = setNames(game_choices$appid, game_choices$label),
            selected = game_choices$appid[1],
            width = "100%"
          ),
          plotOutput("plot_game_ts", height = "400px"),
          tableOutput("game_detail_tbl")
        ),
        
        tabPanel(
          "4. Statistical Audits & Models",
          br(),
          h4("Parametric & Non-Parametric Variable Audit (sapply)"),
          tableOutput("tbl_diagnostic"),
          hr(),
          h4("OLS Regression & Residual Diagnostics Summary"),
          tableOutput("tbl_ols_diag"),
          verbatimTextOutput("txt_hyp_tests")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  filtered_games <- reactive({
    req(input$segment_filter)
    df <- game_master %>%
      filter(
        is_indie %in% input$segment_filter,
        base_price >= input$price_range[1],
        base_price <= input$price_range[2]
      )
    if (input$archetype_filter != "All Archetypes") {
      df <- df %>% filter(pricing_archetype == input$archetype_filter)
    }
    df
  })
  
  output$kpi_n <- renderText({ nrow(filtered_games()) })
  output$kpi_depth <- renderText({
    val <- median(filtered_games()$avg_discount_depth, na.rm = TRUE)
    ifelse(is.na(val), "—", sprintf("%.1f%%", val))
  })
  output$kpi_surge <- renderText({
    val <- median(filtered_games()$sale_surge_ratio, na.rm = TRUE)
    ifelse(is.na(val), "—", sprintf("%.2fx", val))
  })
  output$kpi_ret <- renderText({
    val <- median(filtered_games()$post_sale_retention_ratio, na.rm = TRUE)
    ifelse(is.na(val), "—", sprintf("%.2fx", val))
  })
  
  output$plot_regimes <- renderPlot({
    ids <- filtered_games()$appid
    df_reg <- regime_long %>% filter(appid %in% ids)
    validate(need(nrow(df_reg) > 0, "No titles with complete sale cycles match the selected filters."))
    
    ggplot(df_reg, aes(x = Pricing_Regime, y = Concurrent_Players + 1, fill = is_indie)) +
      geom_boxplot(outlier.alpha = 0.25, width = 0.52) +
      facet_wrap(~ is_indie) +
      scale_y_log10(labels = comma) +
      scale_fill_manual(values = c("Indie" = "#4B5563", "Non-Indie" = "#111827")) +
      labs(
        title = "Concurrent Player Trajectory Across Pricing Regimes",
        subtitle = "Pre-Sale Baseline vs. Active Sale Window vs. 14-Day Post-Sale Retention (Log10 Scale)",
        x = "Pricing Regime Window", y = "Concurrent Players (+1, Log10)", fill = "Segment"
      ) + theme_dash
  })
  
  output$plot_archetypes <- renderPlot({
    df <- filtered_games()
    validate(need(nrow(df) > 0, "No titles match the selected filters."))
    
    df %>%
      count(is_indie, pricing_archetype) %>%
      group_by(is_indie) %>%
      mutate(pct = n / sum(n) * 100) %>%
      ggplot(aes(x = is_indie, y = pct, fill = pricing_archetype)) +
      geom_col(width = 0.5, color = "white") +
      geom_text(aes(label = ifelse(pct >= 6, sprintf("%.1f%%", pct), "")),
                position = position_stack(vjust = 0.5), color = "white", fontface = "bold", size = 3.8) +
      scale_fill_brewer(palette = "Dark2") +
      labs(
        title = "Pricing Archetype Composition by Segment",
        x = "Market Segment", y = "Share of Filtered Titles (%)", fill = "Archetype"
      ) + theme_dash
  })
  
  output$plot_elasticity <- renderPlot({
    df <- filtered_games() %>% filter(!is.na(.data[[input$elasticity_y]]))
    validate(need(nrow(df) > 2, "Not enough observations for regression fit."))
    
    y_label <- ifelse(
      input$elasticity_y == "sale_surge_ratio",
      "Active-Sale Surge Ratio (Log Scale)",
      "14-Day Post-Sale Retention Ratio (Log Scale)"
    )
    
    ggplot(df, aes(x = avg_discount_depth, y = .data[[input$elasticity_y]], color = is_indie)) +
      geom_point(alpha = 0.65, size = 2.4) +
      geom_smooth(method = "lm", se = TRUE, linewidth = 1.1) +
      facet_wrap(~ is_indie) +
      scale_y_log10() +
      scale_color_manual(values = c("Indie" = "#374151", "Non-Indie" = "#DC2626")) +
      labs(
        title = "Discount Depth vs. Engagement / Retention Elasticity",
        subtitle = "OLS Trendlines with 95% Confidence Bands Across Filtered Cohort",
        x = "Average Discount Depth When On Sale (%)", y = y_label, color = "Segment"
      ) + theme_dash
  })
  
  output$plot_game_ts <- renderPlot({
    req(input$selected_appid)
    id <- as.integer(input$selected_appid)
    ts_df <- daily_panel %>% filter(appid == id) %>% arrange(Date)
    validate(need(nrow(ts_df) > 0, "Telemetry unavailable for selected title."))
    
    title_name <- ts_df$name[1]
    sale_days <- ts_df %>% filter(is_discounted == 1)
    
    ggplot(ts_df, aes(x = Date, y = daily_mean_players)) +
      geom_vline(data = sale_days, aes(xintercept = Date), color = "#FCA5A5", alpha = 0.25, linewidth = 0.8) +
      geom_line(color = "#111827", linewidth = 0.7) +
      scale_y_continuous(labels = comma) +
      labs(
        title = sprintf("Daily Mean Concurrent Players: %s", title_name),
        subtitle = "Pink vertical bands indicate active Steam promotional discount days",
        x = "Date", y = "Daily Mean Concurrent Players"
      ) + theme_dash
  })
  
  output$game_detail_tbl <- renderTable({
    req(input$selected_appid)
    game_master %>%
      filter(appid == as.integer(input$selected_appid)) %>%
      select(
        Title = name, Segment = is_indie, Archetype = pricing_archetype,
        `Base Price ($)` = base_price, `Discount Freq (%)` = discount_freq_pct,
        `Avg Depth (%)` = avg_discount_depth, `Sale Surge` = sale_surge_ratio,
        `14d Retention` = post_sale_retention_ratio
      )
  })
  
  output$tbl_diagnostic <- renderTable({
    df <- as.data.frame(diagnostic_matrix)
    cbind(Variable = rownames(df), df)
  })
  
  output$tbl_ols_diag <- renderTable({
    model_results$ols_diagnostics
  })
  
  output$txt_hyp_tests <- renderPrint({
    cat("=== Chi-Square & Fisher's Exact Test (Segment vs. Pricing Archetype) ===\n")
    print(model_results$chisq_archetype)
    print(model_results$fisher_archetype)
    cat("\n=== Log-Normal vs. Exponential MLE AIC Comparison ===\n")
    cat(sprintf("Log-Normal AIC: %.2f | Exponential AIC: %.2f | Delta AIC: %.2f\n",
                AIC(model_results$fit_lnorm), AIC(model_results$fit_exp),
                AIC(model_results$fit_lnorm) - AIC(model_results$fit_exp)))
  })
}

shinyApp(ui = ui, server = server)