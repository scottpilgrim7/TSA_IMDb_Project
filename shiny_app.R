# --- Load Required Libraries ---
library(tseries)
library(vars)
library(mgcv)
library(lubridate)
library(dplyr)
library(imputeTS)
library(tidyverse)
library(forecast)
library(shiny)
library(shinydashboard)
library(ggplot2)
library(zoo)
library(tsibble)
library(car)
library(multcomp)

# --- Data Preparation ---
dataset <- read.csv('Imdb_Movie_Dataset.csv')

filtered_data <- dataset[grepl("English", dataset$spoken_languages),]
filtered_data <- filtered_data[filtered_data$adult == FALSE,]
filtered_data$release_date <- parse_date_time(filtered_data$release_date, orders = c('mdy', 'ymd'))
filtered_data$release_year <- year(filtered_data$release_date)
filtered_data$release_quarter <- quarter(filtered_data$release_date)
filtered_data <- filtered_data[(filtered_data$release_year < 2025) & (filtered_data$status == 'Released'),]

filtered_data$CRR <- ifelse(
  filtered_data$revenue == 0,
  NA,
  round(filtered_data$budget / filtered_data$revenue, 3)
)
filtered_data$approval_index <- ifelse(
  filtered_data$vote_count == 0,
  NA,
  round(log(filtered_data$vote_count) * filtered_data$vote_average, 2)
)

prod_counts <- filtered_data %>%
  mutate(production_companies = str_split(production_companies, ",\\s*")) %>%
  unnest(production_companies) %>%
  mutate(production_companies = str_trim(production_companies)) %>%
  count(production_companies, sort = TRUE)
cleaned_prod_counts <- prod_counts %>% filter(production_companies != "", !is.na(production_companies))
popular_prods <- cleaned_prod_counts %>% filter(n >= 100) %>% pull(production_companies)
filtered_data <- filtered_data %>% filter(str_detect(production_companies, str_c(popular_prods, collapse = "|")))

data_vis_df <- filtered_data[, c("release_quarter", "release_year", "approval_index", "genres", "production_companies")]
data_vis_df$genres <- sub(",.*", "", data_vis_df$genres)
data_vis_df$decade <- floor(data_vis_df$release_year / 10) * 10

top_companies <- names(sort(table(data_vis_df$production_companies), decreasing = TRUE))[1:10]

# --- Shiny UI ---
ui <- dashboardPage(
  dashboardHeader(title = "Movie Score Analysis"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Scatter Plot", tabName = "dashboard", icon = icon("film")),
      menuItem("Trend & Seasonality", tabName = "trend", icon = icon("chart-line")),
      menuItem("Forecasting", tabName = "forecasting", icon = icon("chart-area")),
      selectInput(
        inputId = "selected_quarters",
        label = "Select Quarters:",
        choices = c("Q1" = 1, "Q2" = 2, "Q3" = 3, "Q4" = 4),
        selected = c(1, 2, 3, 4),
        multiple = TRUE
      ),
      selectInput(
        inputId = "selected_decades",
        label = "Select Decades:",
        choices = sort(unique(data_vis_df$decade)),
        selected = sort(unique(data_vis_df$decade)),
        multiple = TRUE
      ),
      selectInput(
        inputId = "selected_genres",
        label = "Select Genres:",
        choices = sort(unique(data_vis_df$genres)),
        selected = unique(data_vis_df$genres),
        multiple = TRUE
      ),
      selectInput(
        inputId = "selected_production_companies",
        label = "Select Production Companies (Top 10):",
        choices = top_companies,
        selected = top_companies,
        multiple = TRUE
      ),
      helpText("Filters apply to all tabs.")
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "dashboard",
              fluidRow(
                box(
                  title = "Average Score by Year and Quarter",
                  width = 12,
                  status = "primary",
                  solidHeader = TRUE,
                  plotOutput("scorePlot", height = "400px")
                )
              ),
              fluidRow(
                box(
                  title = "ANOVA & Tukey HSD Results",
                  width = 12,
                  status = "warning",
                  solidHeader = TRUE,
                  verbatimTextOutput("anovaResults"),
                  verbatimTextOutput("tukeyResults"),
                  verbatimTextOutput("anovaInterpretation")
                )
              )
      ),
      tabItem(tabName = "trend",
              fluidRow(
                box(
                  title = "Trend + Seasonality Analysis (GAM)",
                  width = 12,
                  status = "primary",
                  solidHeader = TRUE,
                  plotOutput("trendSznPlot", height = "400px")
                )
              )
      ),
      tabItem(tabName = "forecasting",
              fluidRow(
                box(
                  title = "ARIMA Forecasting",
                  width = 12,
                  status = "primary",
                  solidHeader = TRUE,
                  plotOutput("arimaPlot"),
                  tableOutput("arimaMetrics")
                )
              ),
              fluidRow(
                box(
                  title = "SARIMA Forecasting",
                  width = 12,
                  status = "primary",
                  solidHeader = TRUE,
                  plotOutput("sarimaPlot"),
                  tableOutput("sarimaMetrics")
                )
              ),
              fluidRow(
                box(
                  title = "Exponential Smoothing",
                  width = 12,
                  status = "primary",
                  solidHeader = TRUE,
                  plotOutput("expsmoothPlot"),
                  tableOutput("expsmoothMetrics")
                )
              )
      )
    )
  )
)

# --- Shiny Server ---
server <- function(input, output) {
  # Reactive: filtered data
  filtered_data_reactive <- reactive({
    data_vis_df[
      data_vis_df$release_quarter %in% as.numeric(input$selected_quarters) &
        data_vis_df$decade %in% input$selected_decades &
        data_vis_df$genres %in% input$selected_genres &
        data_vis_df$production_companies %in% input$selected_production_companies,
    ]
  })
  
  # Plot: Average score
  output$scorePlot <- renderPlot({
    ggplot(filtered_data_reactive(), aes(x = release_year, y = approval_index, color = factor(release_quarter))) +
      geom_point(alpha = 0.6) +
      geom_smooth(method = "lm", se = FALSE) +
      labs(x = "Release Year", y = "Approval Index", color = "Quarter") +
      theme_minimal()
  })
  
  # ANOVA & Tukey HSD
  output$anovaResults <- renderPrint({
    df <- filtered_data_reactive()
    aov_model <- aov(approval_index ~ factor(release_quarter), data = df)
    summary(aov_model)
  })
  
  output$tukeyResults <- renderPrint({
    df <- filtered_data_reactive()
    aov_model <- aov(approval_index ~ factor(release_quarter), data = df)
    TukeyHSD(aov_model)
  })
  
  output$anovaInterpretation <- renderPrint({
    cat("Interpretation: If the ANOVA p-value is below 0.05, we reject the null hypothesis and conclude that the mean approval index differs across quarters.\n",
        "Tukey HSD results help us identify which specific pairs of quarters have significant differences.")
  })
  
  # Trend & seasonality
  output$trendSznPlot <- renderPlot({
    df <- filtered_data_reactive()
    req(nrow(df) > 8)
    df <- df[order(df$release_year, df$release_quarter), ]
    df <- df[!is.na(df$approval_index), ]
    df$time_pts <- 1:nrow(df)
    df$seasonality <- factor(df$release_quarter)
    df$time_label <- paste0(df$release_year, "-Q", df$release_quarter)
    gam_trend_szn <- gam(approval_index ~ s(time_pts) + seasonality, data = df)
    gam_trend_only <- gam(approval_index ~ s(time_pts), data = df)
    df$fitted_szn <- fitted(gam_trend_szn)
    df$fitted_trend <- fitted(gam_trend_only)
    ggplot(df, aes(x = time_pts)) +
      geom_line(aes(y = approval_index, color = "Actual"), size = 1, alpha = 0.6) +
      geom_line(aes(y = fitted_szn, color = "GAM: Trend + Seasonality"), size = 1) +
      geom_line(aes(y = fitted_trend, color = "GAM: Trend Only"), size = 1, linetype = "dashed") +
      scale_color_manual(values = c("Actual" = "black",
                                    "GAM: Trend + Seasonality" = "red",
                                    "GAM: Trend Only" = "orange")) +
      scale_x_continuous(
        breaks = df$time_pts[seq(1, nrow(df), length.out = 12)],
        labels = df$time_label[seq(1, nrow(df), length.out = 12)]
      ) +
      labs(title = "Trend + Seasonality (GAM)",
           x = "Release Time (Year-Quarter)",
           y = "Approval Index",
           color = "Legend") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # Helper for time series
  get_ts_data <- function(df) {
    agg_df <- aggregate(approval_index ~ release_year + release_quarter, data = df, FUN = mean)
    agg_df <- agg_df[order(agg_df$release_year, agg_df$release_quarter), ]
    ts(agg_df$approval_index, start = c(agg_df$release_year[1], agg_df$release_quarter[1]), frequency = 4)
  }
  
  # ARIMA Plot & Metrics
  output$arimaPlot <- renderPlot({
    ts_data <- get_ts_data(filtered_data_reactive())
    n <- length(ts_data)
    train_ts <- window(ts_data, end = time(ts_data)[n - 8])
    model <- auto.arima(train_ts)
    fc <- forecast(model, h = 8)
    test_time <- time(window(ts_data, start = time(ts_data)[n - 7]))
    forecast_df <- data.frame(
      time = c(time(train_ts), test_time),
      actual = c(train_ts, window(ts_data, start = time(ts_data)[n - 7])),
      forecast = c(rep(NA, length(train_ts)), fc$mean),
      lower = c(rep(NA, length(train_ts)), fc$lower[,2]),
      upper = c(rep(NA, length(train_ts)), fc$upper[,2])
    )
    ggplot(forecast_df, aes(x = time)) +
      geom_line(aes(y = actual, color = "Actual"), size = 1) +
      geom_line(aes(y = forecast, color = "Forecast"), size = 1) +
      geom_ribbon(aes(ymin = lower, ymax = upper, fill = "Prediction Interval"), alpha = 0.2) +
      labs(title = "ARIMA Forecast", y = "Approval Index", x = "Time") +
      scale_color_manual(values = c("Actual" = "black", "Forecast" = "red")) +
      scale_fill_manual(values = c("Prediction Interval" = "lightblue")) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.title = element_blank())
  })
  
  output$arimaMetrics <- renderTable({
    # Placeholder: you can add your ARIMA metrics calculation here
    data.frame(Metric = c("Example"), Value = c("Add ARIMA metrics"))
  })
  
  # SARIMA Plot & Metrics
  output$sarimaPlot <- renderPlot({
    ts_data <- get_ts_data(filtered_data_reactive())
    n <- length(ts_data)
    train_ts <- window(ts_data, end = time(ts_data)[n - 8])
    model <- auto.arima(train_ts, seasonal = TRUE)
    fc <- forecast(model, h = 8)
    test_time <- time(window(ts_data, start = time(ts_data)[n - 7]))
    forecast_df <- data.frame(
      time = c(time(train_ts), test_time),
      actual = c(train_ts, window(ts_data, start = time(ts_data)[n - 7])),
      forecast = c(rep(NA, length(train_ts)), fc$mean),
      lower = c(rep(NA, length(train_ts)), fc$lower[,2]),
      upper = c(rep(NA, length(train_ts)), fc$upper[,2])
    )
    ggplot(forecast_df, aes(x = time)) +
      geom_line(aes(y = actual, color = "Actual"), size = 1) +
      geom_line(aes(y = forecast, color = "Forecast"), size = 1) +
      geom_ribbon(aes(ymin = lower, ymax = upper, fill = "Prediction Interval"), alpha = 0.2) +
      labs(title = "SARIMA Forecast", y = "Approval Index", x = "Time") +
      scale_color_manual(values = c("Actual" = "black", "Forecast" = "blue")) +
      scale_fill_manual(values = c("Prediction Interval" = "lightblue")) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.title = element_blank())
  })
  
  output$sarimaMetrics <- renderTable({
    # Placeholder: you can add your SARIMA metrics calculation here
    data.frame(Metric = c("Example"), Value = c("Add SARIMA metrics"))
  })
  
  # Helper: format time to year-quarter
  format_quarter <- function(time_vec) {
    years <- floor(time_vec)
    quarters <- round(4 * (time_vec - years) + 1)
    paste0(years, "-Q", quarters)
  }
  
  # Exponential Smoothing Plot & Metrics
  output$expsmoothPlot <- renderPlot({
    ts_data <- get_ts_data(filtered_data_reactive())
    n <- length(ts_data)
    train_ts <- window(ts_data, end = time(ts_data)[n - 8])
    test_ts <- window(ts_data, start = time(ts_data)[n - 7])
    full_time <- c(time(train_ts), time(test_ts))
    ets_model <- ets(train_ts)
    ets_forecast <- forecast(ets_model, h = 8)
    forecast_df <- data.frame(
      time = full_time,
      date_label = format_quarter(full_time),
      actual = c(train_ts, test_ts),
      forecast = c(rep(NA, length(train_ts)), ets_forecast$mean),
      lower = c(rep(NA, length(train_ts)), ets_forecast$lower[, 2]),
      upper = c(rep(NA, length(train_ts)), ets_forecast$upper[, 2])
    )
    forecast_df$year <- substr(forecast_df$date_label, 1, 4)
    x_breaks <- forecast_df$date_label[grepl("Q1$", forecast_df$date_label)]
    x_labels <- forecast_df$year[grepl("Q1$", forecast_df$date_label)]
    forecast_long <- pivot_longer(forecast_df, cols = c("actual", "forecast"),
                                  names_to = "Series", values_to = "Value")
    ggplot(forecast_long, aes(x = date_label, y = Value, color = Series, group = Series)) +
      geom_line(size = 1) +
      geom_ribbon(data = forecast_df, aes(x = date_label, ymin = lower, ymax = upper),
                  fill = "lightblue", alpha = 0.2, inherit.aes = FALSE) +
      labs(title = "Exponential Smoothing Forecast", y = "Approval Index", x = "Year") +
      scale_color_manual(values = c("actual" = "black", "forecast" = "red")) +
      scale_x_discrete(breaks = x_breaks, labels = x_labels) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.title = element_blank())
  })
  
  output$expsmoothMetrics <- renderTable({
    # Placeholder: you can add your ETS metrics calculation here
    data.frame(Metric = c("Example"), Value = c("Add ETS metrics"))
  })
}

# --- Run the App ---
shinyApp(ui = ui, server = server)
