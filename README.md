# IMDb Time Series Forecasting and Interactive Dashboard

This project analyzes IMDb movie data as a quarterly time series to evaluate historical patterns in U.S. film performance and compare forecasting approaches for industry-level and production-company-level movie approval trends. The analysis builds an **approval index** from IMDb user ratings and vote counts, aggregates movie records by release year and quarter, models trend and seasonality, and benchmarks multiple forecasting methods on a two-year holdout period.

The project also includes a Shiny dashboard that lets users interactively filter the movie data by quarter, decade, genre, and production company, then view exploratory plots, trend/seasonality fits, and forecast outputs.

## Project Files

```text
.
├── Project_Code_Clean_and_Model.R      # Main analysis script: cleaning, time series creation, modeling, evaluation
├── shiny_app.R.                        # Shiny dashboard script
├── Time Series with IMDb Data.pdf      # Final project write-up
└── README.md                           # Project overview and usage guide
```

> **Data note:** The raw IMDb dataset is not included in this repository due to file size and/or data sharing constraints. To reproduce the analysis, download the dataset from Kaggle: [IMDb Data](https://www.kaggle.com/datasets/anandshaw2001/imdb-data?resource=download). Save the file in the project root as `Imdb_Movie_Dataset.csv`.

## Research Objective

The goal is to understand and forecast movie performance over time using IMDb data. Specifically, this project asks:

1. How has movie approval changed across quarters and over long-run historical periods?
2. Is there evidence of seasonal variation in movie approval?
3. Which forecasting methods best predict the approval index over a two-year test period?
4. Can an interactive dashboard help users explore these patterns by quarter, decade, genre, and production company?

## Methods

### 1. Data Cleaning and Filtering

The raw IMDb dataset is filtered to focus on released, English-language, non-adult films from 1950 through 2024. Additional filtering removes records with invalid or analytically unhelpful values, including movies with non-positive budgets and very low vote counts.

Key preparation steps include:

- Parsing release dates into year and quarter fields.
- Filtering to released films between 1950 and 2024.
- Removing adult films and non-English-language records.
- Removing records with zero budget or insufficient vote activity.
- Creating derived performance metrics for time series modeling.

### 2. Approval Index Construction

The primary modeling target is an **approval index**, designed to combine movie rating quality with audience engagement.

```text
approval_index = log(vote_count) × vote_average
```

This index increases with both higher average ratings and larger vote counts. The logarithmic vote-count term reduces the dominance of extremely popular films while still giving more weight to movies with broader audience feedback.

The project also defines a cost-to-revenue ratio:

```text
CRR = budget / revenue
```

For this analysis, budget is treated as a proxy for production expenses.

### 3. Quarterly Aggregation

After cleaning, films are grouped by release year and release quarter. The selected metric, usually `approval_index`, is averaged within each year-quarter period to create a quarterly time series.

Because time series models require chronologically ordered observations with consistent spacing, the script checks for missing year-quarter combinations. Missing quarterly values are linearly interpolated when the missing rate is below a specified threshold. If too many quarters are missing, the script iteratively removes older observations in five-year increments until a valid time series can be constructed or too little data remains.

The final eight quarters are held out as the test set, creating a two-year out-of-sample evaluation window.

### 4. Stationarity Assessment

Before ARIMA-family modeling, the training series is evaluated for stationarity using:

- Augmented Dickey-Fuller test
- KPSS test with level and trend-stationarity checks

If the original training series is not stationary, the script attempts first-order differencing and log transformation. The resulting stationary version informs the forecasting workflow.

### 5. GAM Trend and Seasonality Modeling

The project uses non-linear smoothing models to examine historical structure before forecasting.

Models include:

- **LOESS:** local polynomial smoothing used as a non-parametric trend baseline.
- **GAM:** generalized additive model with spline-based smoothing for flexible long-run trend estimation.
- **GAM + seasonality:** GAM extended with quarterly seasonal factors to capture systematic quarter-level variation.

The GAM + seasonality model is used to visualize how long-run trend and quarterly seasonal patterns jointly explain the approval index over time.

### 6. Forecasting Models

The main script compares several forecasting approaches using the final eight quarters as a test set.

#### ARIMA

ARIMA models are used as the primary univariate forecasting baseline. The script searches combinations of autoregressive, differencing, and moving-average orders and selects the specification with the lowest corrected information criterion.

#### SARIMA

SARIMA extends ARIMA by adding seasonal autoregressive, differencing, and moving-average terms with quarterly seasonality. This allows the model to capture recurring annual patterns across four-quarter cycles.

#### ETS

Exponential smoothing is included as a complementary benchmark. Unlike ARIMA, ETS does not require stationarity and can directly model level, trend, and seasonal components depending on the selected specification.

#### ARIMAX

ARIMAX augments ARIMA with an external regressor. In this project, quarterly average budget is used as an exogenous predictor when forecasting the approval index.

#### VAR

Vector autoregression is used to model joint dynamics between approval index and budget. Two VAR specifications are compared: one selected by AIC and one selected by BIC.

## Evaluation

Forecast accuracy is evaluated on the final eight quarters using:

- **MSPE:** mean squared prediction error
- **MAE:** mean absolute error
- **MAPE:** mean absolute percentage error
- **PM:** precision measure comparing forecast error variance to test-set variance

In the final write-up, ARIMA provides the strongest overall performance by MSPE and PM, while ARIMAX achieves the lowest MAE and MAPE. SARIMA and ETS better represent quarterly seasonality but do not outperform the best ARIMA-family specifications on all error metrics. VAR models are more complex and show weaker short-term forecasting performance in this application.

## Interactive Dashboard

The Shiny dashboard allows users to explore the dataset interactively through filters for:

- Release quarter
- Release decade
- Genre
- Production company

Dashboard tabs include:

1. **Scatter Plot:** approval index over time by release quarter.
2. **Trend & Seasonality:** GAM trend and quarterly seasonality visualization.
3. **Forecasting:** ARIMA, SARIMA, and ETS forecast plots.

To run the dashboard, ensure 'shiny_app.R' is in the project directory with the dataset, and run:

```r
shiny::runApp()
```

## Setup

### Requirements

This project was developed in R and uses the following packages:

```r
install.packages(c(
  "tseries",
  "vars",
  "mgcv",
  "lubridate",
  "imputeTS",
  "tidyverse",
  "forecast",
  "shiny",
  "shinydashboard",
  "ggplot2",
  "zoo",
  "tsibble",
  "car",
  "multcomp"
))
```

### Running the Main Analysis

1. Clone the repository.
2. Download the raw IMDb dataset from Kaggle: [IMDb Data](https://www.kaggle.com/datasets/anandshaw2001/imdb-data?resource=download).
3. Save the downloaded CSV in the project root and rename it to `Imdb_Movie_Dataset.csv` if needed.
4. Open `Project_Code_Clean_and_Model.R` in RStudio or another R environment.
5. Run the script from top to bottom.
6. Adjust the following variables to analyze a different production company or metric:

```r
prod_company <- "20th Century Fox"
col_of_interest <- "approval_index"  # Alternative: "CRR"
```

### Running the Dashboard

1. Confirm `shiny_app.R` is in the project root.
2. Confirm `Imdb_Movie_Dataset.csv` is in the same working directory.
3. Run:

```r
shiny::runApp()
```

## Key Results

- The approval index provides a combined measure of movie rating quality and audience engagement.
- GAM with quarterly seasonality improves historical fit compared with trend-only smoothing.
- Quarterly seasonality is visible in the approval index, with recurring quarter-level variation.
- ARIMA performs best overall on squared-error-based evaluation.
- ARIMAX performs best on absolute and percentage error metrics, suggesting budget contains useful signal for approval-index forecasting.
- More complex multivariate VAR models do not necessarily improve short-term forecast accuracy for this dataset.

## Limitations

- The approval index is an engineered proxy and does not directly measure profitability, audience sentiment, or critical reception.
- IMDb vote counts may be biased toward films with larger or more online-active audiences.
- Budget is used as a proxy for total production cost, but true cost-to-revenue analysis would require fuller expense data, including marketing, distribution, and post-release costs.
- Filtering to English-language films and production-company matches is an approximation of the U.S. film market rather than a complete industry definition.
- Some year-quarter observations require interpolation, which introduces modeled values into the training data.
- The final test set contains only eight quarters, so model rankings may be sensitive to the specific holdout window.
- ARIMAX and VAR models rely on budget as a related series, but budget may be noisy, inconsistently recorded, or affected by reporting conventions.
- The dashboard emphasizes interactivity and visualization; the uploaded dashboard script includes placeholder forecast-metric tables, while full model evaluation is implemented in the main analysis script.

## Future Improvements

- Add forecast accuracy tables directly to the dashboard.
- Modularize the R code into separate scripts for cleaning, modeling, evaluation, and dashboard utilities.
- Add a reproducible package-management workflow using `renv`.
- Include additional exogenous predictors such as genre mix, runtime, studio type, release platform, or macro-level box office indicators.
- Evaluate models with rolling-origin cross-validation instead of a single eight-quarter holdout.
- Add residual diagnostics and model assumption checks to the final reporting workflow.

## Project Context

This project was completed as a time series analysis of IMDb movie data, combining statistical modeling, forecasting, and dashboard development. The final deliverables include the main R modeling workflow, an interactive Shiny dashboard prototype, and a written analytical report.
