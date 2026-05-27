###########################################################################
################# Clean IMDb Data and Run Forecast Models #################
###########################################################################

####### Install and load the necessary packages and data ####### 
# install.packages("tseries")
# install.packages("vars")
# install.packages("mgcv")
# install.packages("lubridate")
# install.packages("imputeTS")
# install.packages("tidyverse")
# install.packages("forecast")

library(tseries)
library(vars)
library(mgcv)
library(lubridate)
library(imputeTS)
library(tidyverse)
library(forecast)

# Read in IMDb movie data
dataset <- read.csv('Imdb_Movie_Dataset.csv')

#####################################
####### Filter and clean data ####### 
#####################################

# Keep all rows where 'spoken_languages' contains the string "English"
filtered_data <- dataset[grepl("English", dataset$spoken_languages),]

# Keep only movies where 'adult' is FALSE 
filtered_data <- filtered_data[filtered_data$adult == FALSE,]

# Convert 'release_date' to date object 
filtered_data$release_date <- parse_date_time(filtered_data$release_date, orders = 
                                                c('mdy', 'ymd'))

# Add quarter and year columns
filtered_data$release_year <- year(filtered_data$release_date)
filtered_data$release_quarter <- quarter(filtered_data$release_date)

# Keep only movies with 'release_year' between 1950-2024, inclusive and with 
# 'status' equal to 'Released'
filtered_data <- filtered_data %>% filter(release_year >= 1950 &
                                            release_year <= 2024 &
                                            status == "Released")

# Finally, movies where budget equals 0 and vote_count is less than 10 are removed 
# because these movies were typically either informative documentaries (i.e. the
# making of X movie) or were recorded incorrectly. 
filtered_data <- filtered_data %>% filter(budget > 0 & vote_count >= 10) 

# Add in new metrics
# Cost-to-Revenue Ratio (where we assume that expenses equals budget)
filtered_data$CRR <- ifelse(
  filtered_data$revenue == 0,
  NA,
  round(filtered_data$budget / filtered_data$revenue, 3)
)

# Approval Index
filtered_data$approval_index <- ifelse(
  filtered_data$vote_count == 0,
  NA,
  round(log(filtered_data$vote_count) * filtered_data$vote_average, 2)
)

#########################################################################
####### This is where the code accommodates user inputs to obtain ####### 
####### the quarterly average dataframe                           #######
#########################################################################

# Example of some production companies: 
# "Warner Bros. Pictures", "Metro-Goldwyn-Mayer", "Columbia Pictures", "BBC",
# "Paramount", "Universal Pictures", "20th Century Fox", "Walt Disney Productions"
prod_company <- "20th Century Fox" 

col_of_interest <- "approval_index" # Alternative is "CRR" (cost-to-revenue ratio)

# Generate text for the y-axis labels in later plots
ylab_text <- switch(col_of_interest,
                    approval_index = "Avg. Approval Index",
                    CRR             = "Avg. Cost-to-Revenue Ratio",
                    col_of_interest  # fallback
)

# Filter to the get all movies where 'prod_company' is credited 
new_data <- filtered_data[grepl(prod_company, filtered_data$production_companies), ]

# Ensure no missing values in the specific measure column
new_data <- new_data[!is.na(new_data[[col_of_interest]]),] 

# Group by year then by quarter and average the col of interest
grouped_data <- new_data %>% group_by(release_year, release_quarter) %>%
  summarise(average = round(mean(.data[[col_of_interest]], na.rm = TRUE), 2))

###############################################################################
####### The grouped data must first be processed to a valid time series ####### 
###############################################################################

# Create a function to check for missing time periods and imputing new values if
# the percent missing is below a 15% threshold. If it exceeds the threshold, then 
# remove the oldest 5 years of observations and check again until it satisfies
# the condition or until there are not enough observations left to fit the
# following models on. 
clean_and_impute_quarters <- function(df, missing_threshold = 0.15, year_step = 5) {
  min_year <- 1950  # Initial lower bound given the filter on Line 18
  
  repeat {
    # Filter based on min_year
    df_filtered <- df %>%
      filter(release_year >= min_year) %>%
      arrange(release_year, release_quarter)
    
    # If not enough data, break early
    if (nrow(df_filtered) < 32) { 
      message("Too few data points. Exiting loop.")
      return(NULL)
    }
    
    # Store reference year for this slice
    ref_year <- min(df_filtered$release_year)
    
    # Add quarter_index
    df_filtered <- df_filtered %>%
      mutate(
        quarter_index = (release_year - ref_year) * 4 + release_quarter
      )
    
    # Create complete quarter_index range
    full_qi <- data.frame(
      quarter_index = seq(min(df_filtered$quarter_index), 
                          max(df_filtered$quarter_index))
    )
    
    # Merge and reconstruct release_year/quarter
    df_full <- full_qi %>%
      left_join(df_filtered, by = "quarter_index") %>%
      mutate(
        release_year = ref_year + (quarter_index - 1) %/% 4,
        release_quarter = ((quarter_index - 1) %% 4) + 1
      ) %>%
      arrange(quarter_index)
    
    # Calculate % missing
    percent_missing <- sum(is.na(df_full$average)) / nrow(df_full)
    
    # Check if good to stop
    if (percent_missing <= missing_threshold || min_year >= (max(df$release_year) - 10)) {
      break
    } else {
      min_year <- min_year + year_step
    }
  }
  
  # Impute missing values in average
  df_full$average <- na.interp(df_full$average)
  
  return(list(dataframe = df_full, missing = percent_missing))
}

# Use the above function to generate a chronologically complete dataframe  
imputed_data <- clean_and_impute_quarters(grouped_data)

# Extract the complete dataframe
imputed_df <- imputed_data$dataframe

# Extract the final % of missing data that was then interpolated
percent_missing <- round(imputed_data$missing * 100, 1)
# print(paste0(percent_missing,"% of Year-Quarter observations were missing"))

# Get the minimum date value (year-quarter) of the complete df
min_year_q <- imputed_df[1,c('release_year', 'release_quarter')]

# Create a function to split data into train/test data then convert to time series
split_and_convert_ts <- function(data){
  
  # Split data with last 8 observations making up the test data (2 years)
  train_df <- data[1:(nrow(data) - 8),]
  test_df <- data[(nrow(data) - 7):nrow(data),]
  
  # Convert to time series using the min_year_q value as the start date 
  train_ts <- ts(train_df$average, start = c(min_year_q[,1], min_year_q[,2]), 
                 frequency = 4)
  
  # Get minimum date of the test df 
  min_test_yr_q <- test_df[1, c('release_year', 'release_quarter')]
  test_ts <- ts(test_df$average, start = c(min_test_yr_q[,1], min_test_yr_q[,2]), 
                frequency = 4)
  
  return(list(train = train_ts, test = test_ts))
}

converted_data <- split_and_convert_ts(imputed_df)
train_ts <- converted_data$train
test_ts <- converted_data$test

#################################################################
####### The training series is evaluated for stationarity ####### 
#################################################################

# Create a function to evaluate stationarity via KPSS and ADF tests
is_stationary <- function(time_series){
  # ADF Test
  # NULL HYPOTHESIS: time series is non-stationary -
    # Want small p-value to claim stationarity
  adf <- adf.test(time_series)
  adf_pval <- adf$p.value
  
  # KPSS Test
  # Trend Stationary:
  # NULL HYPOTHESIS: TS ~stationary after removing deterministic (linear) trend - 
    # Want large p-value to confirm the null
  kpss_trend <- kpss.test(time_series, null = 'Trend')
  kpss_trend_pval <- kpss_trend$p.value
  
  # Level Stationary: 
  # NULL HYPOTHESIS: TS is ~stationary after removing constant mean trend -
    # Want large p-value to confirm stationarity
  kpss_level <- kpss.test(time_series, null = 'Level')
  kpss_level_pval <- kpss_level$p.value
  
  # define 'kpss' to first be 'NA'. If kpss_level is stationary, replace with 
  # that p-value. Otherwise, test if kpss_trend is > .05 and assign to 'kpss' if 
  # greater than 0.05. After the loop, kpss='NA' means that KPSS test does not 
  # conclude stationarity
  kpss = NA 
  
  if (kpss_level_pval > 0.05) {
    kpss <- kpss_level_pval
  } else if (kpss_trend_pval > 0.05) {
    kpss <- kpss_trend_pval
  }
  
  # If adf p-value indicates stationarity and kpss is not NA ()...
  if (adf_pval <= 0.05 & !is.na(kpss)){
    return(1) # Indicates TRUE - TS IS stationary
  } else {
    return(0) # Indicates FALSE - TS is NOT stationary
  # In future work, can elaborate and allow cases where ADF identifies stationarity
  # but KPSS does not, or vice versa
  }
}

# Test for stationarity using the new function
stat_test <- is_stationary(train_ts) 

# If TS is not stationary (stat_test = 0), use 1st order differencing or log 
# transformation to make stationary (if possible)

# Empty string to be replaced with stationary dataset, if transformations provide one
official_train_ts <- NA 

diff_flag = FALSE # indicates whether differencing was used or not
log_flag = FALSE # indicates whether log transforming was used or not

if (stat_test == 1) {
  official_train_ts <- train_ts
} else {
  if (is_stationary(diff(train_ts)) == 1) {
    # official_train_ts <- diff(train_ts) Difference is accounted for in ARIMA 
    diff_flag = TRUE
  } else if (is_stationary(log(train_ts)) == 1) {
    official_train_ts <- log(train_ts)
    log_flag = TRUE
  } else {
    print("Not stationary despite transformation attempts")
  } # Additional clauses can be included in future use - i.e. diff(log(TS))
}

########################################################################
####### TREND + SEASONALITY MODELING ON THE ORIGINAL TIME SERIES ####### 
####### Purpose: identify a trend and/or seasonality components  ####### 
########################################################################

# Trend:
# Create equally spaced time points for fitting trends
time.pts <- c(1:length(train_ts))
time.pts <- c(time.pts - min(time.pts)) / max(time.pts)

# Get the year and quarter of the first record that was found earlier
start_date <- c(min_year_q[,1], min_year_q[,2])

# Fit Non-Parametric Regression: Local Polynomial Trend Estimation - LOESS
loc.fit <- loess(train_ts ~ time.pts)
app.fit.loc <- ts(fitted(loc.fit), start = start_date, frequency = 4)

# Fit Semi-Parametric Regression: Generalized Additive Model - GAM
gam.fit <- gam(train_ts ~ s(time.pts))
app.fit.gam <- ts(fitted(gam.fit), start = start_date, frequency = 4)

# Plot the fitted trend lines
ts.plot(train_ts, ylab=ylab_text, 
        main='Fitted Trend Lines TS Plot - Avg. Approval Index')
lines(app.fit.loc, lwd=2, col='blue')
lines(app.fit.gam, lwd=2, col='orange') ## 
legend("topright", legend=c("LOESS", "GAM"), 
       col=c("blue", "orange"), lwd=2, bty="n")

# Trend + Seasonality
gam_trend_szn <- gam(train_ts ~ s(time.pts) + 
                       as.factor(imputed_df[1:(nrow(imputed_df) - 8),3]) - 1)
fit_gam_trend_szn <- ts(fitted(gam_trend_szn), start = start_date, frequency = 4)

# Plot the fitted trend+season lines
ts.plot(train_ts, ylab=ylab_text, main='Fitted Trend+Seasonality TS Plot')
lines(fit_gam_trend_szn,lwd=2,col="red") # 
lines(app.fit.gam, lwd=2, col='orange') #### 
legend("topleft", legend=c("GAM+Seasonality", "GAM"), 
       col=c("red", "orange"), lwd=2, bty="n")

# Get goodness-of-fit measures for LOESS, GAM, and GAM w/ seasonal factors
acc_loess <- accuracy(fitted(loc.fit), train_ts)
acc_gam   <- accuracy(fitted(gam.fit), train_ts)
acc_gam_szn <- accuracy(fitted(gam_trend_szn), train_ts)

# Store measures in a dataframe
gof_df <- purrr::imap_dfr(
  list(LOESS        = acc_loess,
       GAM          = acc_gam,
       `GAM + Season` = acc_gam_szn),
  ~ as.data.frame(.x) |>
    mutate(Model = .y)
) |> relocate(Model)

gof_df <- gof_df %>% select(-ACF1, -`Theil's U`) %>%
  mutate(across(where(is.numeric), ~ round(.x,3)))
gof_tbl <- as_tibble(gof_df)

###########################
####### FORECAST ########## 
###########################

# Univariate Models
# First Model: ARIMA 
# Second Model: SARIMA
# Third Model: Exponential Smoothing

# Multivariate Models
# Fourth Model: ARIMAX
# Fifth/Sixth Model: VAR AIC/BIC

########################
####### ARIMA ########## 
########################

# Create a function to fit an ARIMA(p,d,q) model with the optimal orders
n = length(train_ts)

fit_arima <- function(p,d,q) {
  # Generate a model based on the input orders p,d,q
  mod <- Arima(train_ts, order = c(p,d,q), method='ML')
  
  # Get the AIC of the model 
  current_aic <- AIC(mod) 
  
  # Calculate AICc to account for additional variables in the model
  current_aic <- current_aic-2*(p+q+1)+2*(p+q+1)*n/(n-p-q-2)
  
  # Create a df with the orders and associated AIC 
  df <- data.frame(p,d,q,current_aic)
  names(df) <- c("p", "d", "q", "AIC")
  
  return(df)
}

# Create empty df to store results 
all_orders <- data.frame(Inf, Inf, Inf, Inf)
names(all_orders) <- c("p", "d", "q", "AIC")

# Select the best model by iteratively searching over all order combos
for (p in 0:6){
  for(d in 0:1) {
    for (q in 0:6) {
      possibleError <- tryCatch(
        all_orders<-rbind(all_orders,fit_arima(p,d,q)),
        error=function(e) e
      )
      if(inherits(possibleError, "error")) next
    }
  }
}

# Sort 'orders' to obtain the smallest AICc
all_orders <- all_orders[order(-all_orders$AIC),]

# Extract the orders of the smallest AICc
optim_orders <- as.list(all_orders[nrow(all_orders), 1:3])


## Fit ARIMA model based on the optimal orders found above
select.arima <- Arima(train_ts, order=c(optim_orders$p,
                                        optim_orders$d,
                                        optim_orders$q), method = 'ML')

# Forecast with ARIMA and get the prediction accuracy

nfit <- n - 8 # Predict last 8 observations/quarters

# Get predictions
predictions <- predict(select.arima, n.ahead = 8)

# Calculate upper and lower bounds 
ubound <- predictions$pred+1.96*predictions$se
lbound <- predictions$pred-1.96*predictions$se

# Obtain dates from 'imputed_df' for the plot
train_dates <- imputed_df[1:(nrow(imputed_df)-8),2]

# Generate a subset of the TS to easier view the forecast vs. observed values 
new_start_date = imputed_df[(nrow(imputed_df) - 16),2:3]
partial_ts <- ts(imputed_df$average[(nrow(imputed_df) - 16):nrow(imputed_df)], 
                 start = c(new_start_date[1], new_start_date[2]), frequency = 4)
# Plot 
ymin = min(lbound, partial_ts)
ymax = max(ubound, partial_ts)

ts.plot(partial_ts, ylim = c(ymin, ymax), ylab=ylab_text,
        main='Forecasted vs. Observed TS Plot - ARIMA')
lines(predictions$pred, col = 'red', lty=3, lwd=2)
lines(ubound, col = 'blue')
lines(lbound, col = 'blue')
legend("topleft", legend=c("Confidence Interval", "Predictions", "Observations"), 
       col=c("blue", "red", "black"), 
       lwd=2, 
       lty=c(1, 3, 1),
       bty="n")

# Create a function to return model performance metrics
mod_measures <- function(preds, obs) {
  # Mean Squared Prediction Error
  mspe <- mean((preds - obs)^2)
  # Mean Absolute Prediction Error (MAE)
  mae <- mean(abs(preds - obs))
  # Mean Absolute Percentage Error (MAPE)
  mape <- mean(abs(preds - obs) / obs)
  # Precision Measure - measures the proportion between the variability in the 
    # prediction and the variability in the test data
  pm <- sum((preds - obs) ^ 2) / sum((obs - mean(obs)) ^ 2)
  # Number of observations outside of the upper and lower prediction intervals 
  # outside_of_interval <- sum(obs<lbound)+sum(obs>ubound)
  
  return(data.frame(mspe = mspe, mae = mae, mape = mape, pm = pm)) 
}
arima_metrics <- mod_measures(predictions$pred, test_ts)

##############################
####### Seasonal ARIMA ####### 
##############################

# Create a function to find the optimal SARIMA orders 
fit_sarima <- function(p, d, q, P, D, Q) {
  mod <- tryCatch(
    Arima(train_ts, order = c(p, d, q),
          seasonal = list(order = c(P, D, Q), period = 4),
          method = 'ML'),
    error = function(e) return(NULL)
  )
  
  if (is.null(mod)) return(NULL)
  
  current_aic <- AIC(mod)
  
  # total parameters 
  k <- p + q + P + Q + 1
  current_aicc <- current_aic + (2 * k^2 + 2 * k) / (n - k - 1)
  
  return(data.frame(p, d, q, P, D, Q, AICc = current_aicc))
}

# Empty df to store all SARIMA orders + AICc
all_s_orders <- data.frame()

# Iterate over all combinations - Note the compute time associated with this
for (p in 0:6) {
  for (d in 0:1) {
    for (q in 0:6) {
      for (P in 0:1) {
        for (D in 0:1) {
          for (Q in 0:1) {
            result <- fit_sarima(p, d, q, P, D, Q)  
            if (!is.null(result)) {
              all_s_orders <- rbind(all_s_orders, result)
            }
          }
        }
      }
    }
  }
}

# Extract the best order by lowest AICc
best_order <- all_s_orders[which.min(all_s_orders$AICc), ]

# Optimal Seasonal ARIMA model
select.sarima <- Arima(train_ts,
                       order = c(best_order$p, best_order$d, best_order$q),
                       seasonal = list(
                         order = c(best_order$P, best_order$D, best_order$Q), 
                            period = 4),
                       method = "ML")

### Predict with the seasonal ARIMA model
sarima_pred <- predict(select.sarima, n.ahead = 8)

# Get upper and lower bounds of confidence
ubound <- sarima_pred$pred+1.96*sarima_pred$se
lbound <- sarima_pred$pred-1.96*sarima_pred$se

# Plot 
ymin = min(lbound, partial_ts)
ymax = max(ubound, partial_ts)

ts.plot(partial_ts, ylim = c(ymin, ymax), ylab=ylab_text, 
        main='Forecasted vs. Observed TS Plot - Seasonal ARIMA')
lines(sarima_pred$pred, col = 'red', lty=3, lwd=2)
lines(ubound, col = 'blue')
lines(lbound, col = 'blue')
legend("topleft", legend=c("Confidence Interval", "Predictions", "Observations"), 
       col=c("blue", "red", "black"), lwd=2, lty=c(1,3,1), bty="n")

# Get SARIMA measurements 
sarima_metrics <- mod_measures(sarima_pred$pred, test_ts)

#####################################
####### Exponential Smoothing ####### 
#####################################

# Fit ETS model on the train_ts
ets_model <- ets(train_ts)
ets_model$method

# Generate forecasts for next 8 periods
ets_forecast <- forecast(ets_model, h = 8)

# Extract the forecast values
ets_forecast_vals <- ets_forecast$mean

# Get the 95% upper and lower limits
ets_ulim <- ets_forecast$upper[,2]
ets_llim <- ets_forecast$lower[,2]

# Plot
ymin <- min(ets_llim, partial_ts)
ymax <- max(ets_ulim, partial_ts) 

ts.plot(partial_ts, ylim = c(ymin, ymax), ylab=ylab_text, 
        main='Forecasted vs. Observed TS Plot - Exponential Smoothing')
lines(ets_forecast_vals, col = 'red', lty=3, lwd=2)
lines(ets_llim, col = 'blue')
lines(ets_ulim, col = 'blue')
legend("topleft", legend=c("Confidence Interval", "Predictions", "Observations"), 
       col=c("blue", "red", "black"), lwd=2, lty=c(1,3,1),bty="n")

ets_metrics <- mod_measures(ets_forecast_vals, test_ts)

######################################
####### Multivariate Models ########## 
######################################

# NOTE: Only continue if col_of_interest == approval_index

# Get correlation between all numeric columns in new_data
# Note: time series of 'CRR' will not be included in MVTS
# correl_table <- cor(new_data[sapply(new_data, is.numeric)],
#                     use = "complete.obs", method = "pearson")

# Convert budget column to a time series using the functions built previously
budget_data <- new_data %>% group_by(release_year, release_quarter) %>%
  summarise(average = round(mean(budget, na.rm = TRUE), 2))

imputed_budget_data <- clean_and_impute_quarters(budget_data)
imputed_budget_df <- imputed_budget_data$dataframe
percent_missing_var <- round(imputed_budget_data$missing * 100, 1)
# print(paste0(percent_missing,"% of Year-Quarter observations were missing"))

# Split budget into train and test time series
split_data <- split_and_convert_ts(imputed_budget_df)
budget_train_ts <- split_data$train
budget_test_ts <- split_data$test

# Ensure that both budget TS and train_ts have the same number of observations
length(budget_train_ts) == length(train_ts) # MUST BE TRUE

#########################
####### ARIMAX ########## 
######################### 

# Proceed similarly to previous ARIMA models but include 'xreg' parameter
fit_arimax <- function(p,d,q) {
  mod <- Arima(train_ts, order = c(p,d,q), xreg = budget_train_ts , method='ML')
  
  # Get the AIC of the model
  current_aic <- AIC(mod) 
  # Calculate AICc to account for additional variables in the model
  current_aic <- current_aic-2*(p+q+1)+2*(p+q+1)*n/(n-p-q-2)
  
  df <- data.frame(p,d,q,current_aic)
  names(df) <- c("p", "d", "q", "AIC")
  # print(paste(p, d, q, current_aic, sep = " "))
  return(df)
}

# Empty df to store results
all_x_orders <- data.frame(Inf, Inf, Inf, Inf)
names(all_x_orders) <- c("p", "d", "q", "AIC")

for (p in 0:6){
  for(d in 0:2) {
    for (q in 0:6) {
      possibleError <- tryCatch(
        all_x_orders<-rbind(all_x_orders,fit_arimax(p,d,q)),
        error=function(e) e
      )
      if(inherits(possibleError, "error")) next
    }
  }
}

# Sort 'orders' to obtain the smallest AICc
all_x_orders <- all_x_orders[order(-all_x_orders$AIC),]

# Extract the orders of the smallest AICc
optim_x_orders <- as.list(all_x_orders[nrow(all_x_orders), 1:3])

# Fit ARIMAX with the optimal orders found above
select.arimax <- Arima(train_ts, order=c(optim_x_orders$p,
                                         optim_x_orders$d,
                                         optim_x_orders$q), 
                       xreg = budget_train_ts , method = 'ML')

# Forecast with ARIMAX
predictions_x <- predict(select.arimax, newxreg = budget_test_ts, n.ahead = 8)
ubound <- predictions_x$pred+1.96*predictions_x$se
lbound <- predictions_x$pred-1.96*predictions_x$se

# Plot 
ymin = min(lbound, partial_ts)
ymax = max(ubound, partial_ts)

ts.plot(partial_ts, ylim = c(ymin, ymax), ylab=ylab_text, 
        main='Forecasted vs. Observed TS Plot - ARIMAX')
lines(predictions_x$pred, col = 'red', lty=3, lwd=2)
lines(ubound, col = 'blue')
lines(lbound, col = 'blue')
legend("topleft", legend=c("Confidence Interval", "Predictions", "Observations"), 
       col=c("blue", "red", "black"), lwd=2, lty=c(1,3,1),bty="n")

arimax_metrics <- mod_measures(predictions_x$pred, test_ts)

######################
####### VAR ########## 
###################### 

# Generate MVTS with the train and budget_train TS
var_train_df <- cbind(approval_index = train_ts, budget = budget_train_ts)
var_test_df <- cbind(approval_index = test_ts, budget = budget_test_ts)

# Use VARselect() to find the best order according to different measures
var_mod_selection <- VARselect(var_train_df, lag.max = 20, type = "both")

# Extract the orders according to AIC and BIC
var_aic <- var_mod_selection$selection["AIC(n)"] # allows for more complexity
var_bic <- var_mod_selection$selection["SC(n)"] # stricter - parsimonious

# Generate VAR models based on the extracted orders
aic_mod <- VAR(var_train_df, p = var_aic, type = "both")
bic_mod <- VAR(var_train_df, p = var_bic, type = "both")

# Forecast the AIC model
aic_pred <- predict(aic_mod, n.ahead = 8)

# Extract predictions for approval index
aic_pred_vals <- aic_pred$fcst$approval_index[,"fcst"]

# Convert to a time series 
aic_pred_ts <- ts(aic_pred_vals, start = start(test_ts), frequency=4)

# Get confidence intervals
lower_ci <- aic_pred$fcst$approval_index[,"lower"]
upper_ci <- aic_pred$fcst$approval_index[,"upper"]

# Convert CIs to time series for plotting 
lower_ci_ts <- ts(lower_ci, start = start(test_ts), frequency=4)
upper_ci_ts <- ts(upper_ci, start = start(test_ts), frequency = 4)

# Plot
ymin = min(lower_ci, partial_ts)
ymax = max(upper_ci, partial_ts)

ts.plot(partial_ts, ylim = c(ymin, ymax), ylab=ylab_text, 
        main='Forecasted vs. Observed TS Plot - VAR (via AIC)')
lines(aic_pred_ts, col = 'red', lty=3, lwd=2)
lines(lower_ci_ts, col = 'blue')
lines(upper_ci_ts, col = 'blue')
legend("topleft", legend=c("Confidence Interval", "Predictions", "Observations"), 
       col=c("blue", "red", "black"), lwd=2, lty=c(1,3,1),bty="n")

aic_var <- mod_measures(aic_pred_vals, test_ts)

# Forecast the BIC model
bic_pred <- predict(bic_mod, n.ahead = 8)

# Extract predictions for approval index
bic_pred_vals <- bic_pred$fcst$approval_index[,"fcst"]

# Convert to time series
bic_pred_ts <- ts(bic_pred_vals, start = start(test_ts), frequency = 4)

# Get confidence intervals
lower_ci <- bic_pred$fcst$approval_index[,"lower"]
upper_ci <- bic_pred$fcst$approval_index[,"upper"]

# Convert CIs to time series for plotting 
lower_ci_ts <- ts(lower_ci, start = start(test_ts), frequency=4)
upper_ci_ts <- ts(upper_ci, start = start(test_ts), frequency = 4)
ymin = min(lower_ci_ts, partial_ts)
ymax = max(upper_ci_ts, partial_ts)

ts.plot(partial_ts, ylim = c(ymin, ymax), ylab=ylab_text, 
        main='Forecasted vs. Observed TS Plot - VAR (via BIC)')
lines(bic_pred_ts, col = 'red', lty=3, lwd=2)
lines(lower_ci_ts, col = 'blue')
lines(upper_ci_ts, col = 'blue')
legend("topleft", legend=c("Confidence Interval", "Predictions", "Observations"), 
       col=c("blue", "red", "black"), lwd=2, lty=c(1,3,1),bty="n")

bic_var <- mod_measures(bic_pred_vals, test_ts)

##########################
####### Results ########## 
########################## 

## Build DF of model metrics
model_performance_df <- bind_rows(
  "ARIMA" = arima_metrics,
  "SARIMA" = sarima_metrics,
  "ARIMAX" = arimax_metrics,
  "VAR-AIC" = aic_var,
  "VAR-BIC" = bic_var,
  "Exp. Smooth" = ets_metrics,
  .id = "Model"
)

################################ END ########################################