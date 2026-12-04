
# =========================================
# PART 5 - STEP 7.1
# SARIMA MODEL PREPARATION
# =========================================

# Install only once

# Load package
library(forecast)

# 1. Load original cleaned dataset
crime_data <- read.csv(
  "crime_data_cleaned.csv"
)

# 2. Convert date column
crime_data$date <- as.Date(crime_data$date)

# 3. Sort data
crime_data <- crime_data[
  order(crime_data$unit, crime_data$date),
]

# 4. Check dataset size
dim(crime_data)

# 5. Check number of police units
length(unique(crime_data$unit))

# 6. Check complete date range
range(crime_data$date)

# 7. Check records per police unit
table(crime_data$unit)


# =========================================
# PART 5 - STEP 7.2
# FIRST SARIMA MODEL - BARISHAL RANGE
# =========================================

library(forecast)

# 1. Select Barishal Range data
barishal_data <- subset(
  crime_data,
  unit == "Barishal Range"
)

# 2. Select training period only
barishal_train <- subset(
  barishal_data,
  date >= as.Date("2019-01-01") &
    date <= as.Date("2023-12-01")
)

# 3. Convert into monthly time series
barishal_ts <- ts(
  barishal_train$total_cases,
  start = c(2019, 1),
  frequency = 12
)

# 4. Check time-series length
length(barishal_ts)

# 5. Check time-series range
start(barishal_ts)
end(barishal_ts)

# 6. View first 12 observations
head(barishal_ts, 12)




# =========================================
# PART 5 - STEP 7.2.2
# TRAIN FIRST SARIMA MODEL
# =========================================

# 1. Fit seasonal ARIMA model
barishal_model <- auto.arima(
  barishal_ts,
  seasonal = TRUE,
  stepwise = FALSE,
  approximation = FALSE
)

# 2. Display selected model
summary(barishal_model)

# 3. Display ARIMA order
arimaorder(barishal_model)


# =========================================
# PART 5 - STEP 7.3
# ROLLING ONE-STEP-AHEAD SARIMA
# BARISHAL RANGE
# =========================================

library(forecast)

# 1. Select validation period
barishal_validation <- subset(
  barishal_data,
  date >= as.Date("2024-01-01") &
    date <= as.Date("2024-12-01")
)

# 2. Store historical values
history_values <- as.numeric(barishal_ts)

# 3. Prepare prediction storage
sarima_predictions <- numeric(
  nrow(barishal_validation)
)

# 4. Rolling one-step forecasts
for (i in 1:nrow(barishal_validation)) {
  
  # Convert available history to time series
  current_ts <- ts(
    history_values,
    start = c(2019, 1),
    frequency = 12
  )
  
  # Update the previously selected SARIMA model
  current_model <- Arima(
    current_ts,
    model = barishal_model
  )
  
  # Forecast next month
  sarima_predictions[i] <- as.numeric(
    forecast(current_model, h = 1)$mean[1]
  )
  
  # Reveal actual value after forecasting
  history_values <- c(
    history_values,
    barishal_validation$total_cases[i]
  )
}

# 5. Create validation results
barishal_results <- data.frame(
  date = barishal_validation$date,
  actual = barishal_validation$total_cases,
  predicted = round(sarima_predictions, 2)
)

# 6. Display predictions
print(barishal_results)



# =========================================
# PART 5 - STEP 7.3.2
# SARIMA VALIDATION METRICS
# =========================================

# Calculate prediction errors
sarima_errors <- (
  barishal_results$actual -
    barishal_results$predicted
)

# Mean Absolute Error
barishal_mae <- mean(
  abs(sarima_errors)
)

# Root Mean Squared Error
barishal_rmse <- sqrt(
  mean(sarima_errors^2)
)

# Print evaluation results
cat(
  "Barishal SARIMA Validation MAE:",
  round(barishal_mae, 2), "\n"
)

cat(
  "Barishal SARIMA Validation RMSE:",
  round(barishal_rmse, 2), "\n"
)



# =========================================
# PART 5 - STEP 7.4
# SARIMA FORECASTING FOR ALL 17 UNITS
# =========================================

library(forecast)

# 1. Get police unit names
police_units <- sort(unique(crime_data$unit))

# 2. Prepare empty result table
all_sarima_results <- data.frame()
# Store residual diagnostic results
sarima_diagnostics <- data.frame()

# 3. Loop through police units
for (current_unit in police_units) {
  
  cat("Processing:", current_unit, "\n")
  
  # Select one police unit
  unit_data <- subset(
    crime_data,
    unit == current_unit
  )
  
  unit_data <- unit_data[
    order(unit_data$date),
  ]
  
  # Training data: 2019-2023
  unit_train <- subset(
    unit_data,
    date <= as.Date("2023-12-01")
  )
  
  # Validation data: 2024
  unit_validation <- subset(
    unit_data,
    date >= as.Date("2024-01-01") &
      date <= as.Date("2024-12-01")
  )
  
  # Monthly training time series
  unit_ts <- ts(
    unit_train$total_cases,
    start = c(2019, 1),
    frequency = 12
  )
  
  # Fit SARIMA model on training data only
  unit_model <- auto.arima(
    unit_ts,
    seasonal = TRUE,
    stepwise = FALSE,
    approximation = FALSE
  )
  
  # =========================================
  # RESIDUAL DIAGNOSTICS - LJUNG BOX TEST
  # =========================================
  
  # 1. Extract training residuals
  residual_values <- as.numeric(
    residuals(unit_model)
  )
  
  # Remove non-finite residual values
  residual_values <- residual_values[
    is.finite(residual_values)
  ]
  
  # 2. Calculate model degrees of freedom
  model_df <- forecast::modeldf(unit_model)
  
  # 3. Select diagnostic lag
  diagnostic_lag <- max(
    min(
      2 * frequency(unit_ts),
      floor(length(residual_values) / 5)
    ),
    model_df + 3
  )
  
  # 4. Verify diagnostic settings
  stopifnot(
    length(residual_values) > diagnostic_lag,
    diagnostic_lag > model_df
  )
  
  # 5. Perform Ljung-Box test
  ljung_box <- Box.test(
    residual_values,
    lag = diagnostic_lag,
    type = "Ljung-Box",
    fitdf = model_df
  )
  
  # 6. Store diagnostic results
  sarima_diagnostics <- rbind(
    sarima_diagnostics,
    data.frame(
      unit = current_unit,
      residual_count = length(residual_values),
      model_df = model_df,
      lag = diagnostic_lag,
      statistic = as.numeric(ljung_box$statistic),
      p_value = ljung_box$p.value
    )
  )
  
  
  # Available history
  history_values <- as.numeric(unit_ts)
  
  # Prediction storage
  unit_predictions <- numeric(
    nrow(unit_validation)
  )
  
  # Rolling one-step-ahead forecasting
  for (i in 1:nrow(unit_validation)) {
    
    current_ts <- ts(
      history_values,
      start = c(2019, 1),
      frequency = 12
    )
    
    # Update fitted model with available history
    updated_model <- Arima(
      current_ts,
      model = unit_model
    )
    
    # Forecast next month
    unit_predictions[i] <- as.numeric(
      forecast(
        updated_model,
        h = 1
      )$mean[1]
    )
    
    # Add the actual observation AFTER forecasting
    history_values <- c(
      history_values,
      unit_validation$total_cases[i]
    )
  }
  
  # Store predictions for this unit
  unit_results <- data.frame(
    unit = current_unit,
    date = unit_validation$date,
    actual = unit_validation$total_cases,
    predicted = unit_predictions
  )
  
  all_sarima_results <- rbind(
    all_sarima_results,
    unit_results
  )
}

# 4. Check result size
dim(all_sarima_results)

# 5. Check missing predictions
sum(is.na(all_sarima_results$predicted))


# =========================================
# SARIMA VALIDATION VERIFICATION
# =========================================

expected_validation_dates <- seq(
  as.Date("2024-01-01"),
  as.Date("2024-12-01"),
  by = "month"
)

stopifnot(
  nrow(all_sarima_results) == 204,
  
  length(unique(all_sarima_results$unit)) == 17,
  
  all(table(all_sarima_results$unit) == 12),
  
  all(table(all_sarima_results$date) == 17),
  
  identical(
    sort(unique(all_sarima_results$date)),
    expected_validation_dates
  ),
  
  !anyDuplicated(
    all_sarima_results[, c("unit", "date")]
  ),
  
  sum(is.na(all_sarima_results$actual)) == 0,
  
  sum(is.na(all_sarima_results$predicted)) == 0,
  
  all(is.finite(all_sarima_results$predicted)),
  
  all(is.finite(all_sarima_results$actual))
)

cat("\nSARIMA VALIDATION VERIFICATION: PASSED\n")

cat("Total Predictions:",
    nrow(all_sarima_results), "\n")

cat("Police Units:",
    length(unique(all_sarima_results$unit)), "\n")

cat("Predictions per Unit:",
    12, "\n")


# =========================================
# PART 5 - STEP 7.5
# OVERALL SARIMA VALIDATION
# =========================================

# 1. Calculate prediction errors
all_sarima_results$error <- (
  all_sarima_results$actual -
    all_sarima_results$predicted
)

# 2. Calculate overall MAE
sarima_mae <- mean(
  abs(all_sarima_results$error)
)

# 3. Calculate overall RMSE
sarima_rmse <- sqrt(
  mean(all_sarima_results$error^2)
)

# 4. Print results
cat(
  "Overall SARIMA Validation MAE:",
  round(sarima_mae, 2), "\n"
)

cat(
  "Overall SARIMA Validation RMSE:",
  round(sarima_rmse, 2), "\n"
)

# 5. Verify number of predictions
nrow(all_sarima_results)



# =========================================
# PART 5 - STEP 7.5.2
# DYNAMIC FOUR-MODEL COMPARISON
# =========================================

# 1. Load verified Random Forest results
stopifnot(
  file.exists("results/rf_best_params.rds"),
  file.exists("results/xgb_best_params.rds")
)

rf_best_params <- readRDS(
  "results/rf_best_params.rds"
)

xgb_best_params <- readRDS(
  "results/xgb_best_params.rds"
)

# 2. Prepare 2024 validation and 2023 history
validation_2024 <- subset(
  crime_data,
  year == 2024
)

history_2023 <- subset(
  crime_data,
  year == 2023
)

# 3. Match validation observations with SARIMA results
sarima_keys <- paste(
  all_sarima_results$unit,
  as.integer(format(all_sarima_results$date, "%m")),
  sep = "|"
)

validation_keys <- paste(
  validation_2024$unit,
  validation_2024$month_number,
  sep = "|"
)

validation_match <- match(
  sarima_keys,
  validation_keys
)

# 4. Match previous year's observations
history_keys <- paste(
  history_2023$unit,
  history_2023$month_number,
  sep = "|"
)

history_match <- match(
  sarima_keys,
  history_keys
)

# 5. Verify matching
stopifnot(
  length(sarima_keys) == 204,
  !anyNA(validation_match),
  !anyNA(history_match),
  
  all(
    validation_2024$total_cases[validation_match] ==
      all_sarima_results$actual
  )
)

# 6. Calculate Seasonal Naive baseline
baseline_predictions <- history_2023$total_cases[
  history_match
]

baseline_errors <- (
  all_sarima_results$actual -
    baseline_predictions
)

baseline_mae <- mean(abs(baseline_errors))

baseline_rmse <- sqrt(
  mean(baseline_errors^2)
)

# 7. Create dynamic four-model comparison
model_comparison <- data.frame(
  Model = c(
    "Seasonal Naive",
    "Random Forest",
    "XGBoost",
    "SARIMA"
  ),
  
  MAE = c(
    baseline_mae,
    rf_best_params$MAE,
    xgb_best_params$MAE,
    sarima_mae
  ),
  
  RMSE = c(
    baseline_rmse,
    rf_best_params$RMSE,
    xgb_best_params$RMSE,
    sarima_rmse
  )
)

# 8. Verify comparison
stopifnot(
  nrow(model_comparison) == 4,
  all(is.finite(model_comparison$MAE)),
  all(is.finite(model_comparison$RMSE))
)

# 9. Sort by lowest MAE
model_comparison <- model_comparison[
  order(model_comparison$MAE),
]

# 10. Display results
print(model_comparison)

cat("\nFOUR-MODEL COMPARISON CREATED SUCCESSFULLY\n")



# =========================================
# PART 5 - STEP 7.6
# POLICE UNIT-WISE SARIMA PERFORMANCE
# =========================================

library(dplyr)

# 1. Calculate performance for each unit
sarima_unit_performance <- all_sarima_results %>%
  group_by(unit) %>%
  summarise(
    n_forecasts = n(),
    MAE = mean(abs(actual - predicted)),
    RMSE = sqrt(mean((actual - predicted)^2)),
    .groups = "drop"
  ) %>%
  arrange(desc(MAE))

# 2. Print results
print(sarima_unit_performance, n = 17)

# 3. Check number of units
nrow(sarima_unit_performance)

# 4. Check total predictions
sum(sarima_unit_performance$n_forecasts)




# =========================================
# PART 5 - STEP 7.7
# ACTUAL VS PREDICTED SARIMA GRAPH
# =========================================

library(ggplot2)

# 1. Select Barishal Range results
barishal_plot_data <- subset(
  all_sarima_results,
  unit == "Barishal Range"
)

# 2. Create plot
p_sarima <- ggplot(
  barishal_plot_data,
  aes(x = date)
) +
  
  geom_line(
    aes(y = actual, color = "Actual"),
    linewidth = 1
  ) +
  
  geom_line(
    aes(y = predicted, color = "Predicted"),
    linewidth = 1,
    linetype = "dashed"
  ) +
  
  geom_point(
    aes(y = actual, color = "Actual"),
    size = 2
  ) +
  
  geom_point(
    aes(y = predicted, color = "Predicted"),
    size = 2
  ) +
  
  scale_color_manual(
    values = c(
      "Actual" = "#2166AC",
      "Predicted" = "#D6604D"
    )
  ) +
  
  labs(
    title = "SARIMA Forecasting Performance",
    subtitle = "Barishal Range | 2024 Validation Period",
    x = "Month",
    y = "Monthly Reported Cases",
    color = "Series"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

# 3. Display graph
print(p_sarima)

# 4. Save graph
dir.create("figures", showWarnings = FALSE)

ggsave(
  filename = "figures/sarima_barishal_validation.png",
  plot = p_sarima,
  width = 10,
  height = 6,
  dpi = 300
)


# =========================================
# SAVE SARIMA FORECASTING GRAPH
# =========================================

# 1. Create figures folder if needed
dir.create(
  "figures",
  showWarnings = FALSE
)

# 2. Save graph as high-quality PNG
ggplot2::ggsave(
  filename = "figures/sarima_barishal_validation.png",
  plot = p_sarima,
  width = 10,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 3. Verify file saved successfully
file.exists(
  "figures/sarima_barishal_validation.png"
)

# 4. Show exact saved location
normalizePath(
  "figures/sarima_barishal_validation.png"
)

# =========================================
# STEP 7.8 - SAVE FINAL SARIMA RESULTS
# =========================================

# 1. Create results folder
dir.create(
  "results",
  showWarnings = FALSE,
  recursive = TRUE
)

# 2. Save all validation predictions
write.csv(
  all_sarima_results,
  "results/sarima_validation_predictions.csv",
  row.names = FALSE
)

# 3. Save police-unit-wise performance
write.csv(
  sarima_unit_performance,
  "results/sarima_unit_performance.csv",
  row.names = FALSE
)

# 4. Save four-model comparison
write.csv(
  model_comparison,
  "results/four_model_comparison.csv",
  row.names = FALSE
)

# 5. Save residual diagnostics
write.csv(
  sarima_diagnostics,
  "results/sarima_residual_diagnostics.csv",
  row.names = FALSE
)

# 6. Save overall SARIMA metrics
sarima_summary <- data.frame(
  Model = "SARIMA",
  Validation_MAE = sarima_mae,
  Validation_RMSE = sarima_rmse,
  Total_Predictions = nrow(all_sarima_results),
  Police_Units = length(unique(all_sarima_results$unit))
)

write.csv(
  sarima_summary,
  "results/sarima_summary.csv",
  row.names = FALSE
)

# 7. Verify all saved files
required_files <- c(
  "sarima_validation_predictions.csv",
  "sarima_unit_performance.csv",
  "four_model_comparison.csv",
  "sarima_residual_diagnostics.csv",
  "sarima_summary.csv"
)

saved_files <- file.exists(
  file.path("results", required_files)
)

stopifnot(all(saved_files))

cat("\nSARIMA RESULTS SAVED SUCCESSFULLY\n")
cat("Files Saved:", sum(saved_files), "of 5\n")

