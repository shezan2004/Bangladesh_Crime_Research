
# =========================================
# PART 5 - STEP 7.1
# SARIMA MODEL PREPARATION
# =========================================

# Install only once
install.packages("forecast")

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
# COMPARE ALL FOUR MODELS
# =========================================

model_comparison <- data.frame(
  Model = c(
    "Seasonal Naive",
    "Random Forest",
    "XGBoost Tuned",
    "SARIMA"
  ),
  
  MAE = c(
    158.41,
    96.84,
    91.23,
    sarima_mae
  ),
  
  RMSE = c(
    296.84,
    197.41,
    179.43,
    sarima_rmse
  )
)

# Sort models by lowest MAE
model_comparison <- model_comparison[
  order(model_comparison$MAE),
]

# Display comparison
print(model_comparison)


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
