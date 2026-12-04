
# =========================================
# PART 5 - STEP 10.1
# FINAL TRAINING & TEST PREPARATION
# =========================================
# Load central reproducibility configuration
source("00_config.R")
# 1. Load feature dataset
final_data <- read.csv(
  "crime_ml_features.csv"
)

# 2. Convert date
final_data$date <- as.Date(final_data$date)

# 3. Sort chronologically
final_data <- final_data[
  order(final_data$date, final_data$unit),
]

# 4. Final training data: 2020-2024
final_train <- subset(
  final_data,
  date <= as.Date("2024-12-01")
)

# 5. Held-out test data: 2025-Jun 2026
final_test <- subset(
  final_data,
  date >= as.Date("2025-01-01") &
    date <= as.Date("2026-06-01")
)

# 6. Check dimensions
dim(final_train)
dim(final_test)

# 7. Check date ranges
range(final_train$date)
range(final_test$date)

# 8. Check missing values
sum(is.na(final_train))
sum(is.na(final_test))

# 9. Check total observations
nrow(final_train) + nrow(final_test)



# =========================================
# PART 5 - STEP 10.2
# FINAL RANDOM FOREST TRAINING
# =========================================

library(ranger)

# 1. Define predictor columns
final_features <- c(
  "unit",
  "year",
  "month_number",
  "lag_1",
  "lag_3",
  "lag_12",
  "rolling_mean_3",
  "rolling_mean_6"
)

# 2. Prepare training data
final_train_rf <- final_train[
  , c(final_features, "total_cases")
]

# 3. Convert police unit to factor
final_train_rf$unit <- factor(
  final_train_rf$unit
)


# 4. Load best Random Forest parameters
stopifnot(
  file.exists("results/rf_best_params.rds")
)

final_rf_best <- readRDS(
  "results/rf_best_params.rds"
)

stopifnot(
  nrow(final_rf_best) == 1,
  all(is.finite(final_rf_best$mtry)),
  all(is.finite(final_rf_best$min_node_size))
)

# 5. Train final Random Forest
set.seed(MASTER_SEED)

final_rf_model <- ranger(
  total_cases ~ .,
  data = final_train_rf,
  num.trees = 500,
  mtry = as.integer(final_rf_best$mtry[1]),
  min.node.size = as.integer(
    final_rf_best$min_node_size[1]
  ),
  importance = "permutation",
  respect.unordered.factors = "order",
  seed = MASTER_SEED
)

# 6. Display selected parameters
cat("Final RF mtry:", final_rf_best$mtry[1], "\n")
cat("Final RF min.node.size:",
    final_rf_best$min_node_size[1], "\n")


# 5. Display model summary
print(final_rf_model)

# 6. Check number of training rows
nrow(final_train_rf)



# =========================================
# PART 5 - STEP 10.3
# FINAL XGBOOST MODEL TRAINING
# =========================================

library(xgboost)

# 1. Define features
xgb_features <- c(
  "unit",
  "year",
  "month_number",
  "lag_1",
  "lag_3",
  "lag_12",
  "rolling_mean_3",
  "rolling_mean_6"
)

# 2. Prepare factor using training levels
final_train$unit <- factor(final_train$unit)

# 3. Convert features to numeric matrix
final_x_train <- model.matrix(
  ~ . - 1,
  data = final_train[, xgb_features]
)

# 4. Define target
final_y_train <- final_train$total_cases

# 5. Create XGBoost DMatrix
final_dtrain <- xgb.DMatrix(
  data = final_x_train,
  label = final_y_train
)



# 6. Load best XGBoost parameters
stopifnot(
  file.exists("results/xgb_best_params.rds")
)

final_xgb_best <- readRDS(
  "results/xgb_best_params.rds"
)

stopifnot(
  nrow(final_xgb_best) == 1,
  all(is.finite(final_xgb_best$max_depth)),
  all(is.finite(final_xgb_best$eta)),
  all(is.finite(final_xgb_best$nrounds))
)

# 7. Define selected hyperparameters
final_xgb_params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = as.integer(final_xgb_best$max_depth[1]),
  eta = as.numeric(final_xgb_best$eta[1]),
  subsample = 0.8,
  colsample_bytree = 0.8,
  seed = MASTER_SEED
)

# 8. Train final XGBoost model
set.seed(MASTER_SEED)

final_xgb_model <- xgb.train(
  params = final_xgb_params,
  data = final_dtrain,
  nrounds = as.integer(final_xgb_best$nrounds[1]),
  verbose = 0
)

# 9. Display selected parameters
cat("Final XGBoost max_depth:",
    final_xgb_best$max_depth[1], "\n")

cat("Final XGBoost eta:",
    final_xgb_best$eta[1], "\n")

cat("Final XGBoost nrounds:",
    final_xgb_best$nrounds[1], "\n")

# 8. Display model summary
print(final_xgb_model)

# 9. Verify dimensions
dim(final_x_train)
length(final_y_train)



# =========================================
# PART 5 - STEP 10.4
# FINAL TEST FEATURE PREPARATION
# =========================================

library(xgboost)

# 1. Copy test data for Random Forest
final_test_rf <- final_test[
  , c(final_features, "total_cases")
]

# 2. Match categorical levels with training
final_test_rf$unit <- factor(
  final_test_rf$unit,
  levels = levels(final_train_rf$unit)
)

# 3. Prepare XGBoost test features
final_test_xgb <- final_test

final_test_xgb$unit <- factor(
  final_test_xgb$unit,
  levels = levels(final_train$unit)
)

# 4. Create numeric test matrix
final_x_test <- model.matrix(
  ~ . - 1,
  data = final_test_xgb[, xgb_features]
)

# 5. Verify matching columns
identical(
  colnames(final_x_train),
  colnames(final_x_test)
)

# 6. Check dimensions
dim(final_test_rf)
dim(final_x_test)

# 7. Check for missing values
sum(is.na(final_test_rf))
sum(is.na(final_x_test))



# =========================================
# PART 5 - STEP 10.5
# FINAL RF AND XGBOOST TEST PREDICTIONS
# =========================================

library(ranger)
library(xgboost)

# 1. Random Forest predictions
final_rf_predictions <- predict(
  final_rf_model,
  data = final_test_rf
)$predictions

# 2. XGBoost predictions
final_xgb_predictions <- predict(
  final_xgb_model,
  final_x_test
)

# 3. Actual test values
final_actual <- final_test$total_cases

# 4. Create prediction results table
final_predictions <- data.frame(
  date = final_test$date,
  unit = final_test$unit,
  actual = final_actual,
  RF_Predicted = final_rf_predictions,
  XGB_Predicted = final_xgb_predictions
)

# 5. Display first 10 predictions
head(final_predictions, 10)

# 6. Verify prediction counts
length(final_rf_predictions)
length(final_xgb_predictions)

# 7. Check missing predictions
sum(is.na(final_predictions))



# =========================================
# PART 5 - STEP 10.6
# FINAL TEST MAE AND RMSE
# =========================================

# 1. Random Forest errors
rf_test_errors <- (
  final_predictions$actual -
    final_predictions$RF_Predicted
)

# 2. XGBoost errors
xgb_test_errors <- (
  final_predictions$actual -
    final_predictions$XGB_Predicted
)

# 3. Random Forest evaluation
rf_test_mae <- mean(abs(rf_test_errors))

rf_test_rmse <- sqrt(
  mean(rf_test_errors^2)
)

# 4. XGBoost evaluation
xgb_test_mae <- mean(abs(xgb_test_errors))

xgb_test_rmse <- sqrt(
  mean(xgb_test_errors^2)
)

# 5. Create final test comparison
test_comparison <- data.frame(
  Model = c("Random Forest", "XGBoost"),
  MAE = c(rf_test_mae, xgb_test_mae),
  RMSE = c(rf_test_rmse, xgb_test_rmse)
)

# 6. Display results
print(test_comparison)

# 7. Check test observation count
nrow(final_predictions)


# =========================================
# PART 5 - STEP 10.7
# SEASONAL NAIVE FINAL TEST EVALUATION
# =========================================

# 1. Seasonal naive predictions
naive_test_predictions <- final_test$lag_12

# 2. Actual test values
naive_test_actual <- final_test$total_cases

# 3. Calculate prediction errors
naive_test_errors <- (
  naive_test_actual - naive_test_predictions
)

# 4. Calculate MAE
naive_test_mae <- mean(
  abs(naive_test_errors)
)

# 5. Calculate RMSE
naive_test_rmse <- sqrt(
  mean(naive_test_errors^2)
)

# 6. Print results
cat(
  "Seasonal Naive Test MAE:",
  round(naive_test_mae, 2), "\n"
)

cat(
  "Seasonal Naive Test RMSE:",
  round(naive_test_rmse, 2), "\n"
)

# 7. Check prediction count
length(naive_test_predictions)

# 8. Verify missing predictions
sum(is.na(naive_test_predictions))


# =========================================
# PART 5 - STEP 10.8
# FINAL SARIMA TEST FORECASTING
# =========================================

library(forecast)

# 1. Load cleaned monthly dataset
sarima_data <- read.csv(
  "crime_data_cleaned.csv"
)

sarima_data$date <- as.Date(sarima_data$date)

# 2. Sort police units and dates
sarima_data <- sarima_data[
  order(sarima_data$unit, sarima_data$date),
]

# 3. Get all police units
sarima_units <- sort(unique(sarima_data$unit))

# 4. Create empty results table
sarima_test_results <- data.frame()

# 5. Train and forecast each unit
for (current_unit in sarima_units) {
  
  cat("Processing:", current_unit, "\n")
  
  # Select one unit
  unit_data <- subset(
    sarima_data,
    unit == current_unit
  )
  
  # Training: Jan 2019 - Dec 2024
  unit_train <- subset(
    unit_data,
    date <= as.Date("2024-12-01")
  )
  
  # Testing: Jan 2025 - Jun 2026
  unit_test <- subset(
    unit_data,
    date >= as.Date("2025-01-01") &
      date <= as.Date("2026-06-01")
  )
  
  # Create monthly time series
  unit_ts <- ts(
    unit_train$total_cases,
    start = c(2019, 1),
    frequency = 12
  )
  
  # Fit SARIMA on training data only
  unit_model <- auto.arima(
    unit_ts,
    seasonal = TRUE,
    stepwise = FALSE,
    approximation = FALSE
  )
  
  # Historical observed values
  history_values <- as.numeric(unit_ts)
  
  # Store monthly predictions
  unit_predictions <- numeric(
    nrow(unit_test)
  )
  
  # Rolling one-step forecasts
  for (i in 1:nrow(unit_test)) {
    
    current_ts <- ts(
      history_values,
      start = c(2019, 1),
      frequency = 12
    )
    
    # Update model state using observed history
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
    
    # Reveal current actual AFTER prediction
    history_values <- c(
      history_values,
      unit_test$total_cases[i]
    )
  }
  
  # Store unit results
  unit_results <- data.frame(
    unit = current_unit,
    date = unit_test$date,
    actual = unit_test$total_cases,
    predicted = unit_predictions
  )
  
  sarima_test_results <- rbind(
    sarima_test_results,
    unit_results
  )
}

# 6. Verify dimensions
dim(sarima_test_results)

# 7. Check missing predictions
sum(is.na(sarima_test_results$predicted))

# 8. Check unit coverage
length(unique(sarima_test_results$unit))



# =========================================
# PART 5 - STEP 10.9.1
# FINAL SARIMA TEST EVALUATION
# =========================================

# 1. Calculate SARIMA prediction errors
sarima_test_errors <- (
  sarima_test_results$actual -
    sarima_test_results$predicted
)

# 2. Calculate MAE
sarima_test_mae <- mean(
  abs(sarima_test_errors)
)

# 3. Calculate RMSE
sarima_test_rmse <- sqrt(
  mean(sarima_test_errors^2)
)

# 4. Print results
cat(
  "SARIMA Test MAE:",
  round(sarima_test_mae, 2), "\n"
)

cat(
  "SARIMA Test RMSE:",
  round(sarima_test_rmse, 2), "\n"
)


# =========================================
# PART 5 - STEP 10.9.2
# VERIFY MODEL PREDICTION ALIGNMENT
# =========================================

# 1. Check duplicate unit-date records
sum(duplicated(
  sarima_test_results[, c("unit", "date")]
))

# 2. Check duplicate records in ML predictions
sum(duplicated(
  final_predictions[, c("unit", "date")]
))

# 3. Match SARIMA predictions to ML records
match_index <- match(
  paste(final_predictions$unit,
        final_predictions$date),
  paste(sarima_test_results$unit,
        sarima_test_results$date)
)

# 4. Check unmatched records
sum(is.na(match_index))

# 5. Check actual values match
all(
  final_predictions$actual ==
    sarima_test_results$actual[match_index]
)


# =========================================
# PART 5 - STEP 10.9.3
# FINAL FOUR-MODEL TEST COMPARISON
# =========================================

# 1. Combine final test metrics
final_model_comparison <- data.frame(
  Model = c(
    "Seasonal Naive",
    "Random Forest",
    "XGBoost",
    "SARIMA"
  ),
  
  MAE = c(
    naive_test_mae,
    rf_test_mae,
    xgb_test_mae,
    sarima_test_mae
  ),
  
  RMSE = c(
    naive_test_rmse,
    rf_test_rmse,
    xgb_test_rmse,
    sarima_test_rmse
  )
)

# 2. Sort by lowest MAE
final_model_comparison <-
  final_model_comparison[
    order(final_model_comparison$MAE),
  ]

# 3. Display final results
print(final_model_comparison)


# =========================================
# PART 5 - STEP 11.1
# SAVE FINAL MODEL COMPARISON
# =========================================

# 1. Create results folder
dir.create(
  "results",
  showWarnings = FALSE
)

# 2. Save final comparison
write.csv(
  final_model_comparison,
  "results/final_test_model_comparison.csv",
  row.names = FALSE
)

# 3. Verify saved file
file.exists(
  "results/final_test_model_comparison.csv"
)

# 4. Display final comparison
print(final_model_comparison)


