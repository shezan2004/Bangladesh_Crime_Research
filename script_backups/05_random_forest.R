
# =========================================
# PART 5 - STEP 4.1
# RANDOM FOREST MODEL PREPARATION
# =========================================

# Install only once
install.packages("ranger")

# Load library
library(ranger)



# =========================================
# PART 5 - STEP 4.2
# LOAD DATA FOR RANDOM FOREST
# =========================================

# 1. Load feature-engineered dataset
ml_data <- read.csv("crime_ml_features.csv")

# 2. Convert date
ml_data$date <- as.Date(ml_data$date)

# 3. Create training dataset
train_data <- subset(
  ml_data,
  date >= as.Date("2020-01-01") &
    date <= as.Date("2023-12-01")
)

# 4. Create validation dataset
validation_data <- subset(
  ml_data,
  date >= as.Date("2024-01-01") &
    date <= as.Date("2024-12-01")
)

# 5. Define model predictors
model_features <- c(
  "unit",
  "year",
  "month_number",
  "lag_1",
  "lag_3",
  "lag_12",
  "rolling_mean_3",
  "rolling_mean_6"
)

# 6. Select predictors and target
train_rf <- train_data[
  , c(model_features, "total_cases")
]

validation_rf <- validation_data[
  , c(model_features, "total_cases")
]

# 7. Encode police unit as categorical
train_rf$unit <- factor(train_rf$unit)

validation_rf$unit <- factor(
  validation_rf$unit,
  levels = levels(train_rf$unit)
)

# 8. Verify data
dim(train_rf)
dim(validation_rf)
str(train_rf)


# =========================================
# PART 5 - STEP 4.3
# TRAIN RANDOM FOREST
# =========================================

set.seed(123)

rf_model <- ranger(
  total_cases ~ .,
  data = train_rf,
  num.trees = 500,
  mtry = 3,
  min.node.size = 5,
  importance = "permutation",
  respect.unordered.factors = "order"
)

# Model summary
print(rf_model)


# =========================================
# PART 5 - STEP 4.4
# VALIDATE RANDOM FOREST MODEL
# =========================================

# 1. Predict 2024 data
rf_predictions <- predict(
  rf_model,
  data = validation_rf
)$predictions

# 2. Actual values
rf_actual <- validation_rf$total_cases

# 3. Calculate errors
rf_errors <- rf_actual - rf_predictions

# 4. Evaluation metrics
rf_mae <- mean(abs(rf_errors))

rf_rmse <- sqrt(mean(rf_errors^2))

# 5. Print evaluation results
cat(
  "Random Forest Validation MAE:",
  round(rf_mae, 2), "\n"
)

cat(
  "Random Forest Validation RMSE:",
  round(rf_rmse, 2), "\n"
)

# 6. Compare with baseline
comparison <- data.frame(
  Model = c("Seasonal Naive", "Random Forest"),
  MAE = c(158.41, rf_mae),
  RMSE = c(296.84, rf_rmse)
)

print(comparison)


# =========================================
# PART 5 - STEP 5.1
# RANDOM FOREST HYPERPARAMETER TUNING
# =========================================

library(ranger)

# 1. Create hyperparameter combinations
tuning_grid <- expand.grid(
  mtry = c(2, 3, 5),
  min_node_size = c(3, 5, 10)
)

# 2. Prepare results table
tuning_results <- data.frame()

# 3. Train and validate each combination
for (i in 1:nrow(tuning_grid)) {
  
  set.seed(123)
  
  model <- ranger(
    total_cases ~ .,
    data = train_rf,
    num.trees = 500,
    mtry = tuning_grid$mtry[i],
    min.node.size = tuning_grid$min_node_size[i],
    respect.unordered.factors = "order"
  )
  
  predictions <- predict(
    model,
    data = validation_rf
  )$predictions
  
  actual <- validation_rf$total_cases
  
  mae <- mean(abs(actual - predictions))
  
  rmse <- sqrt(mean((actual - predictions)^2))
  
  tuning_results <- rbind(
    tuning_results,
    data.frame(
      mtry = tuning_grid$mtry[i],
      min_node_size = tuning_grid$min_node_size[i],
      MAE = mae,
      RMSE = rmse
    )
  )
}

# 4. Sort results by lowest MAE
tuning_results <- tuning_results[
  order(tuning_results$MAE),
]

# 5. View results
print(tuning_results)


# =========================================
# PART 5 - STEP 5.2
# SELECT BEST HYPERPARAMETERS
# =========================================

best_params <- tuning_results[1, ]

print(best_params)

cat(
  "Best mtry:",
  best_params$mtry, "\n"
)

cat(
  "Best min.node.size:",
  best_params$min_node_size, "\n"
)

cat(
  "Best Validation MAE:",
  round(best_params$MAE, 2), "\n"
)

cat(
  "Best Validation RMSE:",
  round(best_params$RMSE, 2), "\n"
)
