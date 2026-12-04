
# =========================================
# PART 5 - STEP 6.1
# XGBOOST MODEL PREPARATION
# =========================================

# Install once

# Load library
library(xgboost)
source("00_config.R")



# =========================================
# PART 5 - STEP 6.2
# LOAD DATA AND ENCODE FEATURES
# =========================================

# 1. Load ML dataset
ml_data <- read.csv("crime_ml_features.csv")

# 2. Convert date
ml_data$date <- as.Date(ml_data$date)

# 3. Create chronological splits
train_data <- subset(
  ml_data,
  date >= as.Date("2020-01-01") &
    date <= as.Date("2023-12-01")
)

validation_data <- subset(
  ml_data,
  date >= as.Date("2024-01-01") &
    date <= as.Date("2024-12-01")
)

# 4. Select predictors
features <- c(
  "unit", "year", "month_number",
  "lag_1", "lag_3", "lag_12",
  "rolling_mean_3", "rolling_mean_6"
)

# 5. Factor encoding with training levels
train_data$unit <- factor(train_data$unit)

validation_data$unit <- factor(
  validation_data$unit,
  levels = levels(train_data$unit)
)

# 6. Build identical numeric feature columns
x_train <- model.matrix(
  ~ . - 1,
  data = train_data[, features]
)

x_validation <- model.matrix(
  ~ . - 1,
  data = validation_data[, features]
)

# 7. Target variables
y_train <- train_data$total_cases
y_validation <- validation_data$total_cases

# =========================================
# XGBOOST DATA VERIFICATION
# =========================================

stopifnot(
  nrow(train_data) == 816,
  nrow(validation_data) == 204,
  
  nrow(x_train) == 816,
  nrow(x_validation) == 204,
  
  ncol(x_train) == 24,
  ncol(x_validation) == 24,
  
  identical(
    colnames(x_train),
    colnames(x_validation)
  ),
  
  length(unique(train_data$unit)) == 17,
  length(unique(validation_data$unit)) == 17,
  
  identical(
    levels(train_data$unit),
    levels(validation_data$unit)
  ),
  
  all(is.finite(x_train)),
  all(is.finite(x_validation)),
  
  all(is.finite(y_train)),
  all(is.finite(y_validation))
)

cat("XGBoost Data Verification: PASSED\n")

cat("Training Matrix:",
    nrow(x_train), "x", ncol(x_train), "\n")

cat("Validation Matrix:",
    nrow(x_validation), "x", ncol(x_validation), "\n")

# 8. Check matrix dimensions
dim(x_train)
dim(x_validation)

# 9. Check for missing values
sum(is.na(x_train))
sum(is.na(x_validation))


# =========================================
# PART 5 - STEP 6.3
# CREATE XGBOOST DMATRIX
# =========================================

# Training DMatrix
dtrain <- xgb.DMatrix(
  data = x_train,
  label = y_train
)

# Validation DMatrix
dvalidation <- xgb.DMatrix(
  data = x_validation,
  label = y_validation
)

# Check
print(dtrain)
print(dvalidation)



# =========================================
# PART 5 - STEP 6.4
# TRAIN XGBOOST MODEL
# =========================================

set.seed(MASTER_SEED)

xgb_params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = 3,
  eta = 0.05,
  subsample = 0.8,
  colsample_bytree = 0.8,
  seed = MASTER_SEED
)

# Train model
xgb_model <- xgb.train(
  params = xgb_params,
  data = dtrain,
  nrounds = 300,
  verbose = 0
)

# Display model
print(xgb_model)



# =========================================
# PART 5 - STEP 6.5
# XGBOOST MODEL VALIDATION
# =========================================

# 1. Predict validation dataset
xgb_predictions <- predict(
  xgb_model,
  dvalidation
)

# 2. Actual crime counts
xgb_actual <- y_validation

# 3. Calculate prediction errors
xgb_errors <- xgb_actual - xgb_predictions

# 4. Calculate MAE
xgb_mae <- mean(
  abs(xgb_errors)
)

# 5. Calculate RMSE
xgb_rmse <- sqrt(
  mean(xgb_errors^2)
)

# 6. Print results
cat(
  "XGBoost Validation MAE:",
  round(xgb_mae, 2), "\n"
)

cat(
  "XGBoost Validation RMSE:",
  round(xgb_rmse, 2), "\n"
)

# =========================================
# XGBOOST VS SEASONAL NAIVE BASELINE
# =========================================

# 1. Generate baseline predictions
xgb_baseline_predictions <- validation_data$lag_12

# 2. Actual validation values
xgb_baseline_actual <- validation_data$total_cases

# 3. Calculate baseline errors
xgb_baseline_errors <- (
  xgb_baseline_actual - xgb_baseline_predictions
)

# 4. Calculate baseline metrics
xgb_baseline_mae <- mean(
  abs(xgb_baseline_errors)
)

xgb_baseline_rmse <- sqrt(
  mean(xgb_baseline_errors^2)
)

# 5. Compare models
xgb_comparison <- data.frame(
  Model = c("Seasonal Naive", "XGBoost"),
  MAE = c(xgb_baseline_mae, xgb_mae),
  RMSE = c(xgb_baseline_rmse, xgb_rmse)
)

# 6. Display comparison
print(xgb_comparison)






# =========================================
# PART 5 - STEP 6.6.1
# XGBOOST HYPERPARAMETER GRID
# =========================================

# Create combinations
xgb_grid <- expand.grid(
  max_depth = c(2, 3, 5),
  eta = c(0.03, 0.05, 0.1),
  nrounds = c(200, 300)
)

# Check the combinations
print(xgb_grid)

# Number of combinations
nrow(xgb_grid)




# =========================================
# PART 5 - STEP 6.6.2
# XGBOOST GRID SEARCH
# =========================================

xgb_tuning_results <- data.frame()

for (i in 1:nrow(xgb_grid)) {
  
  set.seed(MASTER_SEED)
  
  params <- list(
    objective = "reg:squarederror",
    eval_metric = "rmse",
    max_depth = xgb_grid$max_depth[i],
    eta = xgb_grid$eta[i],
    subsample = 0.8,
    colsample_bytree = 0.8,
    seed = MASTER_SEED
  )
  
  model <- xgb.train(
    params = params,
    data = dtrain,
    nrounds = xgb_grid$nrounds[i],
    verbose = 0
  )
  
  predictions <- predict(
    model,
    dvalidation
  )
  
  errors <- y_validation - predictions
  
  mae <- mean(abs(errors))
  rmse <- sqrt(mean(errors^2))
  
  xgb_tuning_results <- rbind(
    xgb_tuning_results,
    data.frame(
      max_depth = xgb_grid$max_depth[i],
      eta = xgb_grid$eta[i],
      nrounds = xgb_grid$nrounds[i],
      MAE = mae,
      RMSE = rmse
    )
  )
}

# Sort by lowest MAE
xgb_tuning_results <- xgb_tuning_results[
  order(xgb_tuning_results$MAE),
]

# Display all tuning results
print(xgb_tuning_results)




# =========================================
# PART 5 - STEP 6.6.3
# SELECT BEST XGBOOST PARAMETERS
# =========================================

best_xgb <- xgb_tuning_results[1, ]

print(best_xgb)

cat("Best max_depth:", best_xgb$max_depth, "\n")
cat("Best eta:", best_xgb$eta, "\n")
cat("Best nrounds:", best_xgb$nrounds, "\n")
cat("Best Validation MAE:",
    round(best_xgb$MAE, 2), "\n")
cat("Best Validation RMSE:",
    round(best_xgb$RMSE, 2), "\n")

# =========================================
# STEP 6.7 - SAVE BEST XGBOOST RESULTS
# =========================================

# 1. Create results folder
dir.create(
  "results",
  showWarnings = FALSE,
  recursive = TRUE
)

# 2. Save complete tuning results
write.csv(
  xgb_tuning_results,
  "results/xgb_tuning_results.csv",
  row.names = FALSE
)

# 3. Save best parameters as CSV
write.csv(
  best_xgb,
  "results/xgb_best_params.csv",
  row.names = FALSE
)

# 4. Save best parameters as RDS
saveRDS(
  best_xgb,
  "results/xgb_best_params.rds"
)

# 5. Verify saved files
stopifnot(
  file.exists("results/xgb_tuning_results.csv"),
  file.exists("results/xgb_best_params.csv"),
  file.exists("results/xgb_best_params.rds")
)

cat("\nXGBOOST RESULTS SAVED SUCCESSFULLY\n")

