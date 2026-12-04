
# =========================================
# PART 5 - STEP 9.1
# EXPANDING WINDOW CROSS-VALIDATION
# =========================================
source("00_config.R")
# 1. Load ML dataset
cv_data <- read.csv("crime_ml_features.csv")

# 2. Convert date
cv_data$date <- as.Date(cv_data$date)

# 3. Sort chronologically
cv_data <- cv_data[
  order(cv_data$date, cv_data$unit),
]

# 4. Define cross-validation folds
cv_folds <- data.frame(
  fold = 1:3,
  train_end = as.Date(c(
    "2021-12-01",
    "2022-12-01",
    "2023-12-01"
  )),
  validation_start = as.Date(c(
    "2022-01-01",
    "2023-01-01",
    "2024-01-01"
  )),
  validation_end = as.Date(c(
    "2022-12-01",
    "2023-12-01",
    "2024-12-01"
  ))
)

# 5. Display fold definitions
print(cv_folds)

# 6. Check total data
dim(cv_data)

# 7. Check date range
range(cv_data$date)


# =========================================
# PART 5 - STEP 9.2
# CROSS-VALIDATION DATA SPLITTING
# =========================================

# 1. Create empty results table
fold_summary <- data.frame()

# 2. Loop through the three folds
for (i in 1:nrow(cv_folds)) {
  
  # Select training data
  fold_train <- subset(
    cv_data,
    date <= cv_folds$train_end[i]
  )
  
  # Select validation data
  fold_validation <- subset(
    cv_data,
    date >= cv_folds$validation_start[i] &
      date <= cv_folds$validation_end[i]
  )
  
  # Store fold information
  fold_summary <- rbind(
    fold_summary,
    data.frame(
      Fold = cv_folds$fold[i],
      Training_Rows = nrow(fold_train),
      Validation_Rows = nrow(fold_validation),
      Training_Units = length(unique(fold_train$unit)),
      Validation_Units = length(unique(fold_validation$unit))
    )
  )
}

# 3. Display summary
print(fold_summary)

# 4. Check total validation observations
sum(fold_summary$Validation_Rows)

# =========================================
# VERIFY EXPANDING WINDOW CV FOLDS
# =========================================

stopifnot(
  nrow(cv_folds) == 3,
  
  identical(
    as.integer(fold_summary$Training_Rows),
    c(408L, 612L, 816L)
  ),
  
  all(fold_summary$Validation_Rows == 204),
  
  all(fold_summary$Training_Units == 17),
  
  all(fold_summary$Validation_Units == 17),
  
  sum(fold_summary$Validation_Rows) == 612,
  
  all(
    cv_folds$train_end <
      cv_folds$validation_start
  ),
  
  all(
    cv_folds$validation_start <=
      cv_folds$validation_end
  )
)

cat("\nEXPANDING WINDOW CV VERIFICATION: PASSED\n")



# =========================================
# PART 5 - STEP 9.3
# RANDOM FOREST CROSS-VALIDATION
# =========================================

library(ranger)

# 1. Store results
rf_cv_results <- data.frame()

# 2. Define model features
rf_features <- c(
  "unit",
  "year",
  "month_number",
  "lag_1",
  "lag_3",
  "lag_12",
  "rolling_mean_3",
  "rolling_mean_6"
)

# 3. Loop through folds
for (i in 1:nrow(cv_folds)) {
  
  # Training period
  fold_train <- subset(
    cv_data,
    date <= cv_folds$train_end[i]
  )
  
  # Validation period
  fold_validation <- subset(
    cv_data,
    date >= cv_folds$validation_start[i] &
      date <= cv_folds$validation_end[i]
  )
  
  # Select features and target
  train_rf <- fold_train[
    , c(rf_features, "total_cases")
  ]
  
  validation_rf <- fold_validation[
    , c(rf_features, "total_cases")
  ]
  
  # Convert unit to factor
  train_rf$unit <- factor(train_rf$unit)
  
  validation_rf$unit <- factor(
    validation_rf$unit,
    levels = levels(train_rf$unit)
  )
  
  # Train Random Forest
  set.seed(MASTER_SEED)
  
  rf_cv_model <- ranger(
    total_cases ~ .,
    data = train_rf,
    num.trees = 500,
    mtry = 3,
    min.node.size = 5,
    respect.unordered.factors = "order",
    seed = MASTER_SEED
  )
  
  # Predict validation data
  predictions <- predict(
    rf_cv_model,
    data = validation_rf
  )$predictions
  
  # Calculate errors
  errors <- (
    validation_rf$total_cases - predictions
  )
  
  # Save results
  rf_cv_results <- rbind(
    rf_cv_results,
    data.frame(
      Fold = cv_folds$fold[i],
      Validation_Year = as.integer(
        format(
          cv_folds$validation_start[i],
          "%Y"
        )
      ),
      MAE = mean(abs(errors)),
      RMSE = sqrt(mean(errors^2))
    )
  )
}

# 4. Display results
print(rf_cv_results)

# 5. Average metrics across folds
cat(
  "Average CV MAE:",
  round(mean(rf_cv_results$MAE), 2), "\n"
)

cat(
  "Average CV RMSE:",
  round(mean(rf_cv_results$RMSE), 2), "\n"
)



# =========================================
# PART 5 - STEP 9.4
# XGBOOST EXPANDING WINDOW CV
# =========================================

library(xgboost)

# 1. Define predictor columns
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

# 2. Prepare results table
xgb_cv_results <- data.frame()

# 3. Loop through CV folds
for (i in 1:nrow(cv_folds)) {
  
  # Training data
  fold_train <- subset(
    cv_data,
    date <= cv_folds$train_end[i]
  )
  
  # Validation data
  fold_validation <- subset(
    cv_data,
    date >= cv_folds$validation_start[i] &
      date <= cv_folds$validation_end[i]
  )
  
  # Fit factor levels using training data
  fold_train$unit <- factor(fold_train$unit)
  
  fold_validation$unit <- factor(
    fold_validation$unit,
    levels = levels(fold_train$unit)
  )
  
  # One-hot encoding
  X_train_cv <- model.matrix(
    ~ . - 1,
    data = fold_train[, xgb_features]
  )
  
  X_val_cv <- model.matrix(
    ~ . - 1,
    data = fold_validation[, xgb_features]
  )
  
  # Ensure feature columns match
  stopifnot(
    identical(
      colnames(X_train_cv),
      colnames(X_val_cv)
    )
  )
  
  # Prepare XGBoost data
  dtrain_cv <- xgb.DMatrix(
    data = X_train_cv,
    label = fold_train$total_cases
  )
  
  dval_cv <- xgb.DMatrix(
    data = X_val_cv,
    label = fold_validation$total_cases
  )
  
  # Train model
  set.seed(MASTER_SEED)
  
  xgb_cv_model <- xgb.train(
    params = list(
      objective = "reg:squarederror",
      eval_metric = "rmse",
      max_depth = 2,
      eta = 0.03,
      subsample = 0.8,
      colsample_bytree = 0.8,
      seed = MASTER_SEED
    ),
    data = dtrain_cv,
    nrounds = 200,
    verbose = 0
  )
  
  # Predict validation year
  predictions <- predict(
    xgb_cv_model,
    dval_cv
  )
  
  # Calculate errors
  errors <- (
    fold_validation$total_cases -
      predictions
  )
  
  # Store metrics
  xgb_cv_results <- rbind(
    xgb_cv_results,
    data.frame(
      Fold = cv_folds$fold[i],
      Validation_Year = as.integer(
        format(
          cv_folds$validation_start[i],
          "%Y"
        )
      ),
      MAE = mean(abs(errors)),
      RMSE = sqrt(mean(errors^2))
    )
  )
}

# 4. Display results
print(xgb_cv_results)

# 5. Average across folds
cat(
  "Average XGBoost CV MAE:",
  round(mean(xgb_cv_results$MAE), 2),
  "\n"
)

cat(
  "Average XGBoost CV RMSE:",
  round(mean(xgb_cv_results$RMSE), 2),
  "\n"
)



# =========================================
# PART 5 - STEP 9.5
# RANDOM FOREST VS XGBOOST CV COMPARISON
# =========================================

# 1. Create comparison table
cv_comparison <- data.frame(
  Year = rf_cv_results$Validation_Year,
  RF_MAE = rf_cv_results$MAE,
  XGB_MAE = xgb_cv_results$MAE,
  RF_RMSE = rf_cv_results$RMSE,
  XGB_RMSE = xgb_cv_results$RMSE
)

# 2. Display year-wise comparison
print(round(cv_comparison, 2))

# 3. Calculate average performance
cv_average <- data.frame(
  Model = c("Random Forest", "XGBoost"),
  Average_MAE = c(
    mean(rf_cv_results$MAE),
    mean(xgb_cv_results$MAE)
  ),
  Average_RMSE = c(
    mean(rf_cv_results$RMSE),
    mean(xgb_cv_results$RMSE)
  )
)

print(cv_average)

# 4. Save results
dir.create("results", showWarnings = FALSE)

write.csv(
  cv_comparison,
  "results/cv_yearwise_comparison.csv",
  row.names = FALSE
)

write.csv(
  cv_average,
  "results/cv_average_comparison.csv",
  row.names = FALSE
)

# 5. Verify saved files
file.exists("results/cv_yearwise_comparison.csv")
file.exists("results/cv_average_comparison.csv")
