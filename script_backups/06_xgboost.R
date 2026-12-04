
# =========================================
# PART 5 - STEP 6.1
# XGBOOST MODEL PREPARATION
# =========================================

# Install once
install.packages("xgboost")

# Load library
library(xgboost)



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

set.seed(123)

# Define hyperparameters
xgb_params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = 3,
  eta = 0.05,
  subsample = 0.8,
  colsample_bytree = 0.8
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
  
  set.seed(123)
  
  params <- list(
    objective = "reg:squarederror",
    eval_metric = "rmse",
    max_depth = xgb_grid$max_depth[i],
    eta = xgb_grid$eta[i],
    subsample = 0.8,
    colsample_bytree = 0.8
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

