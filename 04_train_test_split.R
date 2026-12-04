
# =========================================
# PART 5 - STEP 1
# TIME-BASED DATA SPLITTING
# =========================================

# 1. Load feature-engineered dataset
ml_data <- read.csv("crime_ml_features.csv")

# 2. Convert date column
ml_data$date <- as.Date(ml_data$date)

# 3. Sort chronologically
ml_data <- ml_data[
  order(ml_data$date, ml_data$unit),
]

# 4. Create training dataset
train_data <- subset(
  ml_data,
  date >= as.Date("2020-01-01") &
    date <= as.Date("2023-12-01")
)

# 5. Create validation dataset
validation_data <- subset(
  ml_data,
  date >= as.Date("2024-01-01") &
    date <= as.Date("2024-12-01")
)

# 6. Create testing dataset
test_data <- subset(
  ml_data,
  date >= as.Date("2025-01-01") &
    date <= as.Date("2026-06-01")
)

# 7. Check dataset dimensions
dim(train_data)
dim(validation_data)
dim(test_data)

# 8. Check time ranges
range(train_data$date)
range(validation_data$date)
range(test_data$date)

# 9. Verify total observations
nrow(train_data) +
  nrow(validation_data) +
  nrow(test_data)


# =========================================
# PART 5 - STEP 2
# FEATURE AND TARGET SELECTION
# =========================================

# 1. Define predictor columns
feature_columns <- c(
  "unit",
  "year",
  "month_number",
  "lag_1",
  "lag_3",
  "lag_12",
  "rolling_mean_3",
  "rolling_mean_6"
)

# 2. Define target column
target_column <- "total_cases"

# 3. Select training features
X_train <- train_data[, feature_columns]
y_train <- train_data[[target_column]]

# 4. Select validation features
X_validation <- validation_data[, feature_columns]
y_validation <- validation_data[[target_column]]

# 5. Select testing features
X_test <- test_data[, feature_columns]
y_test <- test_data[[target_column]]

# 6. Check dimensions
dim(X_train)
dim(X_validation)
dim(X_test)

# 7. Check target lengths
length(y_train)
length(y_validation)
length(y_test)

# 8. View first few training features
head(X_train)

# 9. View first few target values
head(y_train)


# =========================================
# PART 5 - STEP 3
# SEASONAL NAIVE BASELINE MODEL
# =========================================

# 1. Predictions for validation data
validation_pred <- validation_data$lag_12

# 2. Actual values
validation_actual <- validation_data$total_cases

# 3. Calculate errors
validation_error <- (
  validation_actual - validation_pred
)

# 4. Mean Absolute Error
baseline_mae <- mean(
  abs(validation_error)
)

# 5. Root Mean Squared Error
baseline_rmse <- sqrt(
  mean(validation_error^2)
)

# 6. Print results
cat("Baseline Validation MAE:",
    round(baseline_mae, 2), "\n")

cat("Baseline Validation RMSE:",
    round(baseline_rmse, 2), "\n")

# =========================================
# STEP 4 - FINAL SPLIT VERIFICATION
# =========================================

# Verify row counts
stopifnot(
  nrow(train_data) == 816,
  nrow(validation_data) == 204,
  nrow(test_data) == 306,
  nrow(ml_data) == 1326
)

# Verify date ranges
stopifnot(
  all(range(train_data$date) ==
        as.Date(c("2020-01-01", "2023-12-01"))),
  
  all(range(validation_data$date) ==
        as.Date(c("2024-01-01", "2024-12-01"))),
  
  all(range(test_data$date) ==
        as.Date(c("2025-01-01", "2026-06-01")))
)

# Verify chronological separation
stopifnot(
  max(train_data$date) < min(validation_data$date),
  max(validation_data$date) < min(test_data$date)
)

# Verify police unit distribution
stopifnot(
  all(table(train_data$unit) == 48),
  all(table(validation_data$unit) == 12),
  all(table(test_data$unit) == 18)
)

# Verify missing values
stopifnot(
  sum(is.na(X_train)) == 0,
  sum(is.na(X_validation)) == 0,
  sum(is.na(X_test)) == 0,
  sum(is.na(y_train)) == 0,
  sum(is.na(y_validation)) == 0,
  sum(is.na(y_test)) == 0
)

# Verify baseline predictions
stopifnot(
  length(validation_pred) == 204,
  all(is.finite(validation_pred))
)

cat("\nTRAIN / VALIDATION / TEST SPLIT: PASSED\n")
cat("Training:", nrow(train_data), "\n")
cat("Validation:", nrow(validation_data), "\n")
cat("Testing:", nrow(test_data), "\n")
cat("Total:", nrow(train_data) +
      nrow(validation_data) +
      nrow(test_data), "\n")

