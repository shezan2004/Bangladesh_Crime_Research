
# =========================================
# PART 4 - STEP 1.1
# FEATURE ENGINEERING: DATA PREPARATION
# =========================================

# 1. Load cleaned dataset
crime_ml <- read.csv("crime_data_cleaned.csv")

# 2. Convert date column
crime_ml$date <- as.Date(crime_ml$date)

# 3. Sort records by unit and date
crime_ml <- crime_ml[
  order(crime_ml$unit, crime_ml$date),
]

# =========================================
# VERIFY INPUT DATASET
# =========================================

expected_dates <- seq(
  as.Date("2019-01-01"),
  as.Date("2026-06-01"),
  by = "month"
)

stopifnot(
  nrow(crime_ml) == 1530,
  ncol(crime_ml) == 19,
  length(unique(crime_ml$unit)) == 17,
  sum(is.na(crime_ml)) == 0,
  !anyDuplicated(crime_ml[, c("unit", "date")]),
  all(table(crime_ml$unit) == 90),
  all(table(crime_ml$date) == 17),
  identical(
    sort(unique(crime_ml$date)),
    expected_dates
  )
)

cat("Feature Engineering Input Verification: PASSED\n")


# 4. Check dimensions
dim(crime_ml)

# 5. Check first 10 rows
head(
  crime_ml[, c(
    "unit", "date", "total_cases"
  )],
  10
)

# 6. Check unique police units
length(unique(crime_ml$unit))

# 7. Check missing values
sum(is.na(crime_ml))


# =========================================
# PART 4 - STEP 1.2
# CREATE LAG FEATURES
# =========================================

# 1. Load dplyr
library(dplyr)

# 2. Create lag features for each police unit
crime_ml <- crime_ml %>%
  group_by(unit) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    lag_1 = lag(total_cases, 1),
    lag_3 = lag(total_cases, 3),
    lag_12 = lag(total_cases, 12)
  ) %>%
  ungroup()

# 3. Check first 15 rows for Barishal Range
crime_ml %>%
  filter(unit == "Barishal Range") %>%
  select(
    date,
    total_cases,
    lag_1,
    lag_3,
    lag_12
  ) %>%
  head(15)

# 4. Count missing values in lag features
colSums(
  is.na(
    crime_ml[, c(
      "lag_1",
      "lag_3",
      "lag_12"
    )]
  )
)


# =========================================
# PART 4 - STEP 1.3
# ROLLING MEAN FEATURE ENGINEERING
# =========================================

library(dplyr)

# 1. Install slider package (only once)

# 2. Load slider package
library(slider)

# 3. Create rolling averages per police unit
crime_ml <- crime_ml %>%
  group_by(unit) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    rolling_mean_3 = slide_dbl(
      lag_1,
      mean,
      .before = 2,
      .complete = TRUE
    ),
    
    rolling_mean_6 = slide_dbl(
      lag_1,
      mean,
      .before = 5,
      .complete = TRUE
    )
  ) %>%
  ungroup()

# 4. View Barishal Range results
crime_ml %>%
  filter(unit == "Barishal Range") %>%
  select(
    date,
    total_cases,
    lag_1,
    lag_3,
    rolling_mean_3,
    rolling_mean_6
  ) %>%
  head(15)

# 5. Check missing values
colSums(
  is.na(
    crime_ml[, c(
      "rolling_mean_3",
      "rolling_mean_6"
    )]
  )
)



# =========================================
# PART 4 - STEP 1.4
# FINAL ML DATASET PREPARATION
# =========================================

library(dplyr)

# 1. Select target and historical features
ml_data <- crime_ml %>%
  select(
    date,
    year,
    month_number,
    unit,
    total_cases,
    lag_1,
    lag_3,
    lag_12,
    rolling_mean_3,
    rolling_mean_6
  )

# 2. Count missing feature values
colSums(is.na(ml_data))

# 3. Remove rows without full lag history
ml_data <- ml_data %>%
  filter(
    complete.cases(.)
  )

# 4. Check final dimensions
dim(ml_data)

# 5. Verify missing values
sum(is.na(ml_data))

# 6. Check date range
range(ml_data$date)

# 7. Check records per police unit
table(ml_data$unit)


# Save feature-engineered dataset
write.csv(
  ml_data,
  "crime_ml_features.csv",
  row.names = FALSE
)

# Check saved file
file.exists("crime_ml_features.csv")


