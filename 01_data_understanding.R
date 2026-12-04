
# ====================================
# Bangladesh Crime Research
# Part 1: Dataset Understanding
# ====================================

# Install once manually if required:
# install.packages("readr")

library(readr)

# Step 3: Load CSV dataset
crime <- read_csv("crime_data.csv")

# Step 4: Display first 6 rows
head(crime)

# Step 5: Check rows and columns
dim(crime)

# Step 6: Check variable names
names(crime)

# Step 7: Check dataset structure
str(crime)

# Step 8: Statistical summary
summary(crime)


# ======================================
# PART 2: DATA CLEANING
# STEP 1: Missing & Duplicate Check
# ======================================

# 1. Total missing values
sum(is.na(crime))

# 2. Missing values in each column
colSums(is.na(crime))

# 3. Completely duplicated rows
sum(duplicated(crime))

# 4. Duplicate year-month-unit records
sum(duplicated(
  crime[, c("year", "month", "unit")]
))

# 5. View all police unit names
sort(unique(crime$unit))

# 6. Number of records in each year
table(crime$year)


# ========================================
# PART 2: DATA CLEANING
# STEP 2: Correct Police Unit Names
# ========================================

# 1. Check spelling differences
table(crime$unit)

# 2. Correct the spelling
crime$unit[crime$unit == "Ralway Range"] <- "Railway Range"

# 3. Check unique police units again
sort(unique(crime$unit))

# 4. Count police units
length(unique(crime$unit))

# 5. Verify each police unit's records
table(crime$unit)


# =========================================
# PART 2: STEP 3
# MONTH CONVERSION & DATE CREATION
# =========================================

# 1. Convert month names into numbers
crime$month_number <- match(
  crime$month,
  month.name
)

# 2. Check first 10 records
head(
  crime[, c("year", "month", "month_number")],
  10
)

# 3. Check invalid month names
sum(is.na(crime$month_number))


# =====================================
# PART 2 - STEP 3.2
# CREATE DATE COLUMN
# =====================================

# 1. Create date column
crime$date <- as.Date(
  paste(
    crime$year,
    crime$month_number,
    "01",
    sep = "-"
  ),
  format = "%Y-%m-%d"
)

# 2. View first 10 rows
head(
  crime[, c("year", "month", "month_number", "date")],
  10
)

# 3. Check missing dates
sum(is.na(crime$date))

# 4. Check minimum and maximum dates
range(crime$date)

# 5. Count unique dates
length(unique(crime$date))


# =====================================
# PART 2 - STEP 3.3
# CHRONOLOGICAL SORTING
# =====================================

# 1. Sort dataset by date and police unit
crime <- crime[
  order(crime$date, crime$unit),
]

# 2. View first 10 rows
head(
  crime[, c("date", "unit", "total_cases")],
  10
)

# 3. View last 10 rows
tail(
  crime[, c("date", "unit", "total_cases")],
  10
)

# 4. Verify chronological order
is.unsorted(crime$date)

# 5. Check total records
nrow(crime)


# =========================================
# PART 2 - STEP 4
# CRIME COUNT VALIDATION
# =========================================

# 1. List of crime categories
crime_columns <- c(
  "dacoity",
  "robbery",
  "murder",
  "speedy_trial",
  "riot",
  "woman_child_repression",
  "kidnapping",
  "police_assault",
  "burglary",
  "theft",
  "other_cases",
  "recovery_cases"
)

# 2. Calculate sum of all categories
crime$calculated_total <- rowSums(
  crime[, crime_columns]
)

# 3. Compare with reported total
crime$total_difference <- (
  crime$total_cases - crime$calculated_total
)

# 4. Count mismatched records
sum(crime$total_difference != 0)

# 5. Show records with mismatched totals
crime[
  crime$total_difference != 0,
  c("year", "month", "unit",
    "total_cases", "calculated_total",
    "total_difference")
]

# 6. Check negative crime counts
sum(crime[, crime_columns] < 0)



# =====================================

# =====================================
# PART 2 - STEP 5.2
# SAVE CLEANED CSV FILE
# =====================================

# 1. Remove temporary validation columns
# Keep only the original 17 columns
# plus month_number and date

crime_clean <- crime[
  , setdiff(
    names(crime),
    c("calculated_total", "total_difference")
  ),
  drop = FALSE
]

# 2. Verify cleaned dataset
stopifnot(
  nrow(crime_clean) == 1530,
  ncol(crime_clean) == 19,
  length(unique(crime_clean$unit)) == 17,
  sum(is.na(crime_clean)) == 0,
  sum(duplicated(crime_clean)) == 0,
  sum(duplicated(
    crime_clean[, c("year", "month", "unit")]
  )) == 0,
  all(crime_clean$total_cases ==
        rowSums(crime_clean[, crime_columns])),
  all(as.matrix(
    crime_clean[, crime_columns]
  ) >= 0)
)

# 3. Save cleaned dataset
write.csv(
  crime_clean,
  "crime_data_cleaned.csv",
  row.names = FALSE
)

# 4. Reload saved dataset
crime_check <- read.csv(
  "crime_data_cleaned.csv"
)

# 5. Verify saved dataset
cat("Cleaned Rows:", nrow(crime_check), "\n")
cat("Cleaned Columns:", ncol(crime_check), "\n")

cat("Police Units:",
    length(unique(crime_check$unit)), "\n")

cat("Missing Values:",
    sum(is.na(crime_check)), "\n")

cat("Saved CSV:",
    file.exists("crime_data_cleaned.csv"), "\n")

cat("\nDATA CLEANING COMPLETED SUCCESSFULLY\n")

# ======================================
# PART 2 - STEP 5.3
# VERIFY CLEANED DATASET
# ======================================

# 1. Check file exists
file.exists("crime_data_cleaned.csv")

# 2. Reload cleaned CSV
crime_check <- read.csv(
  "crime_data_cleaned.csv"
)

# 3. Check rows and columns
dim(crime_check)

# 4. Check missing values
sum(is.na(crime_check))

# 5. Check first 6 rows
head(crime_check)

# 6. Verify unique police units
length(unique(crime_check$unit))

