
# =========================================
# BANGLADESH CRIME FORECASTING RESEARCH
# MASTER REPRODUCIBILITY SCRIPT
# =========================================

# 1. Required R packages
required_packages <- c(
  "ggplot2",
  "dplyr",
  "tidyr",
  "slider",
  "ranger",
  "xgboost",
  "forecast",
  "readr"
)

# 2. Check missing packages
missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

cat("Missing Packages:",
    length(missing_packages), "\n")

print(missing_packages)

# 3. Research scripts in execution order
pipeline_scripts <- c(
  "02_exploratory_data_analysis.R",
  "03_feature_engineering.R",
  "04_train_test_split.R",
  "05_random_forest.R",
  "06_xgboost.R",
  "07_sarima.R",
  "08_model_comparison.R",
  "09_time_series_cross_validation.R",
  "10_final_model_evaluation.R",
  "11_final_results_analysis.R",
  "12_explainable_ai.R",
  "13_research_results.R"
)

# 4. Verify all scripts exist
script_exists <- file.exists(pipeline_scripts)

# 5. Verify backups
backup_exists <- file.exists(
  file.path("script_backups", pipeline_scripts)
)

# 6. Display readiness summary
readiness <- data.frame(
  Script = pipeline_scripts,
  Exists = script_exists,
  Backup_Exists = backup_exists
)

print(readiness)

cat(
  "Scripts Available:",
  sum(script_exists),
  "out of",
  length(pipeline_scripts),
  "\n"
)

cat(
  "Backups Available:",
  sum(backup_exists),
  "out of",
  length(pipeline_scripts),
  "\n"
)

# 7. Check whether execution is safe to prepare
ready_to_test <- (
  length(missing_packages) == 0 &&
    all(script_exists) &&
    all(backup_exists)
)

cat("Ready for Execution Testing:",
    ready_to_test, "\n")

# IMPORTANT:
# Do not run the full pipeline yet.
# Execution will be enabled after dependency review.



# =========================================
# PART 7 - STEP 7.8.9
# SCRIPT EXECUTION SAFETY AUDIT
# =========================================

# 1. Define operations to inspect
write_pattern <- paste(
  c(
    "write\\.csv\\s*\\(",
    "write_csv\\s*\\(",
    "ggsave\\s*\\(",
    "saveRDS\\s*\\(",
    "save\\s*\\(",
    "file\\.copy\\s*\\(",
    "writeLines\\s*\\(",
    "unlink\\s*\\(",
    "file\\.remove\\s*\\("
  ),
  collapse = "|"
)

# 2. Inspect all research scripts
write_audit <- lapply(
  pipeline_scripts,
  function(file) {
    
    lines <- readLines(file, warn = FALSE)
    
    # Exclude standalone comments
    active_lines <- lines[
      !grepl("^\\s*#", lines)
    ]
    
    matches <- grep(
      write_pattern,
      active_lines,
      value = TRUE
    )
    
    data.frame(
      Script = file,
      Write_Commands = length(matches)
    )
  }
)

# 3. Combine audit results
write_audit <- do.call(
  rbind,
  write_audit
)

# 4. Display results
print(write_audit, row.names = FALSE)

# 5. Count all matching commands
cat(
  "Total Potential Write Commands:",
  sum(write_audit$Write_Commands),
  "\n"
)

# 6. Check which scripts need review
scripts_to_review <- write_audit$Script[
  write_audit$Write_Commands > 0
]

print(scripts_to_review)


# =========================================
# PART 7 - STEP 7.8.10
# CREATE SAFE REPRODUCIBILITY TEST COPY
# =========================================

# 1. Locate original project directory
original_project <- normalizePath(
  getwd(),
  mustWork = TRUE
)

# 2. Define separate test directory
test_project <- file.path(
  dirname(original_project),
  "Bangladesh_Crime_Research_ReproTest"
)

# 3. Prevent copying onto the original folder
stopifnot(
  normalizePath(
    original_project,
    winslash = "/"
  ) != normalizePath(
    test_project,
    winslash = "/",
    mustWork = FALSE
  )
)

# 4. Stop if test directory already exists
if (dir.exists(test_project)) {
  stop(
    "Test folder already exists. Do not overwrite."
  )
}

# 5. Create test directory
dir.create(test_project)

# 6. Copy all project files and subfolders
project_items <- list.files(
  original_project,
  all.files = TRUE,
  no.. = TRUE,
  full.names = TRUE
)

copy_status <- file.copy(
  from = project_items,
  to = test_project,
  recursive = TRUE,
  copy.mode = TRUE
)

# 7. Verify copy results
cat(
  "Project Items:",
  length(project_items), "\n"
)

cat(
  "Successfully Copied:",
  sum(copy_status), "\n"
)

cat(
  "Copy Successful:",
  all(copy_status), "\n"
)

# 8. Show test location
cat(
  "Test Project Location:",
  test_project, "\n"
)



# =========================================
# PART 7 - STEP 7.8.11
# VERIFY TEST PROJECT FILE INTEGRITY
# =========================================

# 1. List all original project files
original_files <- list.files(
  original_project,
  recursive = TRUE,
  full.names = FALSE,
  all.files = TRUE,
  no.. = TRUE,
  include.dirs = FALSE
)

# 2. List all copied project files
test_files <- list.files(
  test_project,
  recursive = TRUE,
  full.names = FALSE,
  all.files = TRUE,
  no.. = TRUE,
  include.dirs = FALSE
)

# 3. Check file inventory matches
inventory_match <- setequal(
  original_files,
  test_files
)

# 4. Compare hashes for matching files
common_files <- intersect(
  original_files,
  test_files
)

original_hashes <- tools::md5sum(
  file.path(original_project, common_files)
)

test_hashes <- tools::md5sum(
  file.path(test_project, common_files)
)

hash_match <- (
  unname(original_hashes) ==
    unname(test_hashes)
)

# 5. Display results
cat(
  "Original Files:",
  length(original_files), "\n"
)

cat(
  "Test Files:",
  length(test_files), "\n"
)

cat(
  "Inventory Match:",
  inventory_match, "\n"
)

cat(
  "Matching File Hashes:",
  sum(hash_match, na.rm = TRUE),
  "out of",
  length(common_files), "\n"
)

cat(
  "All Common Files Match:",
  all(!is.na(hash_match) & hash_match),
  "\n"
)

# 6. Show mismatched files, if any
print(common_files[is.na(hash_match) | !hash_match])


# =========================================
# PART 7 - STEP 7.8.12
# VERIFY RESEARCH FILES ONLY
# =========================================

# 1. Exclude RStudio temporary/session files
research_files <- original_files[
  !grepl(
    "^\\.Rproj\\.user/",
    original_files
  )
]

# 2. Get corresponding test files
test_research_files <- test_files[
  !grepl(
    "^\\.Rproj\\.user/",
    test_files
  )
]

# 3. Check research file inventory
research_inventory_match <- setequal(
  research_files,
  test_research_files
)

# 4. Compare MD5 hashes
original_research_hashes <- tools::md5sum(
  file.path(original_project, research_files)
)

test_research_hashes <- tools::md5sum(
  file.path(test_project, research_files)
)

# 5. Verify matching content
research_hash_match <- (
  unname(original_research_hashes) ==
    unname(test_research_hashes)
)

# 6. Display results
cat(
  "Research Files:",
  length(research_files), "\n"
)

cat(
  "Research Inventory Match:",
  research_inventory_match, "\n"
)

cat(
  "Matching Research File Hashes:",
  sum(research_hash_match, na.rm = TRUE),
  "out of",
  length(research_files), "\n"
)

cat(
  "All Research Files Match:",
  all(!is.na(research_hash_match) &
        research_hash_match),
  "\n"
)

# 7. Display mismatched files
print(
  research_files[
    is.na(research_hash_match) |
      !research_hash_match
  ]
)

# =========================================
# PART 7 - STEP 7.8.15
# TEST FIRST RESEARCH SCRIPT
# =========================================

# 1. Create temporary test script
eda_test_file <- tempfile(fileext = ".R")

# 2. Prepare test execution
writeLines(
  c(
    sprintf(
      "setwd(%s)",
      deparse(normalizePath(
        test_project,
        winslash = "/"
      ))
    ),
    'cat("EDA Test Started\\n")',
    'tryCatch({',
    '  source("02_exploratory_data_analysis.R",',
    '         local = .GlobalEnv, echo = FALSE)',
    '  cat("EDA_EXECUTION_STATUS: SUCCESS\\n")',
    '}, error = function(e) {',
    '  cat("EDA_EXECUTION_STATUS: FAILED\\n")',
    '  cat("ERROR:", conditionMessage(e), "\\n")',
    '  quit(save = "no", status = 1)',
    '})'
  ),
  eda_test_file
)

# 3. Run in independent R process
eda_test_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c(
      "--vanilla",
      shQuote(eda_test_file)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
)

# 4. Display final output lines
cat(
  tail(eda_test_output, 20),
  sep = "\n"
)

# 5. Check execution status
eda_exit_status <- attr(
  eda_test_output,
  "status"
)

if (is.null(eda_exit_status)) {
  eda_exit_status <- 0
}

cat(
  "EDA Process Exit Status:",
  eda_exit_status,
  "\n"
)

# 6. Remove temporary test script
unlink(eda_test_file)


# =========================================
# PART 7 - STEP 7.8.16
# VERIFY EDA NUMERICAL REPRODUCIBILITY
# =========================================

# 1. Load original dataset
original_data <- read.csv(
  file.path(
    original_project,
    "crime_data_cleaned.csv"
  )
)

# 2. Load test-copy dataset
test_data_copy <- read.csv(
  file.path(
    test_project,
    "crime_data_cleaned.csv"
  )
)

# 3. Calculate core statistics
get_eda_stats <- function(data) {
  
  c(
    Observations = nrow(data),
    Police_Units = length(unique(data$unit)),
    Total_Cases = sum(data$total_cases),
    Total_2019 = sum(
      data$total_cases[data$year == 2019]
    ),
    Total_2024 = sum(
      data$total_cases[data$year == 2024]
    ),
    Total_2025 = sum(
      data$total_cases[data$year == 2025]
    )
  )
}

# 4. Calculate statistics for both copies
original_stats <- get_eda_stats(original_data)
test_stats <- get_eda_stats(test_data_copy)

# 5. Create comparison table
eda_comparison <- data.frame(
  Statistic = names(original_stats),
  Original = as.numeric(original_stats),
  Test_Copy = as.numeric(test_stats),
  Match = as.numeric(original_stats) ==
    as.numeric(test_stats)
)

# 6. Display comparison
print(eda_comparison)

# 7. Verify all statistics
cat(
  "All EDA Statistics Match:",
  all(eda_comparison$Match),
  "\n"
)

# =========================================
# PART 7 - STEP 7.8.17
# FRESH-SESSION FEATURE ENGINEERING TEST
# =========================================

# 1. Create temporary execution script
feature_test_file <- tempfile(fileext = ".R")

# 2. Prepare test script
writeLines(
  c(
    sprintf(
      "setwd(%s)",
      deparse(normalizePath(
        test_project,
        winslash = "/"
      ))
    ),
    'cat("FEATURE TEST STARTED\\n")',
    'tryCatch({',
    '  source("03_feature_engineering.R",',
    '         local = .GlobalEnv, echo = FALSE)',
    '  cat("FEATURE_EXECUTION_STATUS: SUCCESS\\n")',
    '}, error = function(e) {',
    '  cat("FEATURE_EXECUTION_STATUS: FAILED\\n")',
    '  cat("ERROR:", conditionMessage(e), "\\n")',
    '  quit(save = "no", status = 1)',
    '})'
  ),
  feature_test_file
)

# 3. Execute in fresh R process
feature_test_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c(
      "--vanilla",
      shQuote(feature_test_file)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
)

# 4. Show last 20 output lines
cat(
  tail(feature_test_output, 20),
  sep = "\n"
)

# 5. Check exit status
feature_exit_status <- attr(
  feature_test_output,
  "status"
)

if (is.null(feature_exit_status)) {
  feature_exit_status <- 0
}

cat(
  "Feature Process Exit Status:",
  feature_exit_status,
  "\n"
)

# 6. Remove temporary script
unlink(feature_test_file)

# =========================================
# PART 7 - STEP 7.8.18
# FEATURE ENGINEERING REPRODUCIBILITY
# =========================================

# 1. Load original feature dataset
original_features <- read.csv(
  file.path(
    original_project,
    "crime_ml_features.csv"
  )
)

# 2. Load reproduced feature dataset
reproduced_features <- read.csv(
  file.path(
    test_project,
    "crime_ml_features.csv"
  )
)

# 3. Compare dataset dimensions
cat(
  "Original Dimensions:",
  dim(original_features), "\n"
)

cat(
  "Reproduced Dimensions:",
  dim(reproduced_features), "\n"
)

# 4. Check column names
cat(
  "Column Names Match:",
  identical(
    names(original_features),
    names(reproduced_features)
  ),
  "\n"
)

# 5. Compare all data values
feature_comparison <- all.equal(
  original_features,
  reproduced_features,
  check.attributes = TRUE
)

cat(
  "All Feature Values Match:",
  isTRUE(feature_comparison),
  "\n"
)

# 6. Display differences, if any
if (!isTRUE(feature_comparison)) {
  print(feature_comparison)
}

# 7. Compare exact file contents
original_hash <- tools::md5sum(
  file.path(original_project, "crime_ml_features.csv")
)

reproduced_hash <- tools::md5sum(
  file.path(test_project, "crime_ml_features.csv")
)

cat(
  "Feature CSV Hash Match:",
  identical(
    unname(original_hash),
    unname(reproduced_hash)
  ),
  "\n"
)

# =========================================
# PART 7 - STEP 7.8.19
# RANDOM FOREST REPRODUCIBILITY TEST
# =========================================

# 1. Create temporary R script
rf_repro_file <- tempfile(fileext = ".R")

# 2. Prepare fresh-process instructions
writeLines(
  c(
    sprintf(
      "setwd(%s)",
      deparse(normalizePath(
        test_project,
        winslash = "/"
      ))
    ),
    
    'library(ranger)',
    
    'data <- read.csv("crime_ml_features.csv")',
    'data$date <- as.Date(data$date)',
    
    'train <- subset(data, date <= as.Date("2024-12-01"))',
    
    'features <- c("unit", "year", "month_number",',
    '  "lag_1", "lag_3", "lag_12",',
    '  "rolling_mean_3", "rolling_mean_6")',
    
    'train_rf <- train[, c(features, "total_cases")]',
    'train_rf$unit <- factor(train_rf$unit)',
    
    'set.seed(123)',
    
    'model <- ranger(',
    '  total_cases ~ .,',
    '  data = train_rf,',
    '  num.trees = 500,',
    '  mtry = 3,',
    '  min.node.size = 5,',
    '  importance = "permutation",',
    '  respect.unordered.factors = "order"',
    ')',
    
    'cat("RF_REPRO_STATUS: SUCCESS\\n")',
    'cat("TRAINING_ROWS:", nrow(train_rf), "\\n")',
    'cat("OOB_MSE:", model$prediction.error, "\\n")',
    'cat("OOB_R2:", model$r.squared, "\\n")'
  ),
  rf_repro_file
)

# 3. Execute fresh process
rf_repro_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c("--vanilla", shQuote(rf_repro_file)),
    stdout = TRUE,
    stderr = TRUE
  )
)

# 4. Display results
cat(rf_repro_output, sep = "\n")

# 5. Check process exit status
rf_repro_exit <- attr(rf_repro_output, "status")

if (is.null(rf_repro_exit)) {
  rf_repro_exit <- 0
}

cat("RF Process Exit Status:", rf_repro_exit, "\n")

# 6. Remove temporary script
unlink(rf_repro_file)

# =========================================
# PART 7 - STEP 7.8.20
# RANDOM FOREST DETERMINISM CHECK
# =========================================

library(ranger)

# 1. Use the same final training dataset
rf_check_data <- final_train_rf

# 2. Train first model
set.seed(123)

rf_check_1 <- ranger(
  total_cases ~ .,
  data = rf_check_data,
  num.trees = 500,
  mtry = 3,
  min.node.size = 5,
  importance = "permutation",
  respect.unordered.factors = "order",
  num.threads = 1,
  seed = 123
)

# 3. Train second model
set.seed(123)

rf_check_2 <- ranger(
  total_cases ~ .,
  data = rf_check_data,
  num.trees = 500,
  mtry = 3,
  min.node.size = 5,
  importance = "permutation",
  respect.unordered.factors = "order",
  num.threads = 1,
  seed = 123
)

# 4. Compare OOB MSE
cat(
  "Model 1 OOB MSE:",
  rf_check_1$prediction.error, "\n"
)

cat(
  "Model 2 OOB MSE:",
  rf_check_2$prediction.error, "\n"
)

# 5. Compare OOB R2
cat(
  "Model 1 OOB R2:",
  rf_check_1$r.squared, "\n"
)

cat(
  "Model 2 OOB R2:",
  rf_check_2$r.squared, "\n"
)

# 6. Check exact matching
cat(
  "OOB MSE Match:",
  identical(
    rf_check_1$prediction.error,
    rf_check_2$prediction.error
  ),
  "\n"
)

cat(
  "OOB R2 Match:",
  identical(
    rf_check_1$r.squared,
    rf_check_2$r.squared
  ),
  "\n"
)

# =========================================
# PART 7 - STEP 7.8.21
# CROSS-PROCESS RF REPRODUCIBILITY TEST
# =========================================

# 1. Create temporary test script
rf_cross_file <- tempfile(fileext = ".R")

# 2. Prepare new-process instructions
writeLines(
  c(
    sprintf(
      "setwd(%s)",
      deparse(normalizePath(
        test_project,
        winslash = "/"
      ))
    ),
    
    'library(ranger)',
    
    'data <- read.csv("crime_ml_features.csv")',
    'data$date <- as.Date(data$date)',
    
    'train <- subset(data, date <= as.Date("2024-12-01"))',
    
    'features <- c("unit", "year", "month_number",',
    '  "lag_1", "lag_3", "lag_12",',
    '  "rolling_mean_3", "rolling_mean_6")',
    
    'train_rf <- train[, c(features, "total_cases")]',
    'train_rf$unit <- factor(train_rf$unit)',
    
    'set.seed(123)',
    
    'model <- ranger(',
    '  total_cases ~ .,',
    '  data = train_rf,',
    '  num.trees = 500,',
    '  mtry = 3,',
    '  min.node.size = 5,',
    '  importance = "permutation",',
    '  respect.unordered.factors = "order",',
    '  num.threads = 1,',
    '  seed = 123',
    ')',
    
    'cat("RF_CROSS_STATUS: SUCCESS\\n")',
    'cat("TRAINING_ROWS:", nrow(train_rf), "\\n")',
    'cat("OOB_MSE:", model$prediction.error, "\\n")',
    'cat("OOB_R2:", model$r.squared, "\\n")'
  ),
  rf_cross_file
)

# 3. Run in new R process
rf_cross_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c(
      "--vanilla",
      shQuote(rf_cross_file)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
)

# 4. Display output
cat(rf_cross_output, sep = "\n")

# 5. Check process exit status
rf_cross_exit <- attr(rf_cross_output, "status")

if (is.null(rf_cross_exit)) {
  rf_cross_exit <- 0
}

cat(
  "RF Cross-Process Exit Status:",
  rf_cross_exit,
  "\n"
)

# 6. Remove temporary script
unlink(rf_cross_file)

# =========================================
# PART 7 - STEP 7.8.22
# RANDOM FOREST TRAINING DATA VERIFICATION
# =========================================

# 1. Load dataset from Test Project
check_data <- read.csv(
  file.path(test_project, "crime_ml_features.csv")
)

check_data$date <- as.Date(check_data$date)

# 2. Recreate training dataset
check_train <- subset(
  check_data,
  date <= as.Date("2024-12-01")
)

check_features <- c(
  "unit", "year", "month_number",
  "lag_1", "lag_3", "lag_12",
  "rolling_mean_3", "rolling_mean_6"
)

check_train_rf <- check_train[
  , c(check_features, "total_cases")
]

check_train_rf$unit <- factor(check_train_rf$unit)

# 3. Compare dimensions
cat(
  "Training Dimensions Match:",
  identical(
    dim(final_train_rf),
    dim(check_train_rf)
  ), "\n"
)

# 4. Compare column names
cat(
  "Column Names Match:",
  identical(
    names(final_train_rf),
    names(check_train_rf)
  ), "\n"
)

# 5. Compare all training values
cat(
  "Training Values Match:",
  isTRUE(
    all.equal(
      final_train_rf,
      check_train_rf,
      check.attributes = TRUE
    )
  ), "\n"
)

# 6. Compare factor levels
cat(
  "Police Unit Levels Match:",
  identical(
    levels(final_train_rf$unit),
    levels(check_train_rf$unit)
  ), "\n"
)

# 7. Compare exact row order
cat(
  "Row Order Match:",
  identical(
    rownames(final_train_rf),
    rownames(check_train_rf)
  ), "\n"
)

# =========================================
# PART 7 - STEP 7.8.23
# DIAGNOSE RANDOM FOREST DATA DIFFERENCES
# =========================================

# 1. Check detailed comparison message
cat("Detailed Comparison:\n")

print(
  all.equal(
    final_train_rf,
    check_train_rf,
    check.attributes = TRUE
  )
)

# 2. Compare without row-name attributes
cat("\nComparison Ignoring Attributes:\n")

print(
  all.equal(
    final_train_rf,
    check_train_rf,
    check.attributes = FALSE
  )
)

# 3. Compare sorted datasets

# Sort both using the same columns
sort_columns <- c(
  "unit",
  "year",
  "month_number"
)

original_sorted <- final_train_rf[
  do.call(
    order,
    final_train_rf[sort_columns]
  ),
]

check_sorted <- check_train_rf[
  do.call(
    order,
    check_train_rf[sort_columns]
  ),
]

# Remove row-name differences
rownames(original_sorted) <- NULL
rownames(check_sorted) <- NULL

# 4. Verify sorted values
cat(
  "\nSorted Training Values Match:",
  isTRUE(
    all.equal(
      original_sorted,
      check_sorted,
      check.attributes = TRUE
    )
  ),
  "\n"
)

# 5. Show first three unit-month records
head(
  final_train_rf[
    , c("unit", "year", "month_number")
  ],
  3
)

head(
  check_train_rf[
    , c("unit", "year", "month_number")
  ],
  3
)

# =========================================
# STEP 7.8.24
# CORRECTED CROSS-PROCESS RF TEST
# =========================================

# 1. Create temporary script
rf_corrected_file <- tempfile(fileext = ".R")

# 2. Prepare fresh-process code
writeLines(
  c(
    sprintf(
      "setwd(%s)",
      deparse(normalizePath(
        test_project,
        winslash = "/"
      ))
    ),
    
    'library(ranger)',
    'data <- read.csv("crime_ml_features.csv")',
    'data$date <- as.Date(data$date)',
    
    '# Sort by date, then police unit',
    'data <- data[order(data$date, data$unit), ]',
    
    'train <- subset(data, date <= as.Date("2024-12-01"))',
    
    'features <- c("unit", "year", "month_number",',
    '              "lag_1", "lag_3", "lag_12",',
    '              "rolling_mean_3", "rolling_mean_6")',
    
    'train_rf <- train[, c(features, "total_cases")]',
    'train_rf$unit <- factor(train_rf$unit)',
    
    '# Reset row names',
    'rownames(train_rf) <- NULL',
    
    'set.seed(123)',
    
    'model <- ranger(',
    '  total_cases ~ .,',
    '  data = train_rf,',
    '  num.trees = 500,',
    '  mtry = 3,',
    '  min.node.size = 5,',
    '  importance = "permutation",',
    '  respect.unordered.factors = "order",',
    '  num.threads = 1,',
    '  seed = 123',
    ')',
    
    'cat("RF_CORRECTED_STATUS: SUCCESS\\n")',
    'cat("TRAINING_ROWS:", nrow(train_rf), "\\n")',
    'cat("OOB_MSE:", model$prediction.error, "\\n")',
    'cat("OOB_R2:", model$r.squared, "\\n")'
  ),
  rf_corrected_file
)

# 3. Execute fresh R process
rf_corrected_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c("--vanilla", shQuote(rf_corrected_file)),
    stdout = TRUE,
    stderr = TRUE
  )
)

# 4. Display results
cat(rf_corrected_output, sep = "\n")

# 5. Exit status
rf_corrected_exit <- attr(rf_corrected_output, "status")

if (is.null(rf_corrected_exit)) {
  rf_corrected_exit <- 0
}

cat(
  "RF Corrected Exit Status:",
  rf_corrected_exit,
  "\n"
)

# 6. Remove temporary script
unlink(rf_corrected_file)


# =========================================
# PART 7 - STEP 7.8.25
# XGBOOST REPRODUCIBILITY PREPARATION
# =========================================

# 1. Find existing XGBoost-related objects
xgb_objects <- ls(
  envir = .GlobalEnv,
  pattern = "xgb|XGB|dtrain|train_matrix"
)

cat("XGBoost Related Objects:\n")
print(xgb_objects)

# 2. Check important training objects
candidate_objects <- c(
  "final_train_xgb",
  "final_xgb_model",
  "xgb_model",
  "dtrain"
)

cat("\nObject Availability:\n")

print(
  data.frame(
    Object = candidate_objects,
    Exists = vapply(
      candidate_objects,
      exists,
      logical(1),
      envir = .GlobalEnv,
      inherits = FALSE
    )
  )
)

# 3. Check installed XGBoost version
cat(
  "\nXGBoost Version:",
  as.character(packageVersion("xgboost")),
  "\n"
)




# =========================================
# STEP 7.8.26
# ORIGINAL XGBOOST CONFIGURATION CHECK
# =========================================

library(xgboost)

# 1. Inspect training matrix dimensions
cat("DMatrix Rows:", nrow(dtrain), "\n")
cat("DMatrix Columns:", ncol(dtrain), "\n")

# 2. Inspect training feature names
cat("\nTraining Feature Names:\n")
print(colnames(dtrain))

# 3. Inspect saved model feature names
cat("\nFinal Model Feature Names:\n")
print(final_xgb_model$feature_names)

# 4. Inspect model configuration
cat("\nFinal XGBoost Model Configuration:\n")

xgb_config <- xgb.config(final_xgb_model)

cat(
  substr(xgb_config, 1, 3500),
  "\n"
)

# 5. Inspect number of boosting rounds
cat(
  "\nBoosting Rounds:",
  xgb.niter(final_xgb_model),
  "\n"
)


# =========================================
# STEP 7.8.26.2
# FIND ORIGINAL XGBOOST TRAINING CODE
# =========================================

# 1. Find research R scripts
r_scripts <- list.files(
  original_project,
  pattern = "\\.R$",
  full.names = TRUE
)

# 2. Search important XGBoost commands
search_terms <- paste(
  c(
    "xgb.train",
    "xgboost(",
    "xgb.DMatrix",
    "model.matrix",
    "max_depth",
    "nrounds",
    "eta"
  ),
  collapse = "|",
  sep = ""
)

# 3. Inspect matching code lines
for (script in r_scripts) {
  
  code_lines <- readLines(
    script,
    warn = FALSE
  )
  
  matches <- grep(
    search_terms,
    code_lines,
    fixed = FALSE
  )
  
  if (length(matches) > 0) {
    
    cat(
      "\nFILE:",
      basename(script),
      "\n"
    )
    
    for (i in matches) {
      cat(i, ":", code_lines[i], "\n")
    }
  }
}


# 1. Define original project path
original_project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research"

# 2. Check the folder
dir.exists(original_project)

# 3. Find all R scripts
r_scripts <- list.files(
  original_project,
  pattern = "\\.R$",
  full.names = TRUE
)

# 4. Display script names
print(basename(r_scripts))


# =========================================
# STEP 7.8.26.3
# INSPECT ORIGINAL XGBOOST SCRIPT
# =========================================

# 1. Locate XGBoost script
xgb_script_path <- file.path(
  original_project,
  "06_xgboost.R"
)

# 2. Read script
xgb_code <- readLines(
  xgb_script_path,
  warn = FALSE
)

# 3. Display code with line numbers
cat(
  paste0(
    seq_along(xgb_code),
    ": ",
    xgb_code
  ),
  sep = "\n"
)


# =========================================
# STEP 7.8.27
# FIND FINAL XGBOOST TRAINING CODE
# =========================================

# 1. Load final evaluation script
final_script <- readLines(
  file.path(
    original_project,
    "10_final_model_evaluation.R"
  ),
  warn = FALSE
)

# 2. Find relevant lines
matches <- grep(
  "xgb|XGB|model.matrix|set.seed|order\\(",
  final_script,
  ignore.case = TRUE
)

# 3. Include surrounding code
context_lines <- sort(unique(
  unlist(lapply(matches, function(i) {
    seq(
      max(1, i - 4),
      min(length(final_script), i + 8)
    )
  }))
))

# 4. Print with line numbers
cat(
  paste0(
    context_lines,
    ": ",
    final_script[context_lines]
  ),
  sep = "\n"
)


# =========================================
# STEP 7.8.28
# FIND FINAL XGBOOST TRAINING
# =========================================

# 1. Find training-related commands
matches <- grep(
  "final_xgb_model|xgb.train|xgb.DMatrix|xgb_params|xgb_matrix",
  final_script
)

# 2. Display surrounding lines
if (length(matches) > 0) {
  
  line_numbers <- sort(unique(
    unlist(lapply(matches, function(i) {
      seq(
        max(1, i - 6),
        min(length(final_script), i + 10)
      )
    }))
  ))
  
  cat(
    paste0(
      line_numbers,
      ": ",
      final_script[line_numbers]
    ),
    sep = "\n"
  )
  
} else {
  cat("No matching training code found.\n")
}

# =========================================
# STEP 7.8.29
# LOCATE FINAL XGBOOST MODEL CREATION
# =========================================

# 1. Search all research scripts
for (script_path in r_scripts) {
  
  script_lines <- readLines(
    script_path,
    warn = FALSE
  )
  
  # Find final model references and training
  matches <- grep(
    "final_xgb_model|xgb.train",
    script_lines
  )
  
  if (length(matches) > 0) {
    
    cat(
      "\n==========",
      basename(script_path),
      "==========\n"
    )
    
    for (i in matches) {
      
      cat(
        "Line", i, ":",
        script_lines[i],
        "\n"
      )
    }
  }
}

# =========================================
# PART 7 - STEP 7.8.30
# INSPECT FINAL XGBOOST TRAINING CODE
# =========================================

# 1. Load final evaluation script
final_script <- readLines(
  file.path(
    original_project,
    "10_final_model_evaluation.R"
  ),
  warn = FALSE
)

# 2. Select lines 1 to 165
line_numbers <- seq_len(
  min(165, length(final_script))
)

# 3. Display code with line numbers
cat(
  paste0(
    line_numbers,
    ": ",
    final_script[line_numbers]
  ),
  sep = "\n"
)

# =========================================
# STEP 7.8.31
# FRESH-SESSION FINAL XGBOOST TEST
# =========================================

# 1. Set project locations
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

rscript_path <- file.path(
  R.home("bin"),
  "Rscript.exe"
)

# 2. Create temporary script
xgb_repro_file <- tempfile(fileext = ".R")

# 3. Prepare fresh-process code
writeLines(
  c(
    sprintf(
      "setwd(%s)",
      deparse(normalizePath(
        test_project,
        winslash = "/",
        mustWork = TRUE
      ))
    ),
    
    'library(xgboost)',
    
    '# Load and sort original feature dataset',
    'data <- read.csv("crime_ml_features.csv")',
    'data$date <- as.Date(data$date)',
    'data <- data[order(data$date, data$unit), ]',
    
    '# Final training period',
    'train <- subset(data, date <= as.Date("2024-12-01"))',
    
    '# Original predictor order',
    'features <- c(',
    '  "unit", "year", "month_number",',
    '  "lag_1", "lag_3", "lag_12",',
    '  "rolling_mean_3", "rolling_mean_6"',
    ')',
    
    '# Original categorical encoding',
    'train$unit <- factor(train$unit)',
    
    'x_train <- model.matrix(',
    '  ~ . - 1,',
    '  data = train[, features]',
    ')',
    
    'y_train <- train$total_cases',
    
    '# Create DMatrix',
    'dtrain <- xgb.DMatrix(',
    '  data = x_train,',
    '  label = y_train',
    ')',
    
    '# Original final hyperparameters',
    'params <- list(',
    '  objective = "reg:squarederror",',
    '  eval_metric = "rmse",',
    '  max_depth = 2,',
    '  eta = 0.03,',
    '  subsample = 0.8,',
    '  colsample_bytree = 0.8',
    ')',
    
    '# Reproduce final model',
    'set.seed(123)',
    
    'model <- xgb.train(',
    '  params = params,',
    '  data = dtrain,',
    '  nrounds = 200,',
    '  verbose = 0',
    ')',
    
    '# Training and model checks',
    'cat("XGB_REPRO_STATUS: SUCCESS\\n")',
    'cat("TRAINING_ROWS:", nrow(x_train), "\\n")',
    'cat("FEATURE_COLUMNS:", ncol(x_train), "\\n")',
    'cat("BOOSTING_ROUNDS:", xgb.niter(model), "\\n")',
    
    '# Generate reproducibility fingerprint',
    'pred <- predict(model, dtrain)',
    
    'cat("TRAIN_PREDICTION_SUM:",',
    '    sprintf("%.8f", sum(pred)), "\\n")',
    
    'cat("FIRST_PREDICTION:",',
    '    sprintf("%.8f", pred[1]), "\\n")'
  ),
  xgb_repro_file
)

# 4. Execute in fresh R process
xgb_repro_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c(
      "--vanilla",
      shQuote(xgb_repro_file)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
)

# 5. Display results
cat(xgb_repro_output, sep = "\n")

# 6. Check process exit status
xgb_repro_exit <- attr(
  xgb_repro_output,
  "status"
)

if (is.null(xgb_repro_exit)) {
  xgb_repro_exit <- 0
}

cat(
  "XGB Process Exit Status:",
  xgb_repro_exit,
  "\n"
)

# 7. Remove temporary script
unlink(xgb_repro_file)


# =========================================
# STEP 7.8.31.2
# XGBOOST VERSION COMPATIBILITY CHECK
# =========================================

library(xgboost)

# 1. Check installed version
cat(
  "XGBoost Version:",
  as.character(packageVersion("xgboost")),
  "\n"
)

# 2. Check availability of functions
cat(
  "xgb.niter Available:",
  exists(
    "xgb.niter",
    envir = asNamespace("xgboost"),
    inherits = FALSE
  ),
  "\n"
)

cat(
  "xgb.attributes Available:",
  exists(
    "xgb.attributes",
    envir = asNamespace("xgboost"),
    inherits = FALSE
  ),
  "\n"
)

# 3. Verify required training function
cat(
  "xgb.train Available:",
  exists(
    "xgb.train",
    envir = asNamespace("xgboost"),
    inherits = FALSE
  ),
  "\n"
)


# =========================================
# PART 7 - STEP 7.8.32
# CORRECTED XGBOOST REPRODUCIBILITY TEST
# =========================================

# 1. Define test project and executable
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

rscript_path <- file.path(
  R.home("bin"), "Rscript.exe"
)

# 2. Create temporary script
xgb_fixed_file <- tempfile(fileext = ".R")

# 3. Prepare fresh R process
writeLines(
  c(
    sprintf(
      "setwd(%s)",
      deparse(normalizePath(
        test_project,
        winslash = "/",
        mustWork = TRUE
      ))
    ),
    
    'library(xgboost)',
    
    '# Load and sort data',
    'data <- read.csv("crime_ml_features.csv")',
    'data$date <- as.Date(data$date)',
    'data <- data[order(data$date, data$unit), ]',
    
    '# Training period',
    'train <- subset(data, date <= as.Date("2024-12-01"))',
    
    '# Feature selection',
    'features <- c(',
    '  "unit", "year", "month_number",',
    '  "lag_1", "lag_3", "lag_12",',
    '  "rolling_mean_3", "rolling_mean_6"',
    ')',
    
    '# Original feature encoding',
    'train$unit <- factor(train$unit)',
    
    'x_train <- model.matrix(',
    '  ~ . - 1,',
    '  data = train[, features]',
    ')',
    
    'y_train <- train$total_cases',
    
    '# Create training matrix',
    'dtrain <- xgb.DMatrix(',
    '  data = x_train,',
    '  label = y_train',
    ')',
    
    '# Original hyperparameters',
    'params <- list(',
    '  objective = "reg:squarederror",',
    '  eval_metric = "rmse",',
    '  max_depth = 2,',
    '  eta = 0.03,',
    '  subsample = 0.8,',
    '  colsample_bytree = 0.8',
    ')',
    
    '# Train model',
    'set.seed(123)',
    
    'model <- xgb.train(',
    '  params = params,',
    '  data = dtrain,',
    '  nrounds = 200,',
    '  verbose = 0',
    ')',
    
    '# Prediction fingerprint',
    'pred <- predict(model, dtrain)',
    
    'cat("XGB_REPRO_STATUS: SUCCESS\\n")',
    'cat("TRAINING_ROWS:", nrow(x_train), "\\n")',
    'cat("FEATURE_COLUMNS:", ncol(x_train), "\\n")',
    'cat("CONFIGURED_ROUNDS: 200\\n")',
    
    'cat("TRAIN_PREDICTION_SUM:",',
    'sprintf("%.8f", sum(pred)), "\\n")',
    
    'cat("FIRST_PREDICTION:",',
    'sprintf("%.8f", pred[1]), "\\n")',
    
    'cat("TRAIN_PREDICTION_MAE:",',
    'sprintf("%.8f", mean(abs(y_train - pred))), "\\n")'
  ),
  xgb_fixed_file
)

# 4. Execute fresh process
xgb_fixed_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c(
      "--vanilla",
      shQuote(xgb_fixed_file)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
)

# 5. Display results
cat(xgb_fixed_output, sep = "\n")

# 6. Check exit status
xgb_fixed_exit <- attr(
  xgb_fixed_output,
  "status"
)

if (is.null(xgb_fixed_exit)) {
  xgb_fixed_exit <- 0
}

cat(
  "XGB Fixed Process Exit Status:",
  xgb_fixed_exit,
  "\n"
)

# 7. Remove temporary script
unlink(xgb_fixed_file)

# =========================================
# STEP 7.8.33
# XGBOOST CROSS-PROCESS REPRODUCIBILITY
# =========================================

# 1. Project paths
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

rscript_path <- file.path(
  R.home("bin"), "Rscript.exe"
)

# 2. Create temporary script
xgb_repeat_file <- tempfile(fileext = ".R")

writeLines(
  c(
    sprintf(
      "setwd(%s)",
      deparse(normalizePath(
        test_project,
        winslash = "/",
        mustWork = TRUE
      ))
    ),
    
    'library(xgboost)',
    
    'data <- read.csv("crime_ml_features.csv")',
    'data$date <- as.Date(data$date)',
    'data <- data[order(data$date, data$unit), ]',
    
    'train <- subset(data, date <= as.Date("2024-12-01"))',
    
    'features <- c(',
    '  "unit", "year", "month_number",',
    '  "lag_1", "lag_3", "lag_12",',
    '  "rolling_mean_3", "rolling_mean_6"',
    ')',
    
    'train$unit <- factor(train$unit)',
    
    'x_train <- model.matrix(',
    '  ~ . - 1, data = train[, features]',
    ')',
    
    'y_train <- train$total_cases',
    
    'dtrain <- xgb.DMatrix(',
    '  data = x_train, label = y_train',
    ')',
    
    'params <- list(',
    '  objective = "reg:squarederror",',
    '  eval_metric = "rmse",',
    '  max_depth = 2, eta = 0.03,',
    '  subsample = 0.8,',
    '  colsample_bytree = 0.8',
    ')',
    
    'set.seed(123)',
    
    'model <- xgb.train(',
    '  params = params,',
    '  data = dtrain,',
    '  nrounds = 200, verbose = 0',
    ')',
    
    'pred <- predict(model, dtrain)',
    
    'cat("PREDICTION_SUM:",',
    'sprintf("%.8f", sum(pred)), "\\n")',
    
    'cat("FIRST_PREDICTION:",',
    'sprintf("%.8f", pred[1]), "\\n")',
    
    'cat("TRAIN_MAE:",',
    'sprintf("%.8f", mean(abs(y_train - pred))), "\\n")'
  ),
  xgb_repeat_file
)

# 3. Run in two separate processes
run_xgb_check <- function() {
  result <- suppressWarnings(
    system2(
      rscript_path,
      args = c("--vanilla", shQuote(xgb_repeat_file)),
      stdout = TRUE,
      stderr = TRUE
    )
  )
  
  exit_status <- attr(result, "status")
  if (is.null(exit_status)) exit_status <- 0
  
  list(output = result, exit_status = exit_status)
}

process_1 <- run_xgb_check()
process_2 <- run_xgb_check()

# 4. Print both results
cat("\n===== PROCESS 1 =====\n")
cat(process_1$output, sep = "\n")

cat("\n===== PROCESS 2 =====\n")
cat(process_2$output, sep = "\n")

# 5. Compare results
cat(
  "\nBoth Processes Successful:",
  process_1$exit_status == 0 &&
    process_2$exit_status == 0,
  "\n"
)

cat(
  "Numerical Output Match:",
  identical(
    process_1$output,
    process_2$output
  ),
  "\n"
)

# 6. Remove temporary script
unlink(xgb_repeat_file)



# =========================================
# STEP 7.8.34
# FULL XGBOOST PREDICTION REPRODUCIBILITY
# =========================================

# 1. Use verified project paths
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

rscript_path <- file.path(
  R.home("bin"), "Rscript.exe"
)

# 2. Create temporary files
xgb_full_script <- tempfile(fileext = ".R")
prediction_file_1 <- tempfile(fileext = ".rds")
prediction_file_2 <- tempfile(fileext = ".rds")

# 3. Prepare independent training script
training_code <- c(
  sprintf(
    "setwd(%s)",
    deparse(normalizePath(
      test_project,
      winslash = "/",
      mustWork = TRUE
    ))
  ),
  
  'library(xgboost)',
  
  'data <- read.csv("crime_ml_features.csv")',
  'data$date <- as.Date(data$date)',
  'data <- data[order(data$date, data$unit), ]',
  
  'train <- subset(data, date <= as.Date("2024-12-01"))',
  
  'features <- c(',
  '  "unit", "year", "month_number",',
  '  "lag_1", "lag_3", "lag_12",',
  '  "rolling_mean_3", "rolling_mean_6"',
  ')',
  
  'train$unit <- factor(train$unit)',
  
  'x_train <- model.matrix(',
  '  ~ . - 1, data = train[, features]',
  ')',
  
  'y_train <- train$total_cases',
  
  'dtrain <- xgb.DMatrix(',
  '  data = x_train, label = y_train',
  ')',
  
  'params <- list(',
  '  objective = "reg:squarederror",',
  '  eval_metric = "rmse",',
  '  max_depth = 2,',
  '  eta = 0.03,',
  '  subsample = 0.8,',
  '  colsample_bytree = 0.8',
  ')',
  
  'set.seed(123)',
  
  'model <- xgb.train(',
  '  params = params,',
  '  data = dtrain,',
  '  nrounds = 200,',
  '  verbose = 0',
  ')',
  
  'predictions <- predict(model, dtrain)',
  
  'saveRDS(predictions, commandArgs(trailingOnly = TRUE)[1])',
  
  'cat("PREDICTIONS_SAVED: TRUE\\n")',
  'cat("PREDICTION_COUNT:", length(predictions), "\\n")'
)

writeLines(training_code, xgb_full_script)

# 4. Helper to run a fresh process
run_prediction_test <- function(output_file) {
  
  output <- suppressWarnings(
    system2(
      command = rscript_path,
      args = c(
        "--vanilla",
        shQuote(xgb_full_script),
        shQuote(output_file)
      ),
      stdout = TRUE,
      stderr = TRUE
    )
  )
  
  status <- attr(output, "status")
  if (is.null(status)) status <- 0L
  
  list(output = output, status = status)
}

# 5. Run two independent processes
result_1 <- run_prediction_test(prediction_file_1)
result_2 <- run_prediction_test(prediction_file_2)

# 6. Verify success before reading files
both_successful <- (
  result_1$status == 0 &&
    result_2$status == 0 &&
    file.exists(prediction_file_1) &&
    file.exists(prediction_file_2)
)

cat("Both Processes Successful:", both_successful, "\n")

# 7. Compare all predictions
if (both_successful) {
  
  predictions_1 <- readRDS(prediction_file_1)
  predictions_2 <- readRDS(prediction_file_2)
  
  cat("Prediction Count 1:", length(predictions_1), "\n")
  cat("Prediction Count 2:", length(predictions_2), "\n")
  
  cat(
    "All Predictions Identical:",
    identical(predictions_1, predictions_2),
    "\n"
  )
  
  cat(
    "Maximum Absolute Difference:",
    max(abs(predictions_1 - predictions_2)),
    "\n"
  )
  
} else {
  
  cat("Process 1 Output:\n")
  cat(result_1$output, sep = "\n")
  
  cat("\nProcess 2 Output:\n")
  cat(result_2$output, sep = "\n")
}

# 8. Remove temporary files
unlink(c(
  xgb_full_script,
  prediction_file_1,
  prediction_file_2
))

# =========================================
# STEP 7.8.35.1
# INSPECT ORIGINAL HELD-OUT TEST CODE
# =========================================

# 1. Locate original script
script_path <- file.path(
  "E:/Ten Semester/IDS/Bangladesh_Crime_Research",
  "10_final_model_evaluation.R"
)

# 2. Read the code
script_lines <- readLines(
  script_path,
  warn = FALSE
)

# 3. Select test feature preparation
start_line <- 165
end_line <- min(255, length(script_lines))

line_numbers <- seq.int(
  start_line,
  end_line
)

# 4. Display with line numbers
cat(
  paste0(
    line_numbers,
    ": ",
    script_lines[line_numbers]
  ),
  sep = "\n"
)


# =========================================
# STEP 7.8.35.2
# FINAL XGBOOST HELD-OUT TEST REPRODUCTION
# =========================================

# 1. Define paths
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

rscript_path <- file.path(
  R.home("bin"), "Rscript.exe"
)

# 2. Create temporary R script
xgb_test_script <- tempfile(fileext = ".R")

writeLines(
  c(
    sprintf(
      "setwd(%s)",
      deparse(normalizePath(
        test_project,
        winslash = "/",
        mustWork = TRUE
      ))
    ),
    
    'library(xgboost)',
    
    '# Load and chronologically sort data',
    'data <- read.csv("crime_ml_features.csv")',
    'data$date <- as.Date(data$date)',
    'data <- data[order(data$date, data$unit), ]',
    
    '# Chronological split',
    'train <- subset(data, date <= as.Date("2024-12-01"))',
    
    'test <- subset(data,',
    '  date >= as.Date("2025-01-01") &',
    '  date <= as.Date("2026-06-01"))',
    
    '# Original predictor order',
    'features <- c(',
    '  "unit", "year", "month_number",',
    '  "lag_1", "lag_3", "lag_12",',
    '  "rolling_mean_3", "rolling_mean_6"',
    ')',
    
    '# Match factor levels',
    'train$unit <- factor(train$unit)',
    
    'test$unit <- factor(',
    '  test$unit,',
    '  levels = levels(train$unit)',
    ')',
    
    '# Create numeric feature matrices',
    'x_train <- model.matrix(',
    '  ~ . - 1, data = train[, features]',
    ')',
    
    'x_test <- model.matrix(',
    '  ~ . - 1, data = test[, features]',
    ')',
    
    '# Verify feature alignment',
    'stopifnot(identical(',
    '  colnames(x_train), colnames(x_test)',
    '))',
    
    '# Create DMatrix',
    'dtrain <- xgb.DMatrix(',
    '  data = x_train,',
    '  label = train$total_cases',
    ')',
    
    '# Original parameters',
    'params <- list(',
    '  objective = "reg:squarederror",',
    '  eval_metric = "rmse",',
    '  max_depth = 2,',
    '  eta = 0.03,',
    '  subsample = 0.8,',
    '  colsample_bytree = 0.8',
    ')',
    
    '# Train final model',
    'set.seed(123)',
    
    'model <- xgb.train(',
    '  params = params,',
    '  data = dtrain,',
    '  nrounds = 200,',
    '  verbose = 0',
    ')',
    
    '# Generate held-out predictions',
    'pred <- predict(model, x_test)',
    'actual <- test$total_cases',
    
    '# Calculate metrics',
    'mae <- mean(abs(actual - pred))',
    'rmse <- sqrt(mean((actual - pred)^2))',
    'wape <- 100 * sum(abs(actual - pred)) /',
    '  sum(abs(actual))',
    
    '# Display results',
    'cat("XGB_TEST_STATUS: SUCCESS\\n")',
    'cat("TRAIN_ROWS:", nrow(train), "\\n")',
    'cat("TEST_ROWS:", nrow(test), "\\n")',
    'cat("FEATURE_COLUMNS_MATCH: TRUE\\n")',
    'cat("PREDICTION_COUNT:", length(pred), "\\n")',
    
    'cat("TEST_MAE:",',
    'sprintf("%.8f", mae), "\\n")',
    
    'cat("TEST_RMSE:",',
    'sprintf("%.8f", rmse), "\\n")',
    
    'cat("TEST_WAPE:",',
    'sprintf("%.8f", wape), "\\n")'
  ),
  xgb_test_script
)

# 3. Run fresh process
xgb_test_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c(
      "--vanilla",
      shQuote(xgb_test_script)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
)

# 4. Display output
cat(xgb_test_output, sep = "\n")

# 5. Check exit status
xgb_test_exit <- attr(xgb_test_output, "status")

if (is.null(xgb_test_exit)) {
  xgb_test_exit <- 0L
}

cat(
  "XGB Test Process Exit Status:",
  xgb_test_exit,
  "\n"
)

# 6. Remove temporary script
unlink(xgb_test_script)


# =========================================
# STEP 7.8.36
# LOCATE SAVED TEST PREDICTIONS
# =========================================

# 1. Original project path
original_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research"
)

# 2. Find all CSV files recursively
all_csv_files <- list.files(
  original_project,
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

# 3. Select prediction-related files
prediction_files <- all_csv_files[
  grepl(
    "prediction|test|forecast",
    basename(all_csv_files),
    ignore.case = TRUE
  )
]

# 4. Display matching files
cat("Prediction-related CSV Files:\n")

print(
  data.frame(
    File = basename(prediction_files),
    Folder = dirname(prediction_files)
  )
)

# 5. Count matching files
cat(
  "\nMatching CSV Files:",
  length(prediction_files),
  "\n"
)


# =========================================
# PART 7 - STEP 7.8.37
# FIND SAVED INDIVIDUAL PREDICTIONS
# =========================================

# 1. Locate Results folder
results_folder <- file.path(
  original_project,
  "results"
)

# 2. Find all CSV files
result_csv_files <- list.files(
  results_folder,
  pattern = "\\.csv$",
  full.names = TRUE
)

# 3. Inspect each CSV file
for (csv_file in result_csv_files) {
  
  # Read only column names
  csv_columns <- names(
    read.csv(
      csv_file,
      nrows = 0
    )
  )
  
  cat(
    "\nFILE:",
    basename(csv_file),
    "\n"
  )
  
  cat(
    "COLUMNS:",
    paste(csv_columns, collapse = ", "),
    "\n"
  )
}

# 4. Count result files
cat(
  "\nTotal Results CSV Files:",
  length(result_csv_files),
  "\n"
)

# =========================================
# STEP 7.8.38
# CHECK ORIGINAL TEST PREDICTIONS
# =========================================

# 1. Check whether object exists
prediction_exists <- exists(
  "final_predictions",
  envir = .GlobalEnv,
  inherits = FALSE
)

cat(
  "Original Predictions Available:",
  prediction_exists,
  "\n"
)

# 2. Inspect only if available
if (prediction_exists) {
  
  cat(
    "Prediction Dimensions:",
    dim(final_predictions),
    "\n"
  )
  
  cat(
    "Prediction Columns:\n"
  )
  
  print(names(final_predictions))
  
  cat(
    "XGBoost Missing Predictions:",
    sum(is.na(final_predictions$XGB_Predicted)),
    "\n"
  )
  
  cat(
    "First 3 Prediction Records:\n"
  )
  
  print(head(
    final_predictions[
      , c("date", "unit",
          "actual", "XGB_Predicted")
    ],
    3
  ))
  
}

# =========================================
# STEP 7.8.39
# SAVE ORIGINAL XGBOOST PREDICTION REFERENCE
# =========================================

# 1. Define test project
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

# 2. Select original prediction columns
original_xgb_reference <- final_predictions[
  , c(
    "date",
    "unit",
    "actual",
    "XGB_Predicted"
  )
]

# 3. Check for duplicate unit-month records
duplicate_count <- sum(
  duplicated(
    original_xgb_reference[
      , c("date", "unit")
    ]
  )
)

cat(
  "Duplicate Unit-Month Records:",
  duplicate_count,
  "\n"
)

# 4. Check prediction count
cat(
  "Original Prediction Count:",
  nrow(original_xgb_reference),
  "\n"
)

# 5. Save reference in Test Project only
reference_path <- file.path(
  test_project,
  "results",
  "original_xgb_predictions_reference.csv"
)

# Protect existing file
stopifnot(!file.exists(reference_path))

write.csv(
  original_xgb_reference,
  reference_path,
  row.names = FALSE
)

# 6. Verify saved reference
cat(
  "Reference File Saved:",
  file.exists(reference_path),
  "\n"
)

cat(
  "Reference Rows:",
  nrow(read.csv(reference_path)),
  "\n"
)


# =========================================
# STEP 7.8.39.2
# FIX REFERENCE FILE PATH
# =========================================

# 1. Define Test Project
test_project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest"

# 2. Define reference file path
reference_path <- file.path(
  test_project,
  "results",
  "original_xgb_predictions_reference.csv"
)

# 3. Verify original predictions are available
stopifnot(
  exists("final_predictions"),
  all(c("date", "unit", "actual", "XGB_Predicted") %in%
        names(final_predictions))
)

# 4. Prepare original reference
original_xgb_reference <- final_predictions[
  , c("date", "unit", "actual", "XGB_Predicted")
]

# 5. Verify duplicate records
cat(
  "Duplicate Unit-Month Records:",
  sum(duplicated(original_xgb_reference[c("date", "unit")])),
  "\n"
)

# 6. Check number of predictions
cat(
  "Original Prediction Count:",
  nrow(original_xgb_reference),
  "\n"
)

# 7. Ensure results folder exists
stopifnot(dir.exists(dirname(reference_path)))

# 8. Prevent overwriting an existing file
if (file.exists(reference_path)) {
  cat("Reference File Already Exists: TRUE\n")
} else {
  write.csv(
    original_xgb_reference,
    reference_path,
    row.names = FALSE
  )
}

# 9. Verify saved file
cat(
  "Reference File Saved:",
  file.exists(reference_path),
  "\n"
)

cat(
  "Reference Rows:",
  nrow(read.csv(reference_path)),
  "\n"
)


# =========================================
# STEP 7.8.40
# FULL XGBOOST TEST PREDICTION VERIFICATION
# =========================================

# 1. Define test project
test_project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest"

rscript_path <- file.path(
  R.home("bin"), "Rscript.exe"
)

# 2. Reference file
reference_path <- file.path(
  test_project,
  "results",
  "original_xgb_predictions_reference.csv"
)

stopifnot(file.exists(reference_path))

# 3. Create temporary files
test_script <- tempfile(fileext = ".R")
reproduced_file <- tempfile(fileext = ".rds")

# 4. Fresh-process training code
code <- c(
  sprintf(
    "setwd(%s)",
    deparse(normalizePath(
      test_project,
      winslash = "/",
      mustWork = TRUE
    ))
  ),
  
  'library(xgboost)',
  
  'data <- read.csv("crime_ml_features.csv")',
  'data$date <- as.Date(data$date)',
  'data <- data[order(data$date, data$unit), ]',
  
  'train <- subset(data, date <= as.Date("2024-12-01"))',
  
  'test <- subset(data,',
  '  date >= as.Date("2025-01-01") &',
  '  date <= as.Date("2026-06-01"))',
  
  'features <- c(',
  '  "unit", "year", "month_number",',
  '  "lag_1", "lag_3", "lag_12",',
  '  "rolling_mean_3", "rolling_mean_6"',
  ')',
  
  'train$unit <- factor(train$unit)',
  
  'test$unit <- factor(',
  '  test$unit, levels = levels(train$unit)',
  ')',
  
  'x_train <- model.matrix(',
  '  ~ . - 1, data = train[, features]',
  ')',
  
  'x_test <- model.matrix(',
  '  ~ . - 1, data = test[, features]',
  ')',
  
  'stopifnot(identical(',
  '  colnames(x_train), colnames(x_test)',
  '))',
  
  'dtrain <- xgb.DMatrix(',
  '  data = x_train, label = train$total_cases',
  ')',
  
  'params <- list(',
  '  objective = "reg:squarederror",',
  '  eval_metric = "rmse",',
  '  max_depth = 2, eta = 0.03,',
  '  subsample = 0.8,',
  '  colsample_bytree = 0.8',
  ')',
  
  'set.seed(123)',
  
  'model <- xgb.train(',
  '  params = params,',
  '  data = dtrain,',
  '  nrounds = 200, verbose = 0',
  ')',
  
  'pred <- predict(model, x_test)',
  
  'results <- data.frame(',
  '  date = test$date,',
  '  unit = test$unit,',
  '  actual = test$total_cases,',
  '  XGB_Predicted = pred',
  ')',
  
  'saveRDS(',
  '  results,',
  '  commandArgs(trailingOnly = TRUE)[1]',
  ')',
  
  'cat("REPRODUCTION_STATUS: SUCCESS\\n")'
)

writeLines(code, test_script)

# 5. Run independent R process
process_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c(
      "--vanilla",
      shQuote(test_script),
      shQuote(reproduced_file)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
)

cat(process_output, sep = "\n")

process_status <- attr(process_output, "status")
if (is.null(process_status)) process_status <- 0L

cat("Process Exit Status:", process_status, "\n")

# 6. Compare predictions only after successful execution
if (process_status == 0 && file.exists(reproduced_file)) {
  
  original <- read.csv(reference_path)
  reproduced <- readRDS(reproduced_file)
  
  original$date <- as.Date(original$date)
  reproduced$date <- as.Date(reproduced$date)
  
  # Sort by matching keys
  original <- original[
    order(original$date, original$unit),
  ]
  
  reproduced <- reproduced[
    order(reproduced$date, reproduced$unit),
  ]
  
  rownames(original) <- NULL
  rownames(reproduced) <- NULL
  
  # Ensure every observation matches
  keys_match <- identical(
    original[c("date", "unit")],
    reproduced[c("date", "unit")]
  )
  
  cat("Date-Unit Keys Match:", keys_match, "\n")
  
  if (keys_match) {
    
    actual_match <- isTRUE(all.equal(
      original$actual,
      reproduced$actual,
      tolerance = 0
    ))
    
    differences <- abs(
      original$XGB_Predicted -
        reproduced$XGB_Predicted
    )
    
    cat("Actual Values Match:", actual_match, "\n")
    
    cat(
      "Prediction Count:",
      length(differences), "\n"
    )
    
    cat(
      "Exact Predictions Match:",
      identical(
        original$XGB_Predicted,
        as.numeric(reproduced$XGB_Predicted)
      ),
      "\n"
    )
    
    cat(
      "Maximum Absolute Difference:",
      max(differences), "\n"
    )
    
    cat(
      "Predictions Within 0.0001:",
      all(differences < 0.0001),
      "\n"
    )
  }
}

# 7. Remove temporary files
unlink(c(test_script, reproduced_file))


# =========================================
# STEP 7.8.41
# DIAGNOSE DATE-UNIT KEY MISMATCH
# =========================================

# 1. Check dimensions
cat("Original Dimensions:", dim(original), "\n")
cat("Reproduced Dimensions:", dim(reproduced), "\n")

# 2. Check column types
cat("\nOriginal Key Types:\n")
print(sapply(original[c("date", "unit")], class))

cat("\nReproduced Key Types:\n")
print(sapply(reproduced[c("date", "unit")], class))

# 3. Compare dates separately
cat(
  "\nDates Match:",
  identical(
    as.character(original$date),
    as.character(reproduced$date)
  ),
  "\n"
)

# 4. Compare units separately
cat(
  "Units Match:",
  identical(
    as.character(original$unit),
    as.character(reproduced$unit)
  ),
  "\n"
)

# 5. Compare keys as character values
original_keys <- paste(
  as.character(original$date),
  as.character(original$unit),
  sep = "|"
)

reproduced_keys <- paste(
  as.character(reproduced$date),
  as.character(reproduced$unit),
  sep = "|"
)

cat(
  "All Key Values Match:",
  identical(original_keys, reproduced_keys),
  "\n"
)

# 6. Find first mismatches
mismatch_rows <- which(
  original_keys != reproduced_keys
)

cat(
  "Mismatched Row Positions:",
  length(mismatch_rows),
  "\n"
)

if (length(mismatch_rows) > 0) {
  print(head(
    data.frame(
      Original_Key = original_keys[mismatch_rows],
      Reproduced_Key = reproduced_keys[mismatch_rows]
    ),
    5
  ))
}

# =========================================
# STEP 7.8.42
# FINAL XGBOOST PREDICTION COMPARISON
# =========================================

# 1. Verify required columns
required_columns <- c(
  "date", "unit", "actual", "XGB_Predicted"
)

stopifnot(
  all(required_columns %in% names(original)),
  all(required_columns %in% names(reproduced))
)

# 2. Verify identical date-unit keys
stopifnot(
  identical(original_keys, reproduced_keys)
)

# 3. Compare actual crime counts
actual_match <- identical(
  as.numeric(original$actual),
  as.numeric(reproduced$actual)
)

cat(
  "Actual Values Match:",
  actual_match,
  "\n"
)

# 4. Compare all 306 XGBoost predictions
prediction_difference <- abs(
  as.numeric(original$XGB_Predicted) -
    as.numeric(reproduced$XGB_Predicted)
)

cat(
  "Prediction Count:",
  length(prediction_difference),
  "\n"
)

cat(
  "Exact Predictions Match:",
  identical(
    as.numeric(original$XGB_Predicted),
    as.numeric(reproduced$XGB_Predicted)
  ),
  "\n"
)

cat(
  "Maximum Absolute Difference:",
  max(prediction_difference),
  "\n"
)

cat(
  "Mean Absolute Difference:",
  mean(prediction_difference),
  "\n"
)

# 5. Numerical tolerance check
cat(
  "Predictions Within 0.0001:",
  all(prediction_difference < 0.0001),
  "\n"
)

# 6. Number of predictions exceeding tolerance
cat(
  "Predictions Exceeding Tolerance:",
  sum(prediction_difference >= 0.0001),
  "\n"
)


# =========================================
# STEP 7.8.43
# SAVE ORIGINAL RANDOM FOREST PREDICTIONS
# =========================================

# 1. Define Test Project
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

# 2. Verify original prediction object
stopifnot(
  exists("final_predictions"),
  all(c(
    "date", "unit", "actual", "RF_Predicted"
  ) %in% names(final_predictions))
)

# 3. Prepare reference
original_rf_reference <- final_predictions[
  , c("date", "unit", "actual", "RF_Predicted")
]

# 4. Verify reference
cat(
  "RF Reference Rows:",
  nrow(original_rf_reference), "\n"
)

cat(
  "Duplicate Unit-Month Records:",
  sum(duplicated(
    original_rf_reference[c("date", "unit")]
  )),
  "\n"
)

cat(
  "Missing RF Predictions:",
  sum(is.na(original_rf_reference$RF_Predicted)),
  "\n"
)

# 5. Define reference path
rf_reference_path <- file.path(
  test_project,
  "results",
  "original_rf_predictions_reference.csv"
)

# 6. Save without overwriting
stopifnot(dir.exists(dirname(rf_reference_path)))

if (!file.exists(rf_reference_path)) {
  write.csv(
    original_rf_reference,
    rf_reference_path,
    row.names = FALSE
  )
}

# 7. Verify saved reference
cat(
  "RF Reference File Saved:",
  file.exists(rf_reference_path),
  "\n"
)

cat(
  "RF Saved Reference Rows:",
  nrow(read.csv(rf_reference_path)),
  "\n"
)


# =========================================
# STEP 7.8.44
# RANDOM FOREST TEST REPRODUCIBILITY
# =========================================

# 1. Define paths
test_project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest"
rscript_path <- file.path(R.home("bin"), "Rscript.exe")

rf_reference_path <- file.path(
  test_project,
  "results",
  "original_rf_predictions_reference.csv"
)

stopifnot(file.exists(rf_reference_path))

# 2. Create temporary files
rf_script <- tempfile(fileext = ".R")
rf_output_file <- tempfile(fileext = ".rds")

# 3. Fresh-process training code
rf_code <- c(
  sprintf(
    "setwd(%s)",
    deparse(normalizePath(
      test_project,
      winslash = "/",
      mustWork = TRUE
    ))
  ),
  
  'library(ranger)',
  
  'data <- read.csv("crime_ml_features.csv")',
  'data$date <- as.Date(data$date)',
  'data <- data[order(data$date, data$unit), ]',
  
  'train <- subset(data, date <= as.Date("2024-12-01"))',
  'test <- subset(data,',
  '  date >= as.Date("2025-01-01") &',
  '  date <= as.Date("2026-06-01"))',
  
  'features <- c(',
  '  "unit", "year", "month_number",',
  '  "lag_1", "lag_3", "lag_12",',
  '  "rolling_mean_3", "rolling_mean_6"',
  ')',
  
  'train_rf <- train[, c(features, "total_cases")]',
  'test_rf <- test[, c(features, "total_cases")]',
  
  'train_rf$unit <- factor(train_rf$unit)',
  'test_rf$unit <- factor(',
  '  test_rf$unit, levels = levels(train_rf$unit)',
  ')',
  
  'set.seed(123)',
  
  'model <- ranger(',
  '  total_cases ~ .,',
  '  data = train_rf,',
  '  num.trees = 500,',
  '  mtry = 3,',
  '  min.node.size = 5,',
  '  importance = "permutation",',
  '  respect.unordered.factors = "order"',
  ')',
  
  'pred <- predict(model, data = test_rf)$predictions',
  
  'results <- data.frame(',
  '  date = test$date,',
  '  unit = as.character(test$unit),',
  '  actual = test$total_cases,',
  '  RF_Predicted = pred',
  ')',
  
  'saveRDS(',
  '  results, commandArgs(trailingOnly = TRUE)[1]',
  ')',
  
  'cat("RF_TEST_STATUS: SUCCESS\\n")',
  'cat("TEST_ROWS:", nrow(test), "\\n")',
  'cat("TEST_MAE:", mean(abs(test$total_cases - pred)), "\\n")',
  'cat("TEST_RMSE:", sqrt(mean((test$total_cases - pred)^2)), "\\n")'
)

writeLines(rf_code, rf_script)

# 4. Execute in fresh R process
rf_process_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c(
      "--vanilla",
      shQuote(rf_script),
      shQuote(rf_output_file)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
)

cat(rf_process_output, sep = "\n")

# 5. Verify process status
rf_process_status <- attr(rf_process_output, "status")
if (is.null(rf_process_status)) rf_process_status <- 0L

cat("RF Process Exit Status:", rf_process_status, "\n")

# 6. Compare with original predictions
if (rf_process_status == 0 && file.exists(rf_output_file)) {
  
  original_rf <- read.csv(rf_reference_path)
  reproduced_rf <- readRDS(rf_output_file)
  
  original_rf$date <- as.Date(original_rf$date)
  reproduced_rf$date <- as.Date(reproduced_rf$date)
  
  original_rf <- original_rf[
    order(original_rf$date, original_rf$unit),
  ]
  
  reproduced_rf <- reproduced_rf[
    order(reproduced_rf$date, reproduced_rf$unit),
  ]
  
  rownames(original_rf) <- NULL
  rownames(reproduced_rf) <- NULL
  
  keys_match <- identical(
    paste(original_rf$date, original_rf$unit),
    paste(reproduced_rf$date, reproduced_rf$unit)
  )
  
  cat("Date-Unit Keys Match:", keys_match, "\n")
  
  if (keys_match) {
    
    differences <- abs(
      original_rf$RF_Predicted -
        reproduced_rf$RF_Predicted
    )
    
    cat(
      "Actual Values Match:",
      identical(
        as.numeric(original_rf$actual),
        as.numeric(reproduced_rf$actual)
      ),
      "\n"
    )
    
    cat("Prediction Count:", length(differences), "\n")
    cat("Maximum Prediction Difference:", max(differences), "\n")
    cat("Mean Prediction Difference:", mean(differences), "\n")
    
    cat(
      "Predictions Within 0.0001:",
      all(differences < 0.0001),
      "\n"
    )
  }
}

# 7. Remove temporary files
unlink(c(rf_script, rf_output_file))

# =========================================
# STEP 7.8.45
# LOCATE ORIGINAL SARIMA TRAINING CODE
# =========================================

# 1. Define original project
original_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research"
)

# 2. Find SARIMA-related code
sarima_terms <- paste(
  c(
    "auto.arima",
    "Arima\\(",
    "forecast\\(",
    "sarima",
    "frequency"
  ),
  collapse = "|"
)

# 3. Search research scripts
scripts <- list.files(
  original_project,
  pattern = "\\.R$",
  full.names = TRUE
)

for (script in scripts) {
  
  lines <- readLines(script, warn = FALSE)
  
  matches <- grep(
    sarima_terms,
    lines,
    ignore.case = TRUE
  )
  
  if (length(matches) > 0) {
    
    cat(
      "\nFILE:",
      basename(script),
      "\n"
    )
    
    for (i in matches) {
      cat(i, ":", lines[i], "\n")
    }
  }
}


# =========================================
# STEP 7.8.46
# INSPECT FINAL SARIMA FORECASTING CODE
# =========================================

# 1. Original research project
original_project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research"

# 2. Read final evaluation script
sarima_code <- readLines(
  file.path(
    original_project,
    "10_final_model_evaluation.R"
  ),
  warn = FALSE
)

# 3. Select SARIMA section
line_numbers <- seq.int(
  349,
  min(505, length(sarima_code))
)

# 4. Display with line numbers
cat(
  paste0(
    line_numbers,
    ": ",
    sarima_code[line_numbers]
  ),
  sep = "\n"
)

# =========================================
# STEP 7.8.46
# INSPECT FINAL SARIMA FORECASTING CODE
# =========================================

# 1. Original research project
original_project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research"

# 2. Read final evaluation script
sarima_code <- readLines(
  file.path(
    original_project,
    "10_final_model_evaluation.R"
  ),
  warn = FALSE
)

# 3. Select SARIMA section
line_numbers <- seq.int(
  349,
  min(505, length(sarima_code))
)

# 4. Display with line numbers
cat(
  paste0(
    line_numbers,
    ": ",
    sarima_code[line_numbers]
  ),
  sep = "\n"
)

# =========================================
# STEP 7.8.47
# SARIMA FRESH-SESSION REPRODUCIBILITY
# =========================================

# 1. Define project paths
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

rscript_path <- file.path(
  R.home("bin"),
  "Rscript.exe"
)

# 2. Create temporary files
sarima_script <- tempfile(fileext = ".R")
sarima_output_file <- tempfile(fileext = ".rds")

# 3. Prepare standalone SARIMA code
sarima_fresh_code <- c(
  
  sprintf(
    "setwd(%s)",
    deparse(normalizePath(
      test_project,
      winslash = "/",
      mustWork = TRUE
    ))
  ),
  
  'library(forecast)',
  
  '# Load cleaned monthly dataset',
  'data <- read.csv("crime_data_cleaned.csv")',
  'data$date <- as.Date(data$date)',
  
  '# Original sorting',
  'data <- data[order(data$unit, data$date), ]',
  
  'units <- sort(unique(data$unit))',
  'results <- data.frame()',
  
  '# Model each police unit separately',
  'for (current_unit in units) {',
  
  '  unit_data <- subset(data, unit == current_unit)',
  
  '  train <- subset(unit_data,',
  '    date <= as.Date("2024-12-01"))',
  
  '  test <- subset(unit_data,',
  '    date >= as.Date("2025-01-01") &',
  '    date <= as.Date("2026-06-01"))',
  
  '  unit_ts <- ts(',
  '    train$total_cases,',
  '    start = c(2019, 1),',
  '    frequency = 12',
  '  )',
  
  '  model <- auto.arima(',
  '    unit_ts,',
  '    seasonal = TRUE,',
  '    stepwise = FALSE,',
  '    approximation = FALSE',
  '  )',
  
  '  history_values <- as.numeric(unit_ts)',
  '  predictions <- numeric(nrow(test))',
  
  '  for (i in seq_len(nrow(test))) {',
  
  '    current_ts <- ts(',
  '      history_values,',
  '      start = c(2019, 1),',
  '      frequency = 12',
  '    )',
  
  '    updated_model <- Arima(',
  '      current_ts,',
  '      model = model',
  '    )',
  
  '    predictions[i] <- as.numeric(',
  '      forecast(updated_model, h = 1)$mean[1]',
  '    )',
  
  '    history_values <- c(',
  '      history_values,',
  '      test$total_cases[i]',
  '    )',
  '  }',
  
  '  unit_results <- data.frame(',
  '    unit = current_unit,',
  '    date = test$date,',
  '    actual = test$total_cases,',
  '    predicted = predictions',
  '  )',
  
  '  results <- rbind(results, unit_results)',
  
  '}',
  
  '# Calculate final metrics',
  'errors <- results$actual - results$predicted',
  
  'mae <- mean(abs(errors))',
  'rmse <- sqrt(mean(errors^2))',
  'wape <- 100 * sum(abs(errors)) /',
  '  sum(abs(results$actual))',
  
  '# Save temporary results',
  'saveRDS(',
  '  results,',
  '  commandArgs(trailingOnly = TRUE)[1]',
  ')',
  
  '# Display verification results',
  'cat("SARIMA_REPRO_STATUS: SUCCESS\\n")',
  'cat("TEST_ROWS:", nrow(results), "\\n")',
  'cat("POLICE_UNITS:", length(unique(results$unit)), "\\n")',
  
  'cat("TEST_MAE:", sprintf("%.8f", mae), "\\n")',
  'cat("TEST_RMSE:", sprintf("%.8f", rmse), "\\n")',
  'cat("TEST_WAPE:", sprintf("%.8f", wape), "\\n")'
)

writeLines(sarima_fresh_code, sarima_script)

# 4. Execute in independent R process
sarima_process_output <- suppressWarnings(
  system2(
    command = rscript_path,
    args = c(
      "--vanilla",
      shQuote(sarima_script),
      shQuote(sarima_output_file)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
)

# 5. Display output
cat(sarima_process_output, sep = "\n")

# 6. Check process status
sarima_process_status <- attr(
  sarima_process_output,
  "status"
)

if (is.null(sarima_process_status)) {
  sarima_process_status <- 0L
}

cat(
  "SARIMA Process Exit Status:",
  sarima_process_status,
  "\n"
)

# 7. Verify saved results if successful
if (
  sarima_process_status == 0 &&
  file.exists(sarima_output_file)
) {
  
  sarima_reproduced <- readRDS(sarima_output_file)
  
  cat(
    "Saved Prediction Rows:",
    nrow(sarima_reproduced),
    "\n"
  )
  
  cat(
    "Missing Predictions:",
    sum(is.na(sarima_reproduced$predicted)),
    "\n"
  )
}

# 8. Remove temporary files
unlink(c(sarima_script, sarima_output_file))


# =========================================
# STEP 7.8.48
# SARIMA PREDICTION-LEVEL REPRODUCIBILITY
# =========================================

# 1. Confirm both datasets exist
stopifnot(
  exists("sarima_test_results"),
  exists("sarima_reproduced")
)

# 2. Select necessary columns
sarima_original <- sarima_test_results[
  , c("unit", "date", "actual", "predicted")
]

sarima_new <- sarima_reproduced[
  , c("unit", "date", "actual", "predicted")
]

# 3. Standardize dates and unit names
sarima_original$date <- as.Date(sarima_original$date)
sarima_new$date <- as.Date(sarima_new$date)

sarima_original$unit <- as.character(sarima_original$unit)
sarima_new$unit <- as.character(sarima_new$unit)

# 4. Sort both by date and unit
sarima_original <- sarima_original[
  order(sarima_original$date, sarima_original$unit),
]

sarima_new <- sarima_new[
  order(sarima_new$date, sarima_new$unit),
]

rownames(sarima_original) <- NULL
rownames(sarima_new) <- NULL

# 5. Verify matching observations
keys_match <- identical(
  sarima_original[c("date", "unit")],
  sarima_new[c("date", "unit")]
)

cat("Date-Unit Keys Match:", keys_match, "\n")

# 6. Compare predictions only if keys match
if (keys_match) {
  
  actual_match <- identical(
    as.numeric(sarima_original$actual),
    as.numeric(sarima_new$actual)
  )
  
  differences <- abs(
    sarima_original$predicted -
      sarima_new$predicted
  )
  
  cat("Actual Values Match:", actual_match, "\n")
  cat("Prediction Count:", length(differences), "\n")
  
  cat(
    "Exact Predictions Match:",
    identical(
      sarima_original$predicted,
      sarima_new$predicted
    ),
    "\n"
  )
  
  cat(
    "Maximum Absolute Difference:",
    max(differences),
    "\n"
  )
  
  cat(
    "Mean Absolute Difference:",
    mean(differences),
    "\n"
  )
  
  cat(
    "Predictions Within 0.0001:",
    all(differences < 0.0001),
    "\n"
  )
  
  cat(
    "Predictions Exceeding Tolerance:",
    sum(differences >= 0.0001),
    "\n"
  )
}


# =========================================
# STEP 7.8.49
# FINAL PIPELINE SAFETY AUDIT
# =========================================

# 1. Locate master runner
runner_path <- file.path(
  "E:/Ten Semester/IDS/Bangladesh_Crime_Research",
  "run_all.R"
)

# 2. Read runner
runner_code <- readLines(
  runner_path,
  warn = FALSE
)

# 3. Check script size
cat(
  "Runner Total Lines:",
  length(runner_code),
  "\n"
)


# =========================================
# STEP 7.8.49.2
# FIX FINAL PIPELINE SAFETY AUDIT
# =========================================

# 1. Define original project folder
original_project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research"

# 2. Locate run_all.R
runner_path <- file.path(
  original_project,
  "run_all.R"
)

# 3. Verify file exists
cat(
  "Runner File Exists:",
  file.exists(runner_path),
  "\n"
)

stopifnot(file.exists(runner_path))

# 4. Read all lines
runner_code <- readLines(
  runner_path,
  warn = FALSE
)

# 5. Count lines
cat(
  "Runner Total Lines:",
  length(runner_code),
  "\n"
)

# 6. Find execution-related commands
execution_lines <- grep(
  "source\\(|system2\\(|setwd\\(|unlink\\(|file.copy\\(|write.csv\\(|saveRDS\\(",
  runner_code
)

# 7. Display matching lines
cat("\nExecution-Related Commands:\n")

if (length(execution_lines) > 0) {
  
  cat(
    paste0(
      execution_lines,
      ": ",
      runner_code[execution_lines]
    ),
    sep = "\n"
  )
  
} else {
  
  cat("No matching execution commands found.\n")
  
}

# =========================================
# STEP 7.8.50
# PREPARE CLEAN RESEARCH PIPELINE
# =========================================

# 1. Define test project
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

# 2. Define research scripts
pipeline_scripts <- c(
  "02_exploratory_data_analysis.R",
  "03_feature_engineering.R",
  "04_train_test_split.R",
  "05_random_forest.R",
  "06_xgboost.R",
  "07_sarima.R",
  "08_model_comparison.R",
  "09_time_series_cross_validation.R",
  "10_final_model_evaluation.R",
  "11_final_results_analysis.R",
  "12_explainable_ai.R"
)

# 3. Check script availability
script_check <- data.frame(
  Script = pipeline_scripts,
  Exists = file.exists(
    file.path(test_project, pipeline_scripts)
  )
)

print(script_check)

# 4. Check all scripts
cat(
  "All Pipeline Scripts Available:",
  all(script_check$Exists),
  "\n"
)

# 5. Check required datasets
required_datasets <- c(
  "crime_data.csv",
  "crime_data_cleaned.csv",
  "crime_ml_features.csv"
)

dataset_check <- data.frame(
  Dataset = required_datasets,
  Exists = file.exists(
    file.path(test_project, required_datasets)
  )
)

print(dataset_check)

cat(
  "All Required Datasets Available:",
  all(dataset_check$Exists),
  "\n"
)

# 6. Check output directories
cat(
  "Results Folder Available:",
  dir.exists(file.path(test_project, "results")),
  "\n"
)

cat(
  "Figures Folder Available:",
  dir.exists(file.path(test_project, "figures")),
  "\n"
)


# =========================================
# STEP 7.8.51
# RESEARCH SCRIPT SAFETY AUDIT
# =========================================

# 1. Define Test Project
test_project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest"

# 2. Find research scripts 02 to 12
scripts <- list.files(
  test_project,
  pattern = "^(0[2-9]|1[0-2])_.*\\.R$",
  full.names = TRUE
)

# 3. Define commands to inspect
risk_pattern <- paste(
  c(
    "setwd\\(",
    "source\\(",
    "file.copy\\(",
    "unlink\\(",
    "file.remove\\(",
    "write.csv\\(",
    "saveRDS\\(",
    "ggsave\\(",
    "E:/",
    "C:/",
    "rm\\("
  ),
  collapse = "|"
)

# 4. Inspect scripts
for (file in scripts) {
  
  lines <- readLines(file, warn = FALSE)
  
  matches <- grep(
    risk_pattern,
    lines,
    ignore.case = TRUE
  )
  
  cat("\nFILE:", basename(file), "\n")
  
  if (length(matches) > 0) {
    cat(
      paste0(
        matches, ": ", lines[matches]
      ),
      sep = "\n"
    )
    cat("\n")
  } else {
    cat("No matching commands.\n")
  }
}

# 5. Audit completion
cat("\nSAFETY_AUDIT_COMPLETED: TRUE\n")
cat("SCRIPTS_INSPECTED:", length(scripts), "\n")

# =========================================
# STEP 7.8.52
# VERIFY RESEARCH OUTPUT DESTINATIONS
# =========================================

# 1. Define Test Project
test_project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest"

# 2. Find research scripts
scripts <- list.files(
  test_project,
  pattern = "^(0[2-9]|1[0-2])_.*\\.R$",
  full.names = TRUE
)

# 3. Find file-writing commands
write_pattern <- paste(
  c(
    "write.csv\\(",
    "write.table\\(",
    "ggsave\\(",
    "saveRDS\\("
  ),
  collapse = "|"
)

# 4. Display surrounding code
for (script in scripts) {
  
  lines <- readLines(script, warn = FALSE)
  
  matches <- grep(
    write_pattern,
    lines,
    ignore.case = TRUE
  )
  
  if (length(matches) > 0) {
    
    cat(
      "\n==========",
      basename(script),
      "==========\n"
    )
    
    for (i in matches) {
      
      start <- max(1, i - 2)
      end <- min(length(lines), i + 8)
      
      cat(
        paste0(
          seq.int(start, end),
          ": ",
          lines[start:end]
        ),
        sep = "\n"
      )
      
      cat("\n\n")
    }
  }
}

cat("\nOUTPUT_PATH_INSPECTION_COMPLETED: TRUE\n")


# =========================================
# STEP 7.8.53
# CREATE CLEAN RESEARCH PIPELINE RUNNER
# =========================================

# 1. Define test project
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

# 2. Define new runner file
clean_runner_path <- file.path(
  test_project,
  "run_pipeline_clean.R"
)

# 3. Prevent accidental overwrite
stopifnot(!file.exists(clean_runner_path))

# 4. Research execution order
pipeline_scripts <- c(
  "02_exploratory_data_analysis.R",
  "03_feature_engineering.R",
  "04_train_test_split.R",
  "05_random_forest.R",
  "06_xgboost.R",
  "07_sarima.R",
  "08_model_comparison.R",
  "09_time_series_cross_validation.R",
  "10_final_model_evaluation.R",
  "11_final_results_analysis.R",
  "12_explainable_ai.R"
)

# 5. Build runner contents
runner_lines <- c(
  "# CLEAN RESEARCH PIPELINE",
  "# Test-project execution only",
  "",
  sprintf(
    "project_dir <- %s",
    deparse(normalizePath(
      test_project,
      winslash = "/",
      mustWork = TRUE
    ))
  ),
  "",
  "setwd(project_dir)",
  "",
  "cat('PIPELINE_DIRECTORY:', getwd(), '\\n')",
  "",
  "pipeline_scripts <- c(",
  paste0(
    "  ",
    dQuote(pipeline_scripts),
    ifelse(
      seq_along(pipeline_scripts) <
        length(pipeline_scripts),
      ",",
      ""
    )
  ),
  ")",
  "",
  "stopifnot(all(file.exists(pipeline_scripts)))",
  "",
  "for (script_name in pipeline_scripts) {",
  "  cat('STARTING:', script_name, '\\n')",
  "  source(script_name, local = .GlobalEnv)",
  "  cat('COMPLETED:', script_name, '\\n')",
  "}",
  "",
  "cat('PIPELINE_STATUS: SUCCESS\\n')"
)

# 6. Write new runner
writeLines(
  runner_lines,
  clean_runner_path
)

# 7. Verify runner exists
cat(
  "Clean Runner Created:",
  file.exists(clean_runner_path),
  "\n"
)

# 8. Verify R syntax
parse_result <- tryCatch(
  {
    parse(file = clean_runner_path)
    TRUE
  },
  error = function(e) {
    cat(
      "Parse Error:",
      conditionMessage(e),
      "\n"
    )
    FALSE
  }
)

cat(
  "Clean Runner Syntax Valid:",
  parse_result,
  "\n"
)

# 9. Display runner location
cat(
  "Runner Location:",
  clean_runner_path,
  "\n"
)


# =========================================
# STEP 7.8.53.2
# FIX CLEAN PIPELINE RUNNER SYNTAX
# =========================================

# 1. Define exact runner location
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

clean_runner_path <- file.path(
  test_project,
  "run_pipeline_clean.R"
)

stopifnot(file.exists(clean_runner_path))

# 2. Read existing runner
runner_lines <- readLines(
  clean_runner_path,
  warn = FALSE
)

# 3. Replace curly quotes with normal quotes
runner_lines <- gsub(
  "\u201c|\u201d",
  "\"",
  runner_lines
)

# 4. Validate corrected code BEFORE saving
corrected_parse <- tryCatch(
  {
    parse(text = runner_lines)
    TRUE
  },
  error = function(e) {
    cat("Parse Error:", conditionMessage(e), "\n")
    FALSE
  }
)

cat(
  "Corrected Syntax Valid:",
  corrected_parse,
  "\n"
)

# 5. Update only the test runner if valid
if (corrected_parse) {
  
  writeLines(
    runner_lines,
    clean_runner_path
  )
  
  cat(
    "Runner Updated: TRUE\n"
  )
  
  cat(
    "Final Syntax Valid:",
    !inherits(
      try(parse(file = clean_runner_path),
          silent = TRUE),
      "try-error"
    ),
    "\n"
  )
  
} else {
  cat("Runner Updated: FALSE\n")
}


# =========================================
# STEP 7.8.54
# CLEAN PIPELINE PRE-EXECUTION CHECK
# =========================================

# 1. Define paths
original_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research"
)

test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

runner_path <- file.path(
  test_project,
  "run_pipeline_clean.R"
)

# 2. Verify runner exists and parses
cat(
  "Runner Exists:",
  file.exists(runner_path),
  "\n"
)

cat(
  "Runner Syntax Valid:",
  !inherits(
    try(parse(file = runner_path), silent = TRUE),
    "try-error"
  ),
  "\n"
)

# 3. Read runner without executing it
runner_lines <- readLines(
  runner_path,
  warn = FALSE
)

# 4. Inspect execution commands
cat("\nExecution Commands:\n")

execution_matches <- grep(
  "setwd\\(|source\\(|pipeline_scripts|project_dir",
  runner_lines
)

cat(
  paste0(
    execution_matches,
    ": ",
    runner_lines[execution_matches]
  ),
  sep = "\n"
)

# 5. Verify project isolation
cat(
  "\nOriginal and Test Paths Different:",
  !identical(
    normalizePath(original_project),
    normalizePath(test_project)
  ),
  "\n"
)

# 6. Verify required project resources
cat(
  "Test Feature Dataset Exists:",
  file.exists(file.path(
    test_project, "crime_ml_features.csv"
  )),
  "\n"
)

cat(
  "Test Cleaned Dataset Exists:",
  file.exists(file.path(
    test_project, "crime_data_cleaned.csv"
  )),
  "\n"
)

# 7. Confirm no runner in original project
cat(
  "Clean Runner Located In Test Project:",
  identical(
    normalizePath(dirname(runner_path)),
    normalizePath(test_project)
  ),
  "\n"
)


# =========================================
# STEP 7.8.55
# VERIFY CLEAN PIPELINE SCRIPT ORDER
# =========================================

# 1. Read runner without executing it
runner_expr <- parse(file = runner_path)

# 2. Locate script-list assignment
script_assignments <- Filter(
  function(expr) {
    is.call(expr) &&
      identical(expr[[1]], as.name("<-")) &&
      identical(expr[[2]], as.name("pipeline_scripts"))
  },
  as.list(runner_expr)
)

stopifnot(length(script_assignments) == 1)

# 3. Extract configured script list
configured_scripts <- eval(
  script_assignments[[1]][[3]],
  envir = new.env(parent = baseenv())
)

# 4. Define expected order
expected_scripts <- c(
  "02_exploratory_data_analysis.R",
  "03_feature_engineering.R",
  "04_train_test_split.R",
  "05_random_forest.R",
  "06_xgboost.R",
  "07_sarima.R",
  "08_model_comparison.R",
  "09_time_series_cross_validation.R",
  "10_final_model_evaluation.R",
  "11_final_results_analysis.R",
  "12_explainable_ai.R"
)

# 5. Verify configuration
cat(
  "Configured Script Count:",
  length(configured_scripts),
  "\n"
)

cat(
  "Script Order Correct:",
  identical(configured_scripts, expected_scripts),
  "\n"
)

cat(
  "All Scripts Exist:",
  all(file.exists(file.path(test_project, configured_scripts))),
  "\n"
)

cat(
  "Audit Script Excluded:",
  !("13_research_results.R" %in% configured_scripts),
  "\n"
)

cat(
  "No Duplicate Scripts:",
  !anyDuplicated(configured_scripts),
  "\n"
)



# =========================================
# STEP 7.8.56
# BACKUP TEST RESULTS BEFORE FULL PIPELINE
# =========================================

# 1. Define test project
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

# 2. Create a backup folder
backup_folder <- file.path(
  test_project,
  "pre_full_run_backup"
)

# 3. Prevent overwriting an existing backup
stopifnot(!file.exists(backup_folder))

dir.create(backup_folder)

# 4. Define folders to back up
folders_to_backup <- c(
  "results",
  "figures"
)

# 5. Copy both folders
backup_status <- file.copy(
  from = file.path(test_project, folders_to_backup),
  to = backup_folder,
  recursive = TRUE
)

# 6. Display results
print(data.frame(
  Folder = folders_to_backup,
  Backup_Success = backup_status
))

cat(
  "All Folders Backed Up:",
  all(backup_status),
  "\n"
)

# 7. Count original and backup files
for (folder_name in folders_to_backup) {
  
  original_files <- list.files(
    file.path(test_project, folder_name),
    recursive = TRUE
  )
  
  backup_files <- list.files(
    file.path(backup_folder, folder_name),
    recursive = TRUE
  )
  
  cat(
    folder_name,
    "- Original Files:", length(original_files),
    "| Backup Files:", length(backup_files),
    "\n"
  )
}


# =========================================
# STEP 7.8.57
# VERIFY BACKUP INTEGRITY USING MD5
# =========================================

# 1. Define paths independently
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

backup_folder <- file.path(
  test_project,
  "pre_full_run_backup"
)

folders_to_check <- c("results", "figures")

# 2. Verify each folder
for (folder_name in folders_to_check) {

  original_dir <- file.path(
    test_project,
    folder_name
  )

  backup_dir <- file.path(
    backup_folder,
    folder_name
  )

  stopifnot(
    dir.exists(original_dir),
    dir.exists(backup_dir)
  )

  # Relative file names
  original_files <- list.files(
    original_dir,
    recursive = TRUE,
    all.files = TRUE,
    no.. = TRUE
  )

  backup_files <- list.files(
    backup_dir,
    recursive = TRUE,
    all.files = TRUE,
    no.. = TRUE
  )

  # Check identical file inventory
  inventory_match <- setequal(
    original_files,
    backup_files
  )

  # Calculate MD5 checksums
  original_hashes <- tools::md5sum(
    file.path(original_dir, original_files)
  )

  backup_hashes <- tools::md5sum(
    file.path(backup_dir, original_files)
  )

  hash_matches <- (
    unname(original_hashes) ==
    unname(backup_hashes)
  )

  all_hashes_match <- all(
    !is.na(hash_matches) & hash_matches
  )

  # Display results
  cat("\nFOLDER:", folder_name, "\n")

  cat(
    "File Inventory Match:",
    inventory_match, "\n"
  )

  cat(
    "Matching File Hashes:",
    sum(hash_matches, na.rm = TRUE),
    "out of", length(original_files),
    "\n"
  )

  cat(
    "All File Hashes Match:",
    all_hashes_match,
    "\n"
  )

  cat(
    "Backup Integrity Verified:",
    inventory_match && all_hashes_match,
    "\n"
  )
}


# =========================================
# STEP 7.8.58
# FRESH-SESSION FULL PIPELINE EXECUTION
# =========================================

# 1. Define paths
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

runner_path <- file.path(
  test_project,
  "run_pipeline_clean.R"
)

rscript_path <- file.path(
  R.home("bin"),
  "Rscript.exe"
)

# 2. Verify runner
stopifnot(
  file.exists(runner_path),
  file.exists(rscript_path)
)

# 3. Save execution log in Test Project
pipeline_log <- file.path(
  test_project,
  "pipeline_execution_log.txt"
)

# Prevent accidental log overwrite
stopifnot(!file.exists(pipeline_log))

# 4. Execute in a fresh R process
pipeline_exit <- system2(
  command = rscript_path,
  args = c(
    "--vanilla",
    shQuote(runner_path)
  ),
  stdout = pipeline_log,
  stderr = pipeline_log
)

# 5. Report execution status
cat(
  "Pipeline Process Exit Status:",
  pipeline_exit,
  "\n"
)

# 6. Verify log exists
cat(
  "Execution Log Saved:",
  file.exists(pipeline_log),
  "\n"
)

# 7. Display recent log entries
if (file.exists(pipeline_log)) {
  
  log_lines <- readLines(
    pipeline_log,
    warn = FALSE
  )
  
  cat(
    "\n===== LAST 30 LOG LINES =====\n"
  )
  
  cat(
    tail(log_lines, 30),
    sep = "\n"
  )
  
  cat(
    "\n\nPipeline Success Marker:",
    any(grepl(
      "PIPELINE_STATUS: SUCCESS",
      log_lines,
      fixed = TRUE
    )),
    "\n"
  )
}

# =========================================
# STEP 7.8.59
# VERIFY COMPLETE PIPELINE EXECUTION
# =========================================

# 1. Locate execution log
pipeline_log <- file.path(
  "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest",
  "pipeline_execution_log.txt"
)

stopifnot(file.exists(pipeline_log))

# 2. Read log
log_lines <- readLines(
  pipeline_log,
  warn = FALSE
)

# 3. Extract script completion markers
started <- grep(
  "^STARTING:",
  log_lines,
  value = TRUE
)

completed <- grep(
  "^COMPLETED:",
  log_lines,
  value = TRUE
)

# 4. Display counts
cat("Scripts Started:", length(started), "\n")
cat("Scripts Completed:", length(completed), "\n")

# 5. Verify execution order and completeness
started_names <- sub("^STARTING: ", "", started)
completed_names <- sub("^COMPLETED: ", "", completed)

expected_scripts <- c(
  "02_exploratory_data_analysis.R",
  "03_feature_engineering.R",
  "04_train_test_split.R",
  "05_random_forest.R",
  "06_xgboost.R",
  "07_sarima.R",
  "08_model_comparison.R",
  "09_time_series_cross_validation.R",
  "10_final_model_evaluation.R",
  "11_final_results_analysis.R",
  "12_explainable_ai.R"
)

cat(
  "All 11 Scripts Completed:",
  identical(completed_names, expected_scripts),
  "\n"
)

cat(
  "Execution Order Correct:",
  identical(started_names, expected_scripts),
  "\n"
)

cat(
  "Pipeline Success Marker:",
  any(log_lines == "PIPELINE_STATUS: SUCCESS"),
  "\n"
)

# 6. Check for common runtime errors
error_lines <- grep(
  "^Error( in|:)|Execution halted",
  log_lines,
  value = TRUE
)

cat("Detected Error Lines:", length(error_lines), "\n")

if (length(error_lines) > 0) {
  print(error_lines)
}

# =========================================
# STEP 7.8.59.2
# FIX PIPELINE LOG COMPARISON
# =========================================

# 1. Read log independently
pipeline_log <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest/",
  "pipeline_execution_log.txt"
)

log_lines <- readLines(
  pipeline_log,
  warn = FALSE
)

# 2. Extract STARTING and COMPLETED lines
started <- grep(
  "^STARTING:",
  log_lines,
  value = TRUE
)

completed <- grep(
  "^COMPLETED:",
  log_lines,
  value = TRUE
)

# 3. Remove prefixes and extra spaces
started_names <- trimws(
  sub("^STARTING:\\s*", "", started)
)

completed_names <- trimws(
  sub("^COMPLETED:\\s*", "", completed)
)

# 4. Define correct script order
expected_scripts <- c(
  "02_exploratory_data_analysis.R",
  "03_feature_engineering.R",
  "04_train_test_split.R",
  "05_random_forest.R",
  "06_xgboost.R",
  "07_sarima.R",
  "08_model_comparison.R",
  "09_time_series_cross_validation.R",
  "10_final_model_evaluation.R",
  "11_final_results_analysis.R",
  "12_explainable_ai.R"
)

# 5. Compare corrected script names
cat(
  "Scripts Started:",
  length(started_names), "\n"
)

cat(
  "Scripts Completed:",
  length(completed_names), "\n"
)

cat(
  "Starting Order Correct:",
  identical(started_names, expected_scripts),
  "\n"
)

cat(
  "Completion Order Correct:",
  identical(completed_names, expected_scripts),
  "\n"
)

cat(
  "Started and Completed Match:",
  identical(started_names, completed_names),
  "\n"
)

cat(
  "Pipeline Success Marker:",
  any(grepl(
    "^PIPELINE_STATUS:\\s*SUCCESS\\s*$",
    log_lines
  )),
  "\n"
)

# 6. Show differences if any
if (!identical(started_names, expected_scripts)) {
  print(data.frame(
    Expected = expected_scripts,
    Actual = started_names
  ))
}


# =========================================
# STEP 7.8.60
# ORIGINAL VS FRESH-RUN RESULTS COMPARISON
# =========================================

# 1. Define project locations
original_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research"
)

test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

# 2. Locate results folders
original_results <- file.path(
  original_project, "results"
)

test_results <- file.path(
  test_project, "results"
)

# 3. Find original research CSV files
csv_files <- list.files(
  original_results,
  pattern = "\\.csv$"
)

# 4. Compare each file
comparison <- data.frame()

for (file_name in csv_files) {
  
  original_path <- file.path(
    original_results, file_name
  )
  
  reproduced_path <- file.path(
    test_results, file_name
  )
  
  if (!file.exists(reproduced_path)) {
    
    comparison <- rbind(
      comparison,
      data.frame(
        File = file_name,
        Exists = FALSE,
        Dimensions_Match = FALSE,
        Values_Match = FALSE,
        Hash_Match = FALSE
      )
    )
    
    next
  }
  
  original_data <- read.csv(original_path)
  reproduced_data <- read.csv(reproduced_path)
  
  dimensions_match <- identical(
    dim(original_data),
    dim(reproduced_data)
  )
  
  values_match <- isTRUE(
    all.equal(
      original_data,
      reproduced_data,
      check.attributes = TRUE
    )
  )
  
  hash_match <- identical(
    unname(tools::md5sum(original_path)),
    unname(tools::md5sum(reproduced_path))
  )
  
  comparison <- rbind(
    comparison,
    data.frame(
      File = file_name,
      Exists = TRUE,
      Dimensions_Match = dimensions_match,
      Values_Match = values_match,
      Hash_Match = hash_match
    )
  )
}

# 5. Display detailed comparison
print(comparison, row.names = FALSE)

# 6. Display summary
cat(
  "\nResearch CSV Files Compared:",
  nrow(comparison), "\n"
)

cat(
  "All Files Exist:",
  all(comparison$Exists), "\n"
)

cat(
  "All Dimensions Match:",
  all(comparison$Dimensions_Match), "\n"
)

cat(
  "All Values Match:",
  all(comparison$Values_Match), "\n"
)

cat(
  "All MD5 Hashes Match:",
  all(comparison$Hash_Match), "\n"
)


# =========================================
# STEP 7.8.61
# RESEARCH FIGURE REPRODUCIBILITY
# =========================================

# 1. Define figure directories
original_figures <- file.path(
  "E:/Ten Semester/IDS/Bangladesh_Crime_Research",
  "figures"
)

test_figures <- file.path(
  "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest",
  "figures"
)

# 2. List figure files
original_files <- list.files(
  original_figures,
  pattern = "\\.png$"
)

test_files <- list.files(
  test_figures,
  pattern = "\\.png$"
)

# 3. Compare inventories
cat(
  "Original Figure Count:",
  length(original_files), "\n"
)

cat(
  "Fresh-Run Figure Count:",
  length(test_files), "\n"
)

cat(
  "Figure Inventory Match:",
  setequal(original_files, test_files),
  "\n"
)

# 4. Compare checksums
common_files <- intersect(
  original_files,
  test_files
)

original_hashes <- tools::md5sum(
  file.path(original_figures, common_files)
)

test_hashes <- tools::md5sum(
  file.path(test_figures, common_files)
)

hash_match <- (
  unname(original_hashes) ==
    unname(test_hashes)
)

# 5. Display summary
cat(
  "Matching Figure Hashes:",
  sum(hash_match, na.rm = TRUE),
  "out of", length(common_files),
  "\n"
)

cat(
  "All Figure Hashes Match:",
  all(!is.na(hash_match) & hash_match),
  "\n"
)

# 6. Show mismatched figure names
cat("\nFigures With Different Hashes:\n")

print(
  common_files[
    is.na(hash_match) | !hash_match
  ]
)


# =========================================
# STEP 7.8.62
# SAVE FINAL REPRODUCIBILITY AUDIT SUMMARY
# =========================================

# 1. Define Test Project
test_project <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_ReproTest"
)

# 2. Create audit summary
audit_summary <- data.frame(
  Verification = c(
    "Pipeline Scripts Completed",
    "Research CSV Files Matched",
    "Research Figures Matched",
    "Random Forest Test Reproduced",
    "XGBoost Test Reproduced",
    "SARIMA Test Reproduced",
    "Original Project Unmodified"
  ),
  Result = c(
    "11/11",
    "12/12",
    "16/16",
    "TRUE",
    "TRUE",
    "TRUE",
    "NOT_INDEPENDENTLY_VERIFIED"
  ),
  stringsAsFactors = FALSE
)

# 3. Define output file
audit_file <- file.path(
  test_project,
  "results",
  "reproducibility_audit_summary.csv"
)

# 4. Prevent accidental overwrite
stopifnot(!file.exists(audit_file))

# 5. Save audit summary
write.csv(
  audit_summary,
  audit_file,
  row.names = FALSE
)

# 6. Verify saved file
cat(
  "Audit Report Saved:",
  file.exists(audit_file),
  "\n"
)

cat(
  "Audit Report Rows:",
  nrow(read.csv(audit_file)),
  "\n"
)

# 7. Display summary
print(audit_summary, row.names = FALSE)

