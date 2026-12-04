
# =========================================
# PART 7 - STEP 7.1
# RESEARCH RESULTS MASTER TABLE
# =========================================

library(dplyr)

# 1. Prepare model names
master_results <- final_model_comparison %>%
  mutate(
    Model_Key = case_when(
      Model == "Random Forest" ~ "Random_Forest",
      Model == "XGBoost" ~ "XGBoost",
      Model == "SARIMA" ~ "SARIMA",
      Model == "Seasonal Naive" ~ "Seasonal_Naive"
    )
  )

# 2. Combine WAPE results
master_results <- master_results %>%
  left_join(
    overall_wape %>%
      select(Model, WAPE) %>%
      rename(Model_Key = Model),
    by = "Model_Key"
  )

# 3. Select and arrange columns
master_results <- master_results %>%
  select(Model, MAE, RMSE, WAPE) %>%
  arrange(MAE)

# 4. Display final research table
print(master_results)

# 5. Verify dimensions and missing values
dim(master_results)
sum(is.na(master_results))

# 6. Save table
dir.create("results", showWarnings = FALSE)

write.csv(
  master_results,
  "results/research_master_results.csv",
  row.names = FALSE
)

# 7. Verify saved file
file.exists("results/research_master_results.csv")


# =========================================
# PART 7 - STEP 7.2.2
# VERIFY EDA RESEARCH FIGURES
# =========================================

# Check available EDA figures
eda_figures <- c(
  "figures/yearly_crime_trend.png",
  "figures/monthly_crime_trend.png",
  "figures/stl_decomposition.png",
  "figures/monthly_seasonality.png",
  "figures/police_unit_comparison.png",
  "figures/crime_category_distribution.png"
)

# Verify each figure
eda_figure_status <- data.frame(
  Figure = eda_figures,
  Exists = file.exists(eda_figures)
)

print(eda_figure_status)

# Count available figures
sum(eda_figure_status$Exists)


# =========================================
# PART 7 - STEP 7.2.4
# VERIFY YEARLY EDA RESULTS
# =========================================

library(dplyr)

# 1. Load cleaned crime dataset
eda_verify <- read.csv(
  "crime_data_cleaned.csv"
)

# 2. Recalculate yearly statistics
yearly_verify <- eda_verify %>%
  group_by(year) %>%
  summarise(
    Total_Cases = sum(total_cases),
    Available_Months = n_distinct(month_number),
    Monthly_Average = Total_Cases / Available_Months,
    .groups = "drop"
  )

# 3. Display verified results
print(yearly_verify, n = 8)

# 4. Verify total observations
nrow(eda_verify)

# 5. Verify total recorded cases
sum(eda_verify$total_cases)


# =========================================
# PART 7 - STEP 7.3.2
# VALIDATION VS TEST COMPARISON TABLE
# =========================================

# 1. Create comparison table
validation_test_comparison <- data.frame(
  Model = c(
    "Seasonal Naive",
    "Random Forest",
    "XGBoost",
    "SARIMA"
  ),
  Validation_MAE = c(
    158.41, 96.84, 91.23, 104.02
  ),
  Validation_RMSE = c(
    296.84, 197.41, 179.43, 205.34
  ),
  Test_MAE = c(
    142.42157, 98.21714, 107.04657, 97.49220
  ),
  Test_RMSE = c(
    254.5387, 172.3215, 183.7962, 156.6199
  )
)

# 2. Display table
print(validation_test_comparison)

# 3. Create results directory
dir.create("results", showWarnings = FALSE)

# 4. Save CSV
write.csv(
  validation_test_comparison,
  "results/validation_vs_test_comparison.csv",
  row.names = FALSE
)

# 5. Verify file
file.exists(
  "results/validation_vs_test_comparison.csv"
)

# 6. Check dimensions
dim(validation_test_comparison)

# =========================================
# PART 7 - STEP 7.4.2
# CROSS-VALIDATION MAE COMPARISON GRAPH
# =========================================

library(ggplot2)
library(tidyr)

# 1. Load saved CV results
cv_plot_data <- read.csv(
  "results/cv_yearwise_comparison.csv"
)

# 2. Convert MAE columns into long format
cv_mae_long <- pivot_longer(
  cv_plot_data,
  cols = c(RF_MAE, XGB_MAE),
  names_to = "Model",
  values_to = "MAE"
)

# 3. Rename model labels
cv_mae_long$Model <- factor(
  cv_mae_long$Model,
  levels = c("RF_MAE", "XGB_MAE"),
  labels = c("Random Forest", "XGBoost")
)

# 4. Create comparison plot
p_cv_mae <- ggplot(
  cv_mae_long,
  aes(
    x = factor(Year),
    y = MAE,
    color = Model,
    group = Model
  )
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  labs(
    title = "Expanding-Window Cross-Validation Performance",
    subtitle = "Random Forest vs XGBoost | 2022-2024",
    x = "Validation Year",
    y = "Mean Absolute Error (MAE)",
    color = "Model"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

# 5. Display plot
print(p_cv_mae)

# 6. Save figure
dir.create("figures", showWarnings = FALSE)

ggsave(
  filename = "figures/cross_validation_mae_comparison.png",
  plot = p_cv_mae,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 7. Verify saved figure
file.exists("figures/cross_validation_mae_comparison.png")


# =========================================
# PART 7 - STEP 7.5.2
# SAVE UNIT-WISE RESEARCH RESULTS
# =========================================

# 1. Create results folder
dir.create("results", showWarnings = FALSE)

# 2. Save all unit-model performance
write.csv(
  unit_model_performance,
  "results/unit_model_performance.csv",
  row.names = FALSE
)

# 3. Save best model by unit
write.csv(
  best_model_by_unit,
  "results/best_model_by_unit.csv",
  row.names = FALSE
)

# 4. Save unit-wise WAPE
write.csv(
  unit_wape,
  "results/unit_wape_comparison.csv",
  row.names = FALSE
)

# 5. Verify saved files
file.exists("results/unit_model_performance.csv")

file.exists("results/best_model_by_unit.csv")

file.exists("results/unit_wape_comparison.csv")


# =========================================
# PART 7 - STEP 7.7.3
# VERIFY RESEARCH R SCRIPTS
# =========================================

research_scripts <- c(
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

script_status <- data.frame(
  Script = research_scripts,
  Exists = file.exists(research_scripts)
)

print(script_status)

cat(
  "Available Scripts:",
  sum(script_status$Exists),
  "out of",
  length(research_scripts),
  "\n"
)


# =========================================
# PART 7 - STEP 7.8.1
# RESEARCH PROJECT FILE INVENTORY
# =========================================

# 1. Check datasets
dataset_files <- c(
  "crime_data.csv",
  "crime_data_cleaned.csv",
  "crime_ml_features.csv"
)

# 2. Check main results
result_files <- c(
  "results/research_master_results.csv",
  "results/final_test_model_comparison.csv",
  "results/validation_vs_test_comparison.csv",
  "results/cv_yearwise_comparison.csv",
  "results/cv_average_comparison.csv",
  "results/unit_model_performance.csv",
  "results/best_model_by_unit.csv",
  "results/unit_wape_comparison.csv",
  "results/random_forest_feature_importance.csv",
  "results/xgboost_global_shap_importance.csv",
  "results/xgboost_local_shap_barishal_2025.csv",
  "results/shap_correlation_results.csv"
)

# 3. Count saved figures
figure_files <- list.files(
  "figures",
  pattern = "\\.png$",
  full.names = TRUE
)

# 4. Create audit table
audit_summary <- data.frame(
  Category = c(
    "Datasets",
    "R Scripts",
    "Result CSV Files",
    "PNG Figures"
  ),
  Expected = c(
    3,
    12,
    length(result_files),
    NA
  ),
  Available = c(
    sum(file.exists(dataset_files)),
    sum(file.exists(research_scripts)),
    sum(file.exists(result_files)),
    length(figure_files)
  )
)

# 5. Display audit summary
print(audit_summary)

# 6. Identify missing required files
missing_files <- c(
  dataset_files[!file.exists(dataset_files)],
  research_scripts[!file.exists(research_scripts)],
  result_files[!file.exists(result_files)]
)

cat("Missing required files:",
    length(missing_files), "\n")

print(missing_files)


# =========================================
# PART 7 - STEP 7.8.2
# SCRIPT DEPENDENCY AUDIT
# =========================================

# 1. Define important R objects
required_objects <- c(
  "crime_eda",
  "crime_ml",
  "ml_data",
  "train_data",
  "validation_data",
  "test_data",
  "final_train",
  "final_test",
  "final_rf_model",
  "final_xgb_model",
  "final_predictions",
  "sarima_test_results",
  "all_test_predictions",
  "unit_model_performance",
  "shap_values",
  "original_shap_importance",
  "master_results"
)

# 2. Check whether objects exist
object_status <- data.frame(
  Object = required_objects,
  Exists = sapply(
    required_objects,
    exists,
    inherits = FALSE
  )
)

# 3. Display results
print(object_status)

# 4. Count available objects
cat(
  "Available Objects:",
  sum(object_status$Exists),
  "out of",
  length(required_objects),
  "\n"
)

# 5. Identify unavailable objects
print(
  object_status$Object[
    !object_status$Exists
  ]
)



# =========================================
# PART 7 - STEP 7.8.3
# CORRECT GLOBAL ENVIRONMENT OBJECT CHECK
# =========================================

# 1. Check objects in Global Environment
object_status <- data.frame(
  Object = required_objects,
  Exists = sapply(
    required_objects,
    function(x) {
      exists(
        x,
        envir = .GlobalEnv,
        inherits = FALSE
      )
    }
  ),
  row.names = NULL
)

# 2. Display results
print(object_status)

# 3. Count available objects
cat(
  "Available Objects:",
  sum(object_status$Exists),
  "out of",
  length(required_objects),
  "\n"
)

# 4. Display missing objects
missing_objects <- object_status$Object[
  !object_status$Exists
]

print(missing_objects)

# =========================================
# PART 7 - STEP 7.8.4
# SCRIPT DEPENDENCY INSPECTION
# =========================================

# 1. Define script paths
script_files <- research_scripts

# 2. Identify data-loading and sourcing commands
dependency_patterns <- paste(
  c(
    "read.csv",
    "read_csv",
    "source",
    "load\\(",
    "readRDS"
  ),
  collapse = "|"
)

# 3. Inspect scripts
dependency_results <- lapply(
  script_files,
  function(file) {
    
    lines <- readLines(
      file,
      warn = FALSE
    )
    
    matches <- grep(
      dependency_patterns,
      lines,
      value = TRUE
    )
    
    data.frame(
      Script = file,
      Matching_Commands = length(matches),
      Commands = paste(
        trimws(matches),
        collapse = " | "
      )
    )
  }
)

# 4. Combine results
dependency_summary <- do.call(
  rbind,
  dependency_results
)

# 5. Display inspection results
print(
  dependency_summary,
  row.names = FALSE,
  right = FALSE
)


# =========================================
# PART 7 - STEP 7.8.5
# PACKAGE INSTALLATION COMMAND AUDIT
# =========================================

# 1. Search for package installation commands
package_audit <- lapply(
  research_scripts,
  function(file) {
    
    lines <- readLines(file, warn = FALSE)
    
    matches <- grep(
      "install\\.packages\\s*\\(",
      lines,
      value = TRUE
    )
    
    data.frame(
      Script = file,
      Install_Commands = length(matches),
      Commands = paste(
        trimws(matches),
        collapse = " | "
      )
    )
  }
)

# 2. Combine results
package_audit <- do.call(rbind, package_audit)

# 3. Display results
print(
  package_audit,
  row.names = FALSE,
  right = FALSE
)

# 4. Count installation commands
cat(
  "Total install.packages commands:",
  sum(package_audit$Install_Commands),
  "\n"
)


# =========================================
# PART 7 - STEP 7.8.6
# BACK UP AND CLEAN PACKAGE INSTALL COMMANDS
# =========================================

# 1. Create backup folder
dir.create("script_backups", showWarnings = FALSE)

# 2. Back up all scripts
backup_success <- file.copy(
  from = research_scripts,
  to = file.path("script_backups", research_scripts),
  overwrite = FALSE
)

# 3. Verify backups
print(data.frame(
  Script = research_scripts,
  Backup_Exists = file.exists(
    file.path("script_backups", research_scripts)
  )
))

# 4. Identify executable one-line install commands
install_pattern <- "^\\s*install\\.packages\\s*\\("

cleanup_summary <- data.frame()

# 5. Clean scripts only after all backups exist
stopifnot(all(file.exists(
  file.path("script_backups", research_scripts)
)))

for (file in research_scripts) {
  
  lines <- readLines(file, warn = FALSE)
  
  install_lines <- grepl(install_pattern, lines)
  
  # Only remove simple, complete one-line calls
  safe_lines <- install_lines &
    grepl(
      "^\\s*install\\.packages\\s*\\([^()]*\\)\\s*$",
      lines
    )
  
  # Stop if any potentially complex call is found
  if (any(install_lines & !safe_lines)) {
    stop(paste("Manual review required:", file))
  }
  
  removed <- sum(safe_lines)
  
  if (removed > 0) {
    writeLines(lines[!safe_lines], file)
  }
  
  cleanup_summary <- rbind(
    cleanup_summary,
    data.frame(
      Script = file,
      Removed = removed
    )
  )
}

# 6. Display cleanup results
print(cleanup_summary)

cat(
  "Total Commands Removed:",
  sum(cleanup_summary$Removed),
  "\n"
)


# =========================================
# PART 7 - STEP 7.8.7
# VERIFY BACKUPS AND SCRIPT SYNTAX
# =========================================

# 1. Verify original script backups
backup_status <- file.exists(
  file.path("script_backups", research_scripts)
)

cat(
  "Available Backups:",
  sum(backup_status),
  "out of",
  length(research_scripts),
  "\n"
)

# 2. Check whether each R script can be parsed
syntax_status <- sapply(
  research_scripts,
  function(file) {
    tryCatch(
      {
        parse(file = file)
        TRUE
      },
      error = function(e) {
        cat("Syntax error in:", file, "\n")
        cat(conditionMessage(e), "\n")
        FALSE
      }
    )
  }
)

# 3. Display syntax results
print(syntax_status)

# 4. Count scripts with valid syntax
cat(
  "Scripts with Valid Syntax:",
  sum(syntax_status),
  "out of",
  length(research_scripts),
  "\n"
)

# 5. Check for remaining installation commands
remaining_installs <- sapply(
  research_scripts,
  function(file) {
    lines <- readLines(file, warn = FALSE)
    
    sum(grepl(
      "^\\s*install\\.packages\\s*\\(",
      lines
    ))
  }
)

cat(
  "Remaining Install Commands:",
  sum(remaining_installs),
  "\n"
)


