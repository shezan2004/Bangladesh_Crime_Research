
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
# PART 7 - STEP 7.6.2
# VERIFY EXPLAINABLE AI FIGURES
# =========================================

# 1. List XAI figure paths
xai_figures <- c(
  "figures/random_forest_feature_importance.png",
  "figures/xgboost_shap_importance.png",
  "figures/xgboost_original_feature_shap.png",
  "figures/xgboost_local_shap_waterfall.png",
  "figures/xgboost_shap_dependence_lag1.png"
)

# 2. Verify figure availability
xai_figure_status <- data.frame(
  Figure = xai_figures,
  Exists = file.exists(xai_figures)
)

# 3. Display verification
print(xai_figure_status)

# 4. Count saved figures
sum(xai_figure_status$Exists)

