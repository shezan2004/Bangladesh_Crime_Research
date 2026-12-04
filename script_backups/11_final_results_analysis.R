
# =========================================
# PART 5 - STEP 11.1
# SAVE FINAL MODEL COMPARISON
# =========================================

# 1. Create results folder
dir.create(
  "results",
  showWarnings = FALSE
)

# 2. Save final comparison
write.csv(
  final_model_comparison,
  "results/final_test_model_comparison.csv",
  row.names = FALSE
)

# 3. Verify saved file
file.exists(
  "results/final_test_model_comparison.csv"
)

# 4. Display final comparison
print(final_model_comparison)


# =========================================
# PART 5 - STEP 11.2.1
# COMBINE FOUR-MODEL TEST PREDICTIONS
# =========================================

# 1. Match SARIMA with ML predictions by unit and date
sarima_index <- match(
  paste(final_predictions$unit,
        final_predictions$date),
  paste(sarima_test_results$unit,
        sarima_test_results$date)
)

# 2. Verify complete matching
stopifnot(
  all(!is.na(sarima_index))
)

# 3. Create combined prediction dataset
all_test_predictions <- data.frame(
  date = final_predictions$date,
  unit = final_predictions$unit,
  actual = final_predictions$actual,
  
  Random_Forest = final_predictions$RF_Predicted,
  XGBoost = final_predictions$XGB_Predicted,
  
  SARIMA = sarima_test_results$predicted[
    sarima_index
  ],
  
  Seasonal_Naive = final_test$lag_12
)

# 4. Check dataset dimensions
dim(all_test_predictions)

# 5. Check missing values
sum(is.na(all_test_predictions))

# 6. Display first 10 rows
head(all_test_predictions, 10)


# Step 1: Install tidyr package
install.packages("tidyr")

# Step 2: Load required packages
library(dplyr)
library(tidyr)

# Step 3: Verify package loaded
packageVersion("tidyr")


# =========================================
# PART 5 - STEP 11.2.2
# POLICE UNIT-WISE MODEL PERFORMANCE
# =========================================

library(dplyr)
library(tidyr)

# 1. Convert model predictions into long format
unit_predictions_long <- all_test_predictions %>%
  pivot_longer(
    cols = c(
      Random_Forest,
      XGBoost,
      SARIMA,
      Seasonal_Naive
    ),
    names_to = "Model",
    values_to = "Predicted"
  )

# 2. Calculate prediction errors
unit_predictions_long <- unit_predictions_long %>%
  mutate(
    Error = actual - Predicted,
    Absolute_Error = abs(Error),
    Squared_Error = Error^2
  )

# 3. Calculate performance for every unit and model
unit_model_performance <- unit_predictions_long %>%
  group_by(unit, Model) %>%
  summarise(
    n_forecasts = n(),
    MAE = mean(Absolute_Error),
    RMSE = sqrt(mean(Squared_Error)),
    .groups = "drop"
  )

# 4. View first 12 rows
print(
  head(unit_model_performance, 12)
)

# 5. Check total rows
nrow(unit_model_performance)

# 6. Check forecasts per unit and model
table(unit_model_performance$n_forecasts)

# 7. Check missing values
sum(is.na(unit_model_performance))

# =========================================
# PART 5 - STEP 11.2.3
# BEST MODEL FOR EACH POLICE UNIT
# =========================================

library(dplyr)

# 1. Select lowest-MAE model per police unit
best_model_by_unit <- unit_model_performance %>%
  group_by(unit) %>%
  slice_min(
    order_by = MAE,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  arrange(unit)

# 2. Display all 17 police units
print(best_model_by_unit, n = 17)

# 3. Count best-model occurrences
best_model_counts <- best_model_by_unit %>%
  count(Model, name = "Units_Won") %>%
  arrange(desc(Units_Won))

print(best_model_counts)

# 4. Verify total units
nrow(best_model_by_unit)

sum(best_model_counts$Units_Won)



# =========================================
# PART 5 - STEP 11.2.4
# UNIT-WISE MODEL COMPARISON GRAPH
# =========================================

library(ggplot2)
library(dplyr)

# 1. Prepare plotting data
plot_data <- unit_model_performance %>%
  mutate(
    Model = recode(
      Model,
      "Random_Forest" = "Random Forest",
      "Seasonal_Naive" = "Seasonal Naive"
    )
  )

# 2. Arrange police units by average MAE
unit_order <- plot_data %>%
  group_by(unit) %>%
  summarise(
    Average_MAE = mean(MAE),
    .groups = "drop"
  ) %>%
  arrange(Average_MAE) %>%
  pull(unit)

plot_data$unit <- factor(
  plot_data$unit,
  levels = unit_order
)

# 3. Create grouped bar chart
p_unit_mae <- ggplot(
  plot_data,
  aes(
    x = unit,
    y = MAE,
    fill = Model
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "Random Forest" = "#377EB8",
      "XGBoost" = "#984EA3",
      "SARIMA" = "#4DAF4A",
      "Seasonal Naive" = "#E41A1C"
    )
  ) +
  labs(
    title = "Police Unit-wise Forecasting Performance",
    subtitle = "Held-Out Test Period: Jan 2025 - Jun 2026",
    x = "Police Unit",
    y = "Mean Absolute Error (MAE)",
    fill = "Forecasting Model"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.major.y = element_blank()
  )

# 4. Display graph
print(p_unit_mae)

# 5. Save high-resolution graph
dir.create("figures", showWarnings = FALSE)

ggsave(
  filename = "figures/unit_wise_model_mae.png",
  plot = p_unit_mae,
  width = 12,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 6. Verify file
file.exists("figures/unit_wise_model_mae.png")


# =========================================
# PART 5 - STEP 11.3
# OVERALL WAPE COMPARISON
# =========================================

library(dplyr)

# 1. Calculate overall WAPE for each model
overall_wape <- unit_predictions_long %>%
  group_by(Model) %>%
  summarise(
    Total_Absolute_Error = sum(Absolute_Error),
    Total_Actual = sum(abs(actual)),
    WAPE = (
      Total_Absolute_Error / Total_Actual
    ) * 100,
    .groups = "drop"
  ) %>%
  arrange(WAPE)

# 2. Display WAPE results
print(overall_wape)

# 3. Check number of models
nrow(overall_wape)

# 4. Check missing values
sum(is.na(overall_wape))



# =========================================
# PART 5 - STEP 11.3.2
# POLICE UNIT-WISE WAPE ANALYSIS
# =========================================

library(dplyr)

# 1. Calculate WAPE for each unit and model
unit_wape <- unit_predictions_long %>%
  group_by(unit, Model) %>%
  summarise(
    Total_Actual = sum(abs(actual)),
    Total_Absolute_Error = sum(Absolute_Error),
    WAPE = 100 * Total_Absolute_Error / Total_Actual,
    .groups = "drop"
  )

# 2. Display first 12 results
print(head(unit_wape, 12))

# 3. Verify dataset size
nrow(unit_wape)

# 4. Check missing values
sum(is.na(unit_wape))

# 5. Identify lowest-WAPE model for each unit
best_wape_by_unit <- unit_wape %>%
  group_by(unit) %>%
  slice_min(
    WAPE,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  arrange(unit)

# 6. Display results
print(best_wape_by_unit, n = 17)

