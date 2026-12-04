
# =========================================
# PART 6 - STEP 6.1
# RANDOM FOREST FEATURE IMPORTANCE
# =========================================

library(ranger)

# 1. Extract permutation importance
rf_importance <- importance(final_rf_model)

# 2. Convert to data frame
rf_importance_df <- data.frame(
  Feature = names(rf_importance),
  Importance = as.numeric(rf_importance)
)

# 3. Sort by importance
rf_importance_df <- rf_importance_df[
  order(
    rf_importance_df$Importance,
    decreasing = TRUE
  ),
]

# 4. Display all features
print(rf_importance_df)

# 5. Check number of features
nrow(rf_importance_df)

# 6. Check missing values
sum(is.na(rf_importance_df))


# =========================================
# PART 6 - STEP 6.2
# RANDOM FOREST FEATURE IMPORTANCE GRAPH
# =========================================

library(ggplot2)

# 1. Prepare feature labels
rf_plot_data <- rf_importance_df

rf_plot_data$Feature <- factor(
  rf_plot_data$Feature,
  levels = rev(rf_importance_df$Feature)
)

# 2. Create feature importance plot
p_rf_importance <- ggplot(
  rf_plot_data,
  aes(
    x = Feature,
    y = Importance
  )
) +
  geom_col(
    fill = "#377EB8",
    width = 0.7
  ) +
  geom_text(
    aes(
      label = format(
        round(Importance, 0),
        big.mark = ","
      )
    ),
    hjust = -0.1,
    size = 3.7
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(
      mult = c(0, 0.18)
    )
  ) +
  labs(
    title = "Random Forest Feature Importance",
    subtitle = "Permutation Importance | Final Training Model",
    x = "Predictor Feature",
    y = "Permutation Importance Score"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      face = "bold"
    ),
    panel.grid.major.y = element_blank()
  )

# 3. Display graph
print(p_rf_importance)

# 4. Create output folder
dir.create(
  "figures",
  showWarnings = FALSE
)

# 5. Save graph as high-resolution PNG
ggsave(
  filename = "figures/random_forest_feature_importance.png",
  plot = p_rf_importance,
  width = 10,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 6. Verify saved file
file.exists(
  "figures/random_forest_feature_importance.png"
)


# =========================================
# PART 6 - STEP 6.3.1
# XGBOOST SHAP VALUE EXTRACTION
# =========================================

library(xgboost)

# 1. Calculate SHAP contributions
# Use training features for initial explanation
shap_values <- predict(
  final_xgb_model,
  final_x_train,
  predcontrib = TRUE
)

# 2. Check SHAP matrix dimensions
dim(shap_values)

# 3. Display column names
colnames(shap_values)

# 4. Check missing values
sum(is.na(shap_values))

# 5. Display first 3 rows
head(shap_values, 3)


# =========================================
# PART 6 - STEP 6.3.2
# XGBOOST GLOBAL SHAP IMPORTANCE
# =========================================

# 1. Remove the base prediction column
shap_features <- shap_values[
  ,
  colnames(shap_values) != "(Intercept)",
  drop = FALSE
]

# 2. Calculate mean absolute SHAP
shap_importance <- colMeans(
  abs(shap_features)
)

# 3. Create importance table
shap_importance_df <- data.frame(
  Feature = names(shap_importance),
  Mean_Abs_SHAP = as.numeric(shap_importance)
)

# 4. Sort from highest to lowest
shap_importance_df <- shap_importance_df[
  order(
    shap_importance_df$Mean_Abs_SHAP,
    decreasing = TRUE
  ),
]

# 5. Display top 10 features
head(shap_importance_df, 10)

# 6. Verify total features
nrow(shap_importance_df)

# 7. Check missing values
sum(is.na(shap_importance_df))


# =========================================
# PART 6 - STEP 6.3.3
# XGBOOST GLOBAL SHAP IMPORTANCE GRAPH
# =========================================

library(ggplot2)

# 1. Select top 10 features
top_shap <- head(shap_importance_df, 10)

# 2. Arrange feature order
top_shap$Feature <- factor(
  top_shap$Feature,
  levels = rev(top_shap$Feature)
)

# 3. Create SHAP importance graph
p_xgb_shap <- ggplot(
  top_shap,
  aes(
    x = Feature,
    y = Mean_Abs_SHAP
  )
) +
  geom_col(
    fill = "#6C63FF",
    width = 0.7
  ) +
  geom_text(
    aes(
      label = sprintf("%.2f", Mean_Abs_SHAP)
    ),
    hjust = -0.15,
    size = 3.7
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(
      mult = c(0, 0.18)
    )
  ) +
  labs(
    title = "XGBoost Global SHAP Feature Importance",
    subtitle = "Mean Absolute SHAP | Training Data",
    x = "Predictor Feature",
    y = "Mean Absolute SHAP Value (Reported Cases)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )

# 4. Display graph
print(p_xgb_shap)

# 5. Create figures folder
dir.create(
  "figures",
  showWarnings = FALSE
)

# 6. Save graph as high-resolution PNG
ggsave(
  filename = "figures/xgboost_shap_importance.png",
  plot = p_xgb_shap,
  width = 11,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 7. Verify saved image
file.exists(
  "figures/xgboost_shap_importance.png"
)

# =========================================
# PART 6 - STEP 6.3.4
# ORIGINAL FEATURE-LEVEL SHAP AGGREGATION
# =========================================

# 1. Get all SHAP feature names
all_shap_features <- colnames(shap_features)

# 2. Identify unit dummy columns
unit_columns <- all_shap_features[
  grepl("^unit", all_shap_features)
]

# 3. Calculate combined SHAP importance for unit
unit_shap_importance <- mean(
  rowSums(abs(shap_features[, unit_columns, drop = FALSE]))
)

# 4. Create original feature importance table
original_shap_importance <- data.frame(
  Feature = c(
    "unit",
    "year",
    "month_number",
    "lag_1",
    "lag_3",
    "lag_12",
    "rolling_mean_3",
    "rolling_mean_6"
  ),
  Mean_Abs_SHAP = c(
    unit_shap_importance,
    mean(abs(shap_features[, "year"])),
    mean(abs(shap_features[, "month_number"])),
    mean(abs(shap_features[, "lag_1"])),
    mean(abs(shap_features[, "lag_3"])),
    mean(abs(shap_features[, "lag_12"])),
    mean(abs(shap_features[, "rolling_mean_3"])),
    mean(abs(shap_features[, "rolling_mean_6"]))
  )
)

# 5. Sort from highest to lowest
original_shap_importance <- original_shap_importance[
  order(
    original_shap_importance$Mean_Abs_SHAP,
    decreasing = TRUE
  ),
]

# 6. Print result
print(original_shap_importance)

# 7. Check total original features
nrow(original_shap_importance)

# 8. Check missing values
sum(is.na(original_shap_importance))


# =========================================
# PART 6 - STEP 6.3.5
# ORIGINAL FEATURE-LEVEL SHAP GRAPH
# =========================================

library(ggplot2)

# 1. Prepare plotting data
shap_plot_data <- original_shap_importance

# 2. Arrange feature order
shap_plot_data$Feature <- factor(
  shap_plot_data$Feature,
  levels = rev(original_shap_importance$Feature)
)

# 3. Create graph
p_original_shap <- ggplot(
  shap_plot_data,
  aes(
    x = Feature,
    y = Mean_Abs_SHAP
  )
) +
  geom_col(
    fill = "#6C63FF",
    width = 0.7
  ) +
  geom_text(
    aes(label = sprintf("%.2f", Mean_Abs_SHAP)),
    hjust = -0.15,
    size = 4
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "XGBoost Original Feature-level SHAP Importance",
    subtitle = "Training Data | Grouped Mean Absolute SHAP",
    x = "Original Predictor Feature",
    y = "Mean Absolute SHAP Contribution"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )

# 4. Display graph
print(p_original_shap)

# 5. Create figures folder
dir.create("figures", showWarnings = FALSE)

# 6. Save high-resolution PNG
ggsave(
  filename = "figures/xgboost_original_feature_shap.png",
  plot = p_original_shap,
  width = 11,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 7. Verify saved image
file.exists(
  "figures/xgboost_original_feature_shap.png"
)


# =========================================
# PART 6 - STEP 6.4.1
# LOCAL SHAP EXPLANATION
# BARISHAL RANGE - JANUARY 2025
# =========================================

library(xgboost)

# 1. Find the observation
selected_index <- which(
  final_test$unit == "Barishal Range" &
    final_test$date == as.Date("2025-01-01")
)

# 2. Verify exactly one matching record
length(selected_index)

# 3. Extract feature row
selected_features <- final_x_test[
  selected_index,
  ,
  drop = FALSE
]

# 4. Calculate SHAP for selected observation
local_shap <- predict(
  final_xgb_model,
  selected_features,
  predcontrib = TRUE
)

# 5. Get model prediction
local_prediction <- as.numeric(
  predict(final_xgb_model, selected_features)
)

# 6. Check SHAP contributions sum
shap_sum <- sum(local_shap[1, ])

cat(
  "XGBoost Prediction:",
  round(local_prediction, 2), "\n"
)

cat(
  "Sum of SHAP Contributions:",
  round(shap_sum, 2), "\n"
)

cat(
  "Difference:",
  abs(local_prediction - shap_sum), "\n"
)

# 7. Inspect SHAP contribution names
colnames(local_shap)



# =========================================
# PART 6 - STEP 6.4.2
# PREPARE LOCAL SHAP WATERFALL DATA
# =========================================

library(dplyr)

# 1. Identify police-unit SHAP columns
unit_cols <- grep(
  "^unit",
  colnames(local_shap),
  value = TRUE
)

# 2. Combine signed SHAP contributions
local_unit_shap <- sum(
  local_shap[1, unit_cols]
)

# 3. Create original feature-level SHAP table
local_shap_df <- data.frame(
  Feature = c(
    "unit",
    "year",
    "month_number",
    "lag_1",
    "lag_3",
    "lag_12",
    "rolling_mean_3",
    "rolling_mean_6"
  ),
  SHAP_Value = c(
    local_unit_shap,
    local_shap[1, "year"],
    local_shap[1, "month_number"],
    local_shap[1, "lag_1"],
    local_shap[1, "lag_3"],
    local_shap[1, "lag_12"],
    local_shap[1, "rolling_mean_3"],
    local_shap[1, "rolling_mean_6"]
  )
)

# 4. Sort by absolute contribution
local_shap_df <- local_shap_df %>%
  arrange(desc(abs(SHAP_Value)))

# 5. Extract base value
base_value <- as.numeric(
  local_shap[1, "(Intercept)"]
)

# 6. Verify contributions
reconstructed_prediction <- (
  base_value + sum(local_shap_df$SHAP_Value)
)

# 7. Display results
print(local_shap_df)

cat("Base Value:", round(base_value, 2), "\n")

cat(
  "Reconstructed Prediction:",
  round(reconstructed_prediction, 2),
  "\n"
)

cat(
  "Actual XGBoost Prediction:",
  round(local_prediction, 2),
  "\n"
)

cat(
  "Difference:",
  abs(reconstructed_prediction - local_prediction),
  "\n"
)


# =========================================
# PART 6 - STEP 6.4.2.2
# LOCAL SHAP WATERFALL PLOT
# =========================================

library(ggplot2)
library(dplyr)

# 1. Arrange contributions from largest to smallest
waterfall_data <- local_shap_df %>%
  arrange(desc(abs(SHAP_Value)))

# 2. Calculate cumulative positions
waterfall_data$start <- base_value +
  c(0, head(cumsum(waterfall_data$SHAP_Value), -1))

waterfall_data$end <- waterfall_data$start +
  waterfall_data$SHAP_Value

# 3. Rectangle boundaries
waterfall_data$ymin <- pmin(
  waterfall_data$start,
  waterfall_data$end
)

waterfall_data$ymax <- pmax(
  waterfall_data$start,
  waterfall_data$end
)

# 4. Positive / negative labels
waterfall_data$Direction <- ifelse(
  waterfall_data$SHAP_Value >= 0,
  "Increase",
  "Decrease"
)

waterfall_data$Feature <- factor(
  waterfall_data$Feature,
  levels = rev(waterfall_data$Feature)
)

# 5. Create waterfall plot
p_local_waterfall <- ggplot(
  waterfall_data,
  aes(x = Feature)
) +
  geom_rect(
    aes(
      xmin = as.numeric(Feature) - 0.35,
      xmax = as.numeric(Feature) + 0.35,
      ymin = ymin,
      ymax = ymax,
      fill = Direction
    )
  ) +
  geom_segment(
    aes(
      x = as.numeric(Feature) + 0.35,
      xend = as.numeric(Feature) + 0.65,
      y = end,
      yend = end
    ),
    color = "gray55",
    linetype = "dashed"
  ) +
  scale_fill_manual(
    values = c(
      "Increase" = "#2CA25F",
      "Decrease" = "#DE2D26"
    )
  ) +
  coord_flip() +
  labs(
    title = "Local SHAP Waterfall Explanation",
    subtitle = paste0(
      "Barishal Range | January 2025",
      " | Prediction: ",
      round(local_prediction, 2)
    ),
    x = "Feature",
    y = "Cumulative Predicted Cases",
    fill = "SHAP Effect"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

# 6. Display plot
print(p_local_waterfall)

# 7. Save high-resolution PNG
dir.create("figures", showWarnings = FALSE)

ggsave(
  filename = "figures/xgboost_local_shap_waterfall.png",
  plot = p_local_waterfall,
  width = 11,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 8. Verify saved file
file.exists(
  "figures/xgboost_local_shap_waterfall.png"
)

# =========================================
# PART 6 - STEP 6.5.1
# SHAP DEPENDENCE DATA PREPARATION
# =========================================

library(ggplot2)
library(dplyr)

# 1. Create dependence dataset for lag_1
lag1_dependence <- data.frame(
  lag_1 = final_x_train[, "lag_1"],
  shap_lag_1 = shap_values[, "lag_1"],
  rolling_mean_6 = final_x_train[, "rolling_mean_6"]
)

# 2. Check dimensions
dim(lag1_dependence)

# 3. Check missing values
sum(is.na(lag1_dependence))

# 4. View first 10 rows
head(lag1_dependence, 10)

# 5. Summary statistics
summary(lag1_dependence)
# =========================================
# PART 6 - STEP 6.5.2
# SHAP DEPENDENCE PLOT FOR lag_1
# =========================================

p_lag1_dependence <- ggplot(
  lag1_dependence,
  aes(
    x = lag_1,
    y = shap_lag_1,
    color = rolling_mean_6
  )
) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(
    method = "loess",
    se = FALSE,
    color = "black",
    linewidth = 1
  ) +
  scale_color_gradient(
    low = "#56B1F7",
    high = "#CA0020"
  ) +
  labs(
    title = "SHAP Dependence Plot for lag_1",
    subtitle = "XGBoost Training Data",
    x = "lag_1 Value",
    y = "SHAP Value for lag_1",
    color = "rolling_mean_6"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

# Display plot
print(p_lag1_dependence)
# =========================================
# PART 6 - STEP 6.5.3
# SAVE SHAP DEPENDENCE PLOT
# =========================================

dir.create("figures", showWarnings = FALSE)

ggsave(
  filename = "figures/xgboost_shap_dependence_lag1.png",
  plot = p_lag1_dependence,
  width = 10,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Verify saved file
file.exists("figures/xgboost_shap_dependence_lag1.png")


# =========================================
# PART 6 - STEP 6.6
# SHAP DEPENDENCE CORRELATION ANALYSIS
# =========================================

# 1. Pearson correlation
pearson_cor <- cor(
  lag1_dependence$lag_1,
  lag1_dependence$shap_lag_1,
  method = "pearson"
)

# 2. Spearman rank correlation
spearman_cor <- cor(
  lag1_dependence$lag_1,
  lag1_dependence$shap_lag_1,
  method = "spearman"
)

# 3. Display results
cat(
  "Pearson Correlation:",
  round(pearson_cor, 4), "\n"
)

cat(
  "Spearman Correlation:",
  round(spearman_cor, 4), "\n"
)

# 4. Calculate feature correlation
historical_cor <- cor(
  lag1_dependence$lag_1,
  lag1_dependence$rolling_mean_6
)

cat(
  "Lag 1 vs Rolling Mean 6 Correlation:",
  round(historical_cor, 4), "\n"
)

# =========================================
# PART 6 - STEP 6.7
# SAVE EXPLAINABLE AI RESEARCH RESULTS
# =========================================

# 1. Create results folder
dir.create("results", showWarnings = FALSE)

# 2. Save Random Forest feature importance
write.csv(
  rf_importance_df,
  "results/random_forest_feature_importance.csv",
  row.names = FALSE
)

# 3. Save XGBoost original-feature SHAP
write.csv(
  original_shap_importance,
  "results/xgboost_global_shap_importance.csv",
  row.names = FALSE
)

# 4. Save local SHAP contributions
write.csv(
  local_shap_df,
  "results/xgboost_local_shap_barishal_2025.csv",
  row.names = FALSE
)

# 5. Save SHAP dependence correlations
correlation_results <- data.frame(
  Relationship = c(
    "lag_1 vs SHAP lag_1 (Pearson)",
    "lag_1 vs SHAP lag_1 (Spearman)",
    "lag_1 vs rolling_mean_6 (Pearson)"
  ),
  Correlation = c(
    pearson_cor,
    spearman_cor,
    historical_cor
  )
)

write.csv(
  correlation_results,
  "results/shap_correlation_results.csv",
  row.names = FALSE
)

# 6. Verify all files
file.exists("results/random_forest_feature_importance.csv")
file.exists("results/xgboost_global_shap_importance.csv")
file.exists("results/xgboost_local_shap_barishal_2025.csv")
file.exists("results/shap_correlation_results.csv")
