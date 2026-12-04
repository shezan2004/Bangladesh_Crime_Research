
# =========================================
# PART 5 - STEP 8.1
# FOUR-MODEL MAE COMPARISON
# =========================================

library(ggplot2)

# 1. Create validation comparison dataset
comparison_data <- data.frame(
  Model = c(
    "Seasonal Naive",
    "Random Forest",
    "XGBoost",
    "SARIMA"
  ),
  MAE = c(
    158.41,
    96.84,
    91.23,
    104.02
  ),
  RMSE = c(
    296.84,
    197.41,
    179.43,
    205.34
  )
)

# 2. Order models by MAE
comparison_data$Model <- factor(
  comparison_data$Model,
  levels = comparison_data$Model[
    order(comparison_data$MAE, decreasing = TRUE)
  ]
)

# 3. Create MAE comparison graph
p_mae <- ggplot(
  comparison_data,
  aes(x = Model, y = MAE, fill = Model)
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = sprintf("%.2f", MAE)),
    hjust = -0.15,
    size = 4
  ) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, 180),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Forecasting Model Performance Comparison",
    subtitle = "2024 Validation Period | 17 Police Units",
    x = NULL,
    y = "Mean Absolute Error (MAE)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "none"
  )

# 4. Display graph
print(p_mae)

# 5. Save graph
dir.create("figures", showWarnings = FALSE)

ggsave(
  "figures/model_comparison_mae.png",
  plot = p_mae,
  width = 10,
  height = 6,
  dpi = 300
)

# 6. Verify saved file
file.exists("figures/model_comparison_mae.png")



# =========================================
# SAVE MAE COMPARISON GRAPH
# =========================================

# 1. Create folder if necessary
dir.create("figures", showWarnings = FALSE)

# 2. Save graph in 300 DPI
ggplot2::ggsave(
  filename = "figures/model_comparison_mae.png",
  plot = p_mae,
  width = 10,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 3. Verify saved file
file.exists("figures/model_comparison_mae.png")

# 4. Display saved file location
normalizePath("figures/model_comparison_mae.png")



# =========================================
# PART 5 - STEP 8.2
# RMSE COMPARISON GRAPH
# =========================================

library(ggplot2)

p_rmse <- ggplot(
  comparison_data,
  aes(x = Model, y = RMSE, fill = Model)
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = sprintf("%.2f", RMSE)),
    hjust = -0.15,
    size = 4
  ) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, 330),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Forecasting Model RMSE Comparison",
    subtitle = "2024 Validation Period | 17 Police Units",
    x = NULL,
    y = "Root Mean Squared Error (RMSE)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "none"
  )

# Display graph
print(p_rmse)

# Save graph
ggsave(
  filename = "figures/model_comparison_rmse.png",
  plot = p_rmse,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Verify saved file
file.exists("figures/model_comparison_rmse.png")

file.exists("figures/model_comparison_mae.png")
file.exists("figures/model_comparison_rmse.png")