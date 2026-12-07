# ============================================================
# PHASE 4.3 — UNIT-CLUSTERED STATISTICAL SENSITIVITY AUDIT
# Bangladesh Crime Forecasting | 17 Police Units
#
# READ-ONLY with respect to original data, scripts and models.
# Reads Phase 4.2 prediction output only.
# Writes new analysis outputs to a separate Phase 4.3 directory.
#
# Purpose:
#   1. Treat police unit as the resampling / comparison cluster.
#   2. Aggregate errors across the five origins within each unit.
#   3. Run an exploratory Friedman test across 17 unit-level blocks.
#   4. Run paired Wilcoxon tests with Holm correction.
#   5. Estimate unit-bootstrap confidence intervals for paired MAE
#      differences.
#   6. Run horizon-specific unit-level Friedman sensitivity tests.
#
# IMPORTANT:
#   This is a sensitivity analysis, not definitive population inference.
#   Police units may themselves be spatially or operationally dependent.
# ============================================================

cat("\nPHASE 4.3 — UNIT-CLUSTERED STATISTICAL SENSITIVITY AUDIT\n")

# 0. Paths
project_dir <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"

input_dir <- file.path(
  project_dir,
  "results",
  "phase4_2_historical_origin_robustness"
)

prediction_path <- file.path(
  input_dir,
  "phase4_2_historical_origin_predictions.csv"
)

out_dir <- file.path(
  project_dir,
  "results",
  "phase4_3_cluster_sensitivity_audit"
)

dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!file.exists(prediction_path)) {
  stop(
    "Phase 4.2 prediction file not found:\n",
    prediction_path
  )
}

# 1. Load Phase 4.2 predictions
pred <- read.csv(
  prediction_path,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

required_columns <- c(
  "Origin",
  "Unit",
  "Forecast_Date",
  "Horizon",
  "Model",
  "Actual",
  "Predicted"
)

if (!all(required_columns %in% names(pred))) {
  stop(
    "Missing required columns: ",
    paste(
      setdiff(required_columns, names(pred)),
      collapse = ", "
    )
  )
}

pred$Origin <- as.Date(pred$Origin)
pred$Forecast_Date <- as.Date(pred$Forecast_Date)
pred$Unit <- as.character(pred$Unit)
pred$Horizon <- as.integer(pred$Horizon)
pred$Actual <- as.numeric(pred$Actual)
pred$Predicted <- as.numeric(pred$Predicted)

models <- c(
  "SARIMA",
  "Random_Forest",
  "XGBoost",
  "Seasonal_Naive"
)

expected_origins <- as.Date(c(
  "2023-12-01",
  "2024-06-01",
  "2024-12-01",
  "2025-06-01",
  "2025-12-01"
))

if (nrow(pred) != 1020L) {
  stop("Expected 1,020 prediction rows; found ", nrow(pred))
}

if (length(unique(pred$Origin)) != 5L ||
    !identical(sort(unique(pred$Origin)), expected_origins)) {
  stop("Unexpected forecast-origin coverage.")
}

if (length(unique(pred$Unit)) != 17L) {
  stop("Expected exactly 17 police units.")
}

if (!setequal(unique(pred$Model), models)) {
  stop("Unexpected model set.")
}

if (!setequal(unique(pred$Horizon), 1:3)) {
  stop("Expected forecast horizons 1, 2 and 3.")
}

missing_by_column <- vapply(
  pred[, required_columns, drop = FALSE],
  anyNA,
  logical(1)
)

if (any(missing_by_column)) {
  stop(
    "Missing values found in: ",
    paste(names(missing_by_column)[missing_by_column], collapse = ", ")
  )
}

if (any(!is.finite(pred$Actual)) ||
    any(!is.finite(pred$Predicted))) {
  stop("Non-finite actual or predicted values found.")
}

if (any(pred$Actual < 0)) {
  stop("Negative actual crime counts detected.")
}

# 2. Validate prediction keys and forecast dates
prediction_key <- paste(
  pred$Origin,
  pred$Unit,
  pred$Forecast_Date,
  pred$Model,
  sep = "|"
)

if (anyDuplicated(prediction_key)) {
  stop("Duplicate origin-unit-date-model prediction records.")
}

# Expected forecast date = origin plus the stated horizon.
origin_year <- as.integer(format(pred$Origin, "%Y"))
origin_month <- as.integer(format(pred$Origin, "%m"))

month_index <- (
  origin_year * 12L +
    origin_month - 1L +
    pred$Horizon
)

expected_year <- month_index %/% 12L
expected_month <- month_index %% 12L + 1L

expected_forecast_dates <- as.Date(
  sprintf(
    "%04d-%02d-01",
    expected_year,
    expected_month
  )
)

if (!all(pred$Forecast_Date == expected_forecast_dates)) {
  stop("Forecast_Date does not match Origin and Horizon.")
}

# Each model must evaluate the same actual for a given
# origin-unit-forecast-date combination.
pred$Actual_Key <- paste(
  pred$Origin,
  pred$Unit,
  pred$Forecast_Date,
  sep = "|"
)

actual_check <- aggregate(
  Actual ~ Actual_Key,
  data = pred,
  FUN = function(x) length(unique(x))
)

if (any(actual_check$Actual != 1L)) {
  stop("Actual values differ across models for the same target.")
}

if (!all(table(pred$Model) == 255L)) {
  stop("Expected 255 predictions per model.")
}

cat("INPUT AUDIT PASSED: 1,020 predictions; 5 origins; 17 units; 4 models.\n")

# 3. Calculate absolute errors
pred$Abs_Error <- abs(
  pred$Predicted - pred$Actual
)

# 4. Overall descriptive metrics
overall_metrics <- do.call(
  rbind,
  lapply(models, function(m) {
    z <- pred[pred$Model == m, ]

    data.frame(
      Model = m,
      N = nrow(z),
      MAE = mean(z$Abs_Error),
      RMSE = sqrt(mean((z$Predicted - z$Actual)^2)),
      WAPE = 100 * sum(z$Abs_Error) / sum(abs(z$Actual)),
      Signed_Bias_Percent =
        100 * sum(z$Predicted - z$Actual) /
        sum(abs(z$Actual))
    )
  })
)

overall_metrics <- overall_metrics[
  order(overall_metrics$MAE),
]

write.csv(
  overall_metrics,
  file.path(out_dir, "phase4_3_overall_descriptive_metrics.csv"),
  row.names = FALSE
)

# 5. Aggregate errors within each police unit.
# Each unit contributes one paired MAE value per model,
# averaging its errors across all five origins and horizons.
unit_model_mae <- aggregate(
  Abs_Error ~ Unit + Model,
  data = pred,
  FUN = mean
)

unit_wide <- reshape(
  unit_model_mae,
  idvar = "Unit",
  timevar = "Model",
  direction = "wide"
)

model_columns <- paste0("Abs_Error.", models)

if (!all(model_columns %in% names(unit_wide))) {
  stop("Could not construct the complete unit-by-model matrix.")
}

unit_wide <- unit_wide[
  order(unit_wide$Unit),
  c("Unit", model_columns)
]

rownames(unit_wide) <- NULL

if (nrow(unit_wide) != 17L ||
    anyNA(unit_wide[, model_columns])) {
  stop("Expected 17 complete unit-level blocks.")
}

names(unit_wide) <- c(
  "Unit",
  paste0(models, "_MAE")
)

write.csv(
  unit_model_mae,
  file.path(out_dir, "phase4_3_unit_model_mae_long.csv"),
  row.names = FALSE
)

write.csv(
  unit_wide,
  file.path(out_dir, "phase4_3_unit_model_mae_wide.csv"),
  row.names = FALSE
)

# 6. Exploratory unit-clustered Friedman test
friedman_matrix <- as.matrix(
  unit_wide[, paste0(models, "_MAE"), drop = FALSE]
)

colnames(friedman_matrix) <- models

friedman_result <- stats::friedman.test(
  friedman_matrix
)

friedman_output <- c(
  "UNIT-CLUSTERED EXPLORATORY FRIEDMAN TEST",
  "Block = police unit.",
  "Outcome = each unit's mean absolute error aggregated across",
  "the five forecast origins and three forecast horizons.",
  "The 17 units may still have spatial or operational dependence.",
  "",
  capture.output(print(friedman_result))
)

writeLines(
  friedman_output,
  file.path(out_dir, "phase4_3_unit_clustered_friedman.txt")
)

# 7. Paired Wilcoxon tests with Holm correction
pair_list <- combn(models, 2, simplify = FALSE)

pairwise_results <- do.call(
  rbind,
  lapply(pair_list, function(pair) {
    a <- unit_wide[[paste0(pair[1], "_MAE")]]
    b <- unit_wide[[paste0(pair[2], "_MAE")]]

    wt <- stats::wilcox.test(
      a,
      b,
      paired = TRUE,
      exact = FALSE
    )

    data.frame(
      Model_1 = pair[1],
      Model_2 = pair[2],
      N_Units = length(a),
      Mean_MAE_Difference_Model1_Minus_Model2 = mean(a - b),
      Median_MAE_Difference_Model1_Minus_Model2 = median(a - b),
      P_Value = wt$p.value
    )
  })
)

pairwise_results$P_Value_Holm <- stats::p.adjust(
  pairwise_results$P_Value,
  method = "holm"
)

write.csv(
  pairwise_results,
  file.path(out_dir, "phase4_3_unit_clustered_pairwise_wilcoxon.csv"),
  row.names = FALSE
)

# 8. Paired unit-cluster bootstrap confidence intervals
# Positive difference means Model 1 has higher MAE than Model 2.
# Resampling unit rows preserves all observations within a sampled unit.
set.seed(123L)

bootstrap_repetitions <- 20000L

bootstrap_results <- do.call(
  rbind,
  lapply(pair_list, function(pair) {
    a <- unit_wide[[paste0(pair[1], "_MAE")]]
    b <- unit_wide[[paste0(pair[2], "_MAE")]]

    differences <- a - b

    boot_means <- replicate(
      bootstrap_repetitions,
      mean(
        sample(
          differences,
          size = length(differences),
          replace = TRUE
        )
      )
    )

    ci <- stats::quantile(
      boot_means,
      probs = c(0.025, 0.975),
      names = FALSE
    )

    data.frame(
      Model_1 = pair[1],
      Model_2 = pair[2],
      N_Units = length(differences),
      Mean_Difference = mean(differences),
      CI_95_Lower = ci[1],
      CI_95_Upper = ci[2],
      Bootstrap_Repetitions = bootstrap_repetitions
    )
  })
)

write.csv(
  bootstrap_results,
  file.path(out_dir, "phase4_3_unit_cluster_bootstrap_ci.csv"),
  row.names = FALSE
)

# 9. Unit-level model winners
error_matrix <- as.matrix(
  unit_wide[, paste0(models, "_MAE"), drop = FALSE]
)

colnames(error_matrix) <- models

unit_winners <- data.frame(
  Unit = unit_wide$Unit,
  Best_MAE = apply(error_matrix, 1, min),
  Best_Model = apply(
    error_matrix,
    1,
    function(x) {
      paste(
        names(x)[x == min(x)],
        collapse = ";"
      )
    }
  ),
  stringsAsFactors = FALSE
)

write.csv(
  unit_winners,
  file.path(out_dir, "phase4_3_unit_model_winners.csv"),
  row.names = FALSE
)

# 10. Horizon-specific unit-clustered Friedman sensitivity tests
horizon_results <- do.call(
  rbind,
  lapply(sort(unique(pred$Horizon)), function(h) {
    z <- pred[pred$Horizon == h, ]

    long_h <- aggregate(
      Abs_Error ~ Unit + Model,
      data = z,
      FUN = mean
    )

    wide_h <- reshape(
      long_h,
      idvar = "Unit",
      timevar = "Model",
      direction = "wide"
    )

    cols_h <- paste0("Abs_Error.", models)

    wide_h <- wide_h[
      order(wide_h$Unit),
      c("Unit", cols_h)
    ]

    mat_h <- as.matrix(
      wide_h[, cols_h, drop = FALSE]
    )

    colnames(mat_h) <- models

    ft <- stats::friedman.test(mat_h)

    data.frame(
      Horizon = h,
      N_Units = nrow(mat_h),
      Friedman_Chi_Squared = unname(ft$statistic),
      Degrees_of_Freedom = unname(ft$parameter),
      P_Value = ft$p.value
    )
  })
)

write.csv(
  horizon_results,
  file.path(out_dir, "phase4_3_horizon_clustered_friedman.csv"),
  row.names = FALSE
)

# 11. Final report
summary_lines <- c(
  "PHASE 4.3 — UNIT-CLUSTERED STATISTICAL SENSITIVITY AUDIT",
  "",
  paste("Prediction rows:", nrow(pred)),
  paste("Forecast origins:", length(unique(pred$Origin))),
  paste("Police units:", length(unique(pred$Unit))),
  paste("Models:", length(unique(pred$Model))),
  paste("Bootstrap repetitions:", bootstrap_repetitions),
  "",
  "OVERALL DESCRIPTIVE METRICS:",
  capture.output(print(overall_metrics, row.names = FALSE)),
  "",
  "UNIT-CLUSTERED FRIEDMAN TEST:",
  capture.output(print(friedman_result)),
  "",
  "UNIT-CLUSTERED PAIRWISE WILCOXON TESTS:",
  capture.output(print(pairwise_results, row.names = FALSE)),
  "",
  "UNIT-CLUSTER BOOTSTRAP CONFIDENCE INTERVALS:",
  capture.output(print(bootstrap_results, row.names = FALSE)),
  "",
  "HORIZON-SPECIFIC UNIT-CLUSTERED FRIEDMAN TESTS:",
  capture.output(print(horizon_results, row.names = FALSE)),
  "",
  "INTERPRETATION LIMITATION:",
  paste(
    "These analyses are exploratory sensitivity analyses.",
    "Only 17 police-unit clusters are available, and units may",
    "have spatial or operational dependence. Do not interpret",
    "the p-values as definitive evidence of universal model superiority."
  ),
  "",
  "No model was trained.",
  "No original dataset, script, or model parameter file was modified.",
  "",
  paste("Output directory:", normalizePath(out_dir, winslash = "/", mustWork = FALSE))
)

writeLines(
  summary_lines,
  file.path(out_dir, "phase4_3_cluster_sensitivity_summary.txt")
)

cat("\n================ PHASE 4.3 RESULTS ================\n")
cat("\nOVERALL METRICS:\n")
print(overall_metrics, row.names = FALSE)

cat("\nUNIT-CLUSTERED FRIEDMAN TEST:\n")
print(friedman_result)

cat("\nPAIRWISE WILCOXON TESTS:\n")
print(pairwise_results, row.names = FALSE)

cat("\nUNIT-CLUSTER BOOTSTRAP CONFIDENCE INTERVALS:\n")
print(bootstrap_results, row.names = FALSE)

cat("\nHORIZON-SPECIFIC FRIEDMAN TESTS:\n")
print(horizon_results, row.names = FALSE)

cat("\nPHASE 4.3 COMPLETED.\n")
cat("No model was trained.\n")
cat("Original data, scripts and model parameters were not modified.\n")
cat("Output directory:\n")
cat(normalizePath(out_dir, winslash = "/", mustWork = FALSE), "\n")
