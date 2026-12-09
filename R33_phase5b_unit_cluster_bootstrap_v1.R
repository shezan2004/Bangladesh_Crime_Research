# ============================================================================
# R33 — PHASE 5B PAIRED UNIT-CLUSTER BOOTSTRAP SENSITIVITY AUDIT (VERSION 1)
#
# This is a NEW analysis of Phase 5B v2 row-level predictions.
# It is NOT a reproduction of the original / legacy Phase 5 bootstrap.
#
# Fixed design:
#   * 17 police units are resampled WITH replacement, with all 3 horizons
#     retained per sampled unit (paired Baseline/Extended observations).
#   * The SAME unit-resampling draw is used across models and test origins
#     within each bootstrap replicate, preserving pairing and repeated units.
#   * Each model-by-test-origin effect is Extended minus Baseline.
#   * 95% percentile confidence intervals (0.025, 0.975).
#   * Probability_Improvement is an EMPIRICAL BOOTSTRAP FRACTION,
#     NOT a p-value and NOT a Bayesian posterior probability:
#       MAE, RMSE:    fraction(effect < 0)
#       Spearman, Risk Ratio, Error Capture: fraction(effect > 0)
#   * "Pooled" effects are the UNWEIGHTED MEAN of the two test-origin effects,
#     computed for each replicate using its shared unit draw.
#   * Only 17 unit clusters and two out-of-time origins: exploratory
#     uncertainty sensitivity, NOT definitive statistical inference.
#
# SAFETY:
#   - No forecasting model is trained or executed.
#   - No legacy Phase 5 files are read for method inference or overwritten.
#   - Phase 5B v2 outputs are read-only.
#   - New outputs are written ONLY to a new versioned directory.
#   - Abort if that directory already exists; do not overwrite.
# ============================================================================

project_dir <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
in_dir <- file.path(project_dir, "results", "phase5b_reconstruction_v2")
out_dir <- file.path(project_dir, "results", "phase5b_uncertainty_v1")

B <- 5000L
seed <- 20261209L
confidence <- 0.95
tolerance <- 1e-8
models_expected <- c("SARIMA", "Random_Forest", "XGBoost")
metrics_names <- c(
  "MAE_Difference", "RMSE_Difference", "Spearman_Difference",
  "Risk_Ratio_Difference", "Error_Capture_Difference"
)

cat("\n========================================================\n")
cat("R33 — PHASE 5B PAIRED UNIT-CLUSTER BOOTSTRAP\n")
cat("========================================================\n")
cat("NEW EXPERIMENT; NOT ORIGINAL PHASE 5 REPRODUCTION\n")
cat("Input:", in_dir, "\n")
cat("New output:", out_dir, "\n")
cat("Resamples:", B, "| Seed:", seed, "\n")

input_files <- c(
  "phase5b_row_level_risk_scores.csv",
  "phase5b_fold_metrics.csv",
  "phase5b_paired_differences.csv",
  "phase5b_temporal_audit.csv"
)
input_paths <- file.path(in_dir, input_files)

if (!all(file.exists(input_paths))) {
  stop(
    "Missing Phase 5B v2 input(s): ",
    paste(input_files[!file.exists(input_paths)], collapse = ", "),
    "\nNO RESULTS WRITTEN."
  )
}
if (file.exists(out_dir) || dir.exists(out_dir)) {
  stop(
    "Output directory already exists. Refusing overwrite: ", out_dir,
    "\nNO RESULTS WRITTEN."
  )
}
if (B < 1000L || !is.finite(B)) stop("Invalid bootstrap repetition count")

read_csv <- function(path) {
  utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
}
scores <- read_csv(input_paths[1])
saved_metrics <- read_csv(input_paths[2])
saved_paired <- read_csv(input_paths[3])
temporal <- read_csv(input_paths[4])

required_score_columns <- c(
  "Test_Origin", "Model", "Unit", "Horizon", "Forecast_Date",
  "Actual_Error", "Baseline_Risk", "Extended_Risk",
  "Max_Training_Origin", "Max_Training_Forecast_Date"
)
missing_score_columns <- setdiff(required_score_columns, names(scores))
if (length(missing_score_columns)) {
  stop("Missing score columns: ",
       paste(missing_score_columns, collapse = ", "))
}

required_paired_columns <- c(
  "Test_Origin", "Model", metrics_names
)
missing_paired_columns <- setdiff(required_paired_columns, names(saved_paired))
if (length(missing_paired_columns)) {
  stop("Missing paired columns: ",
       paste(missing_paired_columns, collapse = ", "))
}

required_temporal_columns <- c(
  "Test_Origin", "Model", "Test_N", "Train_N",
  "Latest_Training_Forecast_Date", "Strictly_Past"
)
missing_temporal <- setdiff(required_temporal_columns, names(temporal))
if (length(missing_temporal)) {
  stop("Missing temporal-audit columns: ",
       paste(missing_temporal, collapse = ", "))
}

# Preserve ISO keys for matching; use Date only in explicit comparisons.
scores$Test_Origin <- as.character(scores$Test_Origin)
scores$Model <- trimws(as.character(scores$Model))
scores$Unit <- trimws(as.character(scores$Unit))
scores$Horizon <- as.integer(scores$Horizon)

for (nm in c("Actual_Error", "Baseline_Risk", "Extended_Risk")) {
  scores[[nm]] <- as.numeric(scores[[nm]])
}

origin_date <- as.Date(scores$Test_Origin)
forecast_date <- as.Date(scores$Forecast_Date)
train_origin_date <- as.Date(scores$Max_Training_Origin)
train_target_date <- as.Date(scores$Max_Training_Forecast_Date)

if (
  anyNA(scores[, required_score_columns]) ||
  anyNA(origin_date) || anyNA(forecast_date) ||
  anyNA(train_origin_date) || anyNA(train_target_date)
) stop("Missing or invalid Phase 5B scoring data")

if (
  any(!is.finite(scores$Actual_Error)) ||
  any(!is.finite(scores$Baseline_Risk)) ||
  any(!is.finite(scores$Extended_Risk)) ||
  any(scores$Actual_Error < 0) ||
  any(scores$Baseline_Risk < 0) ||
  any(scores$Extended_Risk < 0)
) stop("Nonfinite or negative actual errors/risk scores")

if (
  any(train_origin_date >= origin_date) ||
  any(train_target_date >= origin_date) ||
  any(forecast_date <= origin_date)
) stop("TRAINING OR FORECAST DATE LEAKAGE CHECK FAILED")

if (any(scores$Horizon < 1L)) stop("Invalid horizon")
date_index <- function(x) {
  12L * as.integer(format(x, "%Y")) + as.integer(format(x, "%m"))
}
if (any(date_index(forecast_date) - date_index(origin_date) !=
        scores$Horizon)) {
  stop("Horizon/forecast-date mismatch")
}

if (anyDuplicated(scores[, c(
  "Test_Origin", "Model", "Unit", "Horizon"
)])) {
  stop("Duplicate row-level test key detected")
}

model_labels <- sort(unique(scores$Model))
if (!setequal(model_labels, models_expected)) {
  stop("Model labels do not match expected 3-model design")
}

origins <- sort(unique(scores$Test_Origin))
if (length(origins) != 2L || anyNA(as.Date(origins))) {
  stop("Expected precisely two ISO-8601 test origins")
}

unit_levels <- sort(unique(scores$Unit))
horizons <- sort(unique(scores$Horizon))

if (length(unit_levels) != 17L || !identical(horizons, 1:3)) {
  stop("Unexpected police-unit or forecast-horizon coverage")
}

expected_n <- length(origins) * length(models_expected) *
  length(unit_levels) * length(horizons)
if (nrow(scores) != expected_n || expected_n != 306L) {
  stop("Expected 306 row-level risk scores")
}

group_keys <- paste(scores$Test_Origin, scores$Model, sep = "|")
group_counts <- table(group_keys)
if (length(group_counts) != 6L || any(group_counts != 51L)) {
  stop("Each of the six model/origin groups must contain 51 rows")
}


# The response being predicted is model-specific absolute forecasting error.
# It should NOT be assumed equal across models for the same Unit/Horizon.
# Within each model, rows are uniquely paired by Unit/Horizon.

temporal$Strictly_Past <- as.logical(temporal$Strictly_Past)
if (
  nrow(temporal) != 6L ||
  anyNA(temporal$Strictly_Past) ||
  !all(temporal$Strictly_Past) ||
  !all(temporal$Test_N == 51L) ||
  any(as.Date(temporal$Latest_Training_Forecast_Date) >=
      as.Date(temporal$Test_Origin))
) stop("Saved temporal audit is invalid")

cat("\nINPUT VALIDATION: PASS\n")
cat("Test origins:", paste(origins, collapse = ", "), "\n")
cat("Police units:", length(unit_levels), "\n")
cat("Forecast horizons:", paste(horizons, collapse = ", "), "\n")
cat("Row-level scores:", nrow(scores), "\n")
cat("All historical training labels precede their test origin: PASS\n")

# ------------------------------------------------------------
# 1. REPRODUCE R32 v2 METRICS EXACTLY
# ------------------------------------------------------------

calc_metrics <- function(actual, risk, units, horizons) {
  n <- length(actual)
  if (n == 0L || n != length(risk) ||
      n != length(units) || n != length(horizons)) {
    stop("Invalid metric-group vector lengths")
  }
  if (
    anyNA(actual) || anyNA(risk) ||
    any(!is.finite(actual)) || any(!is.finite(risk))
  ) stop("Missing/nonfinite test metric input")

  k <- max(1L, ceiling(0.25 * n))
  # EXACT ranking definition in R32 v2.
  ordered <- order(-risk, units, horizons)
  top <- ordered[seq_len(k)]
  bottom <- ordered[(n - k + 1L):n]

  bottom_mean <- mean(actual[bottom])
  ratio <- if (
    !is.finite(bottom_mean) || bottom_mean <= 0
  ) NA_real_ else mean(actual[top]) / bottom_mean

  all_error <- sum(actual)
  capture <- if (
    !is.finite(all_error) || all_error <= 0
  ) NA_real_ else sum(actual[top]) / all_error

  safe_cor <- function(x, y, method) {
    if (stats::sd(x) == 0 || stats::sd(y) == 0) {
      return(NA_real_)
    }
    suppressWarnings(stats::cor(x, y, method = method))
  }

  c(
    MAE = mean(abs(actual - risk)),
    RMSE = sqrt(mean((actual - risk)^2)),
    Spearman = safe_cor(risk, actual, "spearman"),
    Risk_Ratio = ratio,
    Error_Capture = capture
  )
}

calc_delta <- function(z) {
  actual <- z$Actual_Error
  baseline <- calc_metrics(
    actual, z$Baseline_Risk, z$Unit, z$Horizon
  )
  extended <- calc_metrics(
    actual, z$Extended_Risk, z$Unit, z$Horizon
  )
  delta <- extended - baseline
  names(delta) <- metrics_names
  delta
}

# Sort each group identically and preserve Unit/Horizon pairing.
group_data <- list()
point_results <- list()
saved_paired$Test_Origin <- as.character(saved_paired$Test_Origin)
saved_paired$Model <- as.character(saved_paired$Model)

for (origin in origins) {
  for (model in models_expected) {
    key <- paste(origin, model, sep = "|")
    z <- scores[
      scores$Test_Origin == origin & scores$Model == model,
      ,
      drop = FALSE
    ]
    z <- z[order(z$Unit, z$Horizon), , drop = FALSE]

    if (nrow(z) != 51L) stop("Incomplete group: ", key)
    if (!setequal(z$Unit, unit_levels)) {
      stop("Unit mismatch in group: ", key)
    }
    if (any(table(z$Unit) != 3L)) {
      stop("Unit must have three horizons in group: ", key)
    }

    delta <- calc_delta(z)
    if (anyNA(delta) || any(!is.finite(delta))) {
      stop("Invalid original (unbootstrapped) effect: ", key)
    }

    saved_idx <- which(
      saved_paired$Test_Origin == origin &
      saved_paired$Model == model
    )
    if (length(saved_idx) != 1L) {
      stop("Missing or duplicate saved paired result: ", key)
    }

    saved_delta <- as.numeric(
      unlist(
        saved_paired[saved_idx, metrics_names, drop = FALSE],
        use.names = FALSE
      )
    )
    differences <- abs(delta - saved_delta)
    if (anyNA(differences) || any(differences > tolerance)) {
      print(data.frame(
        Metric = metrics_names,
        Recomputed = delta,
        Saved = saved_delta,
        Abs_Difference = differences
      ))
      stop("R32 v2 metric reproduction FAILED: ", key)
    }

    group_data[[key]] <- list(
      rows = z,
      index_by_unit = split(seq_len(nrow(z)), z$Unit)
    )
    point_results[[key]] <- delta
  }
}

cat("\nR32 v2 PAIRED-METRIC REPRODUCTION: PASS (all 6 x 5 values)\n")

# ------------------------------------------------------------
# 2. PAIRED UNIT-CLUSTER BOOTSTRAP
# ------------------------------------------------------------

set.seed(seed)
sampled_units <- replicate(
  B,
  sample(unit_levels, length(unit_levels), replace = TRUE),
  simplify = FALSE
)

# Pre-allocate all replicate effects; they are kept separate
# from the original Phase 5 results and from the R32 v2 point estimates.
bootstrap_by_group <- lapply(
  group_data,
  function(z) {
    ans <- matrix(
      NA_real_, nrow = B, ncol = length(metrics_names)
    )
    colnames(ans) <- metrics_names
    ans
  }
)

cat("\nBOOTSTRAP STARTED — PAIRED UNIT-CLUSTER DESIGN\n")
cat("One sampled police unit contributes all three horizons.\n")
cat("Same unit draw per replicate is shared across both origins/models.\n")

for (b in seq_len(B)) {
  unit_draw <- sampled_units[[b]]

  for (key in names(group_data)) {
    g <- group_data[[key]]
    row_indexes <- unlist(
      g$index_by_unit[unit_draw],
      use.names = FALSE
    )
    if (length(row_indexes) != 51L) {
      stop("Resample length mismatch in replicate ", b, " / ", key)
    }

    z <- g$rows[row_indexes, , drop = FALSE]
    bootstrap_by_group[[key]][b, ] <- calc_delta(z)
  }
}

cat("BOOTSTRAP REPLICATES GENERATED:", B, "\n")

# ------------------------------------------------------------
# 3. CONFIDENCE INTERVALS / EMPIRICAL DIRECTIONAL FRACTIONS
# ------------------------------------------------------------

improvement_direction <- function(metric) {
  if (metric %in% c("MAE_Difference", "RMSE_Difference")) {
    return("Lower")
  }
  return("Higher")
}

summary_one <- function(values, point, metric) {
  valid <- is.finite(values)
  n_valid <- sum(valid)
  n_invalid <- length(values) - n_valid

  if (n_valid < 0.95 * length(values)) {
    stop(
      "More than 5% invalid replicates for ", metric, ": ",
      n_valid, "/", length(values)
    )
  }

  v <- values[valid]
  alpha <- 1 - confidence
  bounds <- as.numeric(stats::quantile(
    v, probs = c(alpha / 2, 1 - alpha / 2),
    names = FALSE, na.rm = FALSE, type = 7
  ))

  lower_better <- improvement_direction(metric) == "Lower"
  p_improve <- if (lower_better) mean(v < 0) else mean(v > 0)

  data.frame(
    Metric = metric,
    Direction_Better = if (lower_better) "Lower" else "Higher",
    Point_Difference = as.numeric(point),
    Bootstrap_Mean = mean(v),
    CI_Lower = bounds[1],
    CI_Upper = bounds[2],
    CI_Includes_Zero = bounds[1] <= 0 && bounds[2] >= 0,
    Probability_Improvement = p_improve,
    Bootstrap_N_Requested = length(values),
    Bootstrap_N_Valid = n_valid,
    Bootstrap_N_Invalid = n_invalid,
    stringsAsFactors = FALSE
  )
}

fold_summaries <- list()
replicate_frames <- list()
for (key in names(group_data)) {
  split_key <- strsplit(key, "|", fixed = TRUE)[[1]]
  origin <- split_key[1]
  model <- split_key[2]

  mat <- bootstrap_by_group[[key]]
  point <- point_results[[key]]

  for (metric in metrics_names) {
    entry <- summary_one(
      mat[, metric], point[metric], metric
    )
    entry$Test_Origin <- origin
    entry$Model <- model
    fold_summaries[[length(fold_summaries) + 1L]] <- entry
  }

  replicate_frames[[length(replicate_frames) + 1L]] <- data.frame(
    Test_Origin = origin,
    Model = model,
    Bootstrap_Replicate = seq_len(B),
    mat,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

fold_summary <- do.call(rbind, fold_summaries)
replicates <- do.call(rbind, replicate_frames)

fold_summary <- fold_summary[, c(
  "Test_Origin", "Model", "Metric", "Direction_Better",
  "Point_Difference", "Bootstrap_Mean", "CI_Lower",
  "CI_Upper", "CI_Includes_Zero", "Probability_Improvement",
  "Bootstrap_N_Requested", "Bootstrap_N_Valid",
  "Bootstrap_N_Invalid"
), drop = FALSE]

# ------------------------------------------------------------
# 4. ACROSS-ORIGIN MEAN EFFECT, SHARED-UNIT BOOTSTRAP
#
# Important: this averages two OOT origins, not independent
# experimental repetitions. Shared unit draws respect repeated
# observation of police units across the two origins.
# ------------------------------------------------------------

pooled_summaries <- list()
for (model in models_expected) {
  key1 <- paste(origins[1], model, sep = "|")
  key2 <- paste(origins[2], model, sep = "|")

  m1 <- bootstrap_by_group[[key1]]
  m2 <- bootstrap_by_group[[key2]]
  pooled <- (m1 + m2) / 2

  pooled_point <- (
    point_results[[key1]] + point_results[[key2]]
  ) / 2

  for (metric in metrics_names) {
    entry <- summary_one(
      pooled[, metric], pooled_point[metric], metric
    )
    entry$Model <- model
    entry$Pooling <- "Unweighted mean of two origin-specific effects"
    pooled_summaries[[length(pooled_summaries) + 1L]] <- entry
  }
}

pooled_summary <- do.call(rbind, pooled_summaries)
pooled_summary <- pooled_summary[, c(
  "Model", "Pooling", "Metric", "Direction_Better",
  "Point_Difference", "Bootstrap_Mean", "CI_Lower",
  "CI_Upper", "CI_Includes_Zero", "Probability_Improvement",
  "Bootstrap_N_Requested", "Bootstrap_N_Valid",
  "Bootstrap_N_Invalid"
), drop = FALSE]

# ------------------------------------------------------------
# 5. PRINT MAIN RESULTS, THEN WRITE TO BRAND-NEW FOLDER
# ------------------------------------------------------------

cat("\n===== R33.1 — ORIGIN-SPECIFIC CLUSTER SENSITIVITY =====\n")
print(
  fold_summary[, c(
    "Test_Origin", "Model", "Metric", "Point_Difference",
    "CI_Lower", "CI_Upper", "CI_Includes_Zero",
    "Probability_Improvement", "Bootstrap_N_Invalid"
  )],
  row.names = FALSE, digits = 5
)

cat("\n===== R33.2 — TWO-ORIGIN AVERAGE SENSITIVITY =====\n")
print(
  pooled_summary[, c(
    "Model", "Metric", "Point_Difference",
    "CI_Lower", "CI_Upper", "CI_Includes_Zero",
    "Probability_Improvement", "Bootstrap_N_Invalid"
  )],
  row.names = FALSE, digits = 5
)

cat("\nORIGIN-SPECIFIC CIs INCLUDING ZERO:",
    sum(fold_summary$CI_Includes_Zero), "/",
    nrow(fold_summary), "\n")
cat("AVERAGED-EFFECT CIs INCLUDING ZERO:",
    sum(pooled_summary$CI_Includes_Zero), "/",
    nrow(pooled_summary), "\n")
cat("MAX INVALID REPLICATES PER EFFECT:",
    max(c(
      fold_summary$Bootstrap_N_Invalid,
      pooled_summary$Bootstrap_N_Invalid
    )), "\n")

# Pre-flight checks completed before writing files.
if (file.exists(out_dir) || dir.exists(out_dir)) {
  stop("Output directory appeared during computation; refusing overwrite")
}
if (!dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)) {
  stop("Could not create versioned output directory")
}

utils::write.csv(
  fold_summary,
  file.path(out_dir, "phase5b_origin_cluster_bootstrap_summary.csv"),
  row.names = FALSE
)
utils::write.csv(
  pooled_summary,
  file.path(out_dir, "phase5b_two_origin_cluster_bootstrap_summary.csv"),
  row.names = FALSE
)
utils::write.csv(
  replicates,
  file.path(out_dir, "phase5b_cluster_bootstrap_replicates.csv"),
  row.names = FALSE
)

readme <- c(
  "PHASE 5B — NEW PAIRED POLICE-UNIT-CLUSTER BOOTSTRAP SENSITIVITY (R33 v1)",
  "THIS IS NOT THE LEGACY PHASE 5 BOOTSTRAP AND CANNOT REPRODUCE IT.",
  paste("Input folder:", in_dir),
  paste("Source R version:", R.version.string),
  paste("Created system time:", Sys.time()),
  paste("Input CSV md5:",
        unname(tools::md5sum(input_paths[1]))),
  paste("Bootstrap seed:", seed),
  paste("Bootstrap replicates:", B),
  "Cluster = police unit; 17 units are sampled with replacement.",
  "All three horizons for a sampled unit are retained together.",
  "Within each replicate, the same unit draw is applied to all models and",
  "both test origins. Baseline and Extended remain row-wise paired.",
  "Every test-origin/model group contains 51 rows per replicate.",
  "The two-origin summary averages the two origin-specific differences.",
  "This average is exploratory because there are just two OOT origins.",
  "Metrics EXACTLY reproduce R32 v2 point formulas before resampling.",
  "Metrics: MAE, RMSE, Spearman, Top25/Bottom25 error ratio,",
  "and Top25 error capture. Higher Spearman, ratio, capture is better;",
  "lower MAE and RMSE is better.",
  "Top25 size = ceiling(0.25*n); stable tie break = Unit then Horizon.",
  "95% percentile CI uses quantile(type=7, probs=c(0.025,0.975)).",
  "Probability_Improvement = empirical fraction of valid bootstrap",
  "effects strictly in the favorable direction (ties count as no improvement).",
  "It is neither a statistical p-value nor a posterior probability.",
  "Nonfinite metric replicates are counted; more than 5% triggers an abort.",
  "Forecasting model provenance and legacy Phase 5/LOO generation are",
  "NOT verified by this secondary analysis.",
  "Only 17 possibly dependent police-unit clusters are available.",
  "No multiple-comparison correction: avoid strong significance claims.",
  "This is an exploratory cluster-based sensitivity analysis.",
  "Old Phase 4.2, old Phase 5 and Phase 5B v2 files remain untouched.",
  "No forecasting models were trained in R33."
)

writeLines(
  readme,
  file.path(out_dir, "README_methodology_and_limitations.txt"),
  useBytes = TRUE
)

cat("\n========================================================\n")
cat("R33 FINISHED SUCCESSFULLY\n")
cat("Only NEW output folder created:", out_dir, "\n")
cat("Origin-specific metric summaries:", nrow(fold_summary), "\n")
cat("Two-origin average metric summaries:", nrow(pooled_summary), "\n")
cat("Raw replicate rows:", nrow(replicates), "\n")
cat("Original Phase 4.2, legacy Phase 5, and Phase 5B v2 NOT MODIFIED\n")
cat("No forecasting model trained or legacy bootstrap reproduced\n")
cat("========================================================\n")
