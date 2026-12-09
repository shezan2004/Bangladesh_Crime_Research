# =====================================================================
# R35 - PHASE 5B HORIZON-STRATIFIED PAIRED CLUSTER SENSITIVITY
#
# NEW EXPLORATORY ANALYSIS. NOT A REPRODUCTION OF LEGACY PHASE 5.
#
# Aim: quantify why Horizon 1 improves while Horizon 2 often worsens.
# Reuses ONLY previously saved Phase 5B v2 risk scores; no model training.
#
# Methods:
# - Two held-out origins (2025-06-01, 2025-12-01), 17 police units.
# - Three models x three horizons (9 horizon-specific effects).
# - Each effect = unweighted mean of two origin-specific effects,
#   always Extended minus Baseline.
# - Police unit resampled 5000 times, WITH replacement, 17 at a time.
# - Same resampled unit indices used for all models, origins, horizons.
# - 95% percentile bootstrap CIs for MAE and RMSE.
# - Exploratory Bonferroni intervals for a 12-contrast MAE family:
#     9 horizon MAE effects + 3 within-model (H1 minus H2) contrasts.
#   Confidence level = 1 - 0.05 / 12 = 99.58333%.
# - Improvement fraction = fraction of resamples with effect < 0.
#   This is NOT a p-value or posterior probability.
# - 17 potentially dependent geographical clusters and only 2 origins:
#   these CIs do NOT account for unseen future periods or spatial
#   dependence among police units.
#
# SAFETY:
# - No model training, bootstrap from legacy Phase 5, or overwrites.
# - Reads only existing Phase 5B v2 and R33 output CSVs.
# - Writes only to a fresh results/phase5b_horizon_sensitivity_v1 folder.
# - Aborts if the folder already exists.
# =====================================================================

local({

  project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  base_dir <- file.path(project, "results")
  in_dir <- file.path(base_dir, "phase5b_reconstruction_v2")
  r33_dir <- file.path(base_dir, "phase5b_uncertainty_v1")
  out_dir <- file.path(base_dir, "phase5b_horizon_sensitivity_v1")

  score_path <- file.path(in_dir, "phase5b_row_level_risk_scores.csv")
  paired_path <- file.path(in_dir, "phase5b_paired_differences.csv")
  pooled_path <- file.path(
    r33_dir, "phase5b_two_origin_cluster_bootstrap_summary.csv"
  )

  B <- 5000L
  seed <- 20261209L
  alpha <- 0.05
  family_size <- 12L
  conf_simultaneous <- 1 - alpha / family_size
  tolerance <- 1e-8

  cat("\n===========================================================\n")
  cat("R35 - PHASE 5B HORIZON-STRATIFIED CLUSTER SENSITIVITY\n")
  cat("===========================================================\n")
  cat("NEW EXPLORATORY ANALYSIS, NOT LEGACY PHASE 5 REPRODUCTION\n")
  cat("Input: ", score_path, "\n", sep = "")
  cat("Output: ", out_dir, "\n", sep = "")
  cat("Cluster bootstrap: ", B, " draws; seed ", seed, "\n", sep = "")
  cat("MAE family: ", family_size, " exploratory comparisons\n", sep = "")

  required_paths <- c(score_path, paired_path, pooled_path)
  if (!all(file.exists(required_paths))) {
    stop(
      "Missing input(s):\n",
      paste(required_paths[!file.exists(required_paths)], collapse = "\n")
    )
  }
  if (file.exists(out_dir) || dir.exists(out_dir)) {
    stop("Refusing to overwrite pre-existing output path: ", out_dir)
  }

  x <- read.csv(score_path, stringsAsFactors = FALSE, check.names = FALSE)
  paired <- read.csv(paired_path, stringsAsFactors = FALSE, check.names = FALSE)
  pooled <- read.csv(pooled_path, stringsAsFactors = FALSE, check.names = FALSE)

  required <- c(
    "Test_Origin", "Model", "Unit", "Horizon", "Forecast_Date",
    "Actual_Error", "Baseline_Risk", "Extended_Risk",
    "Max_Training_Origin", "Max_Training_Forecast_Date"
  )
  missing_fields <- setdiff(required, names(x))
  if (length(missing_fields)) {
    stop("Missing score columns: ", paste(missing_fields, collapse = ", "))
  }

  x$Test_Origin <- as.character(x$Test_Origin)
  x$Model <- trimws(as.character(x$Model))
  x$Unit <- trimws(as.character(x$Unit))
  x$Horizon <- as.integer(x$Horizon)
  for (nm in c("Actual_Error", "Baseline_Risk", "Extended_Risk")) {
    x[[nm]] <- as.numeric(x[[nm]])
  }

  if (nrow(x) != 306L || anyNA(x[, required])) {
    stop("Scoring table missing or incomplete")
  }
  if (any(!is.finite(as.matrix(x[
      , c("Actual_Error", "Baseline_Risk", "Extended_Risk")
  ])))) {
    stop("Non-finite numerical score")
  }
  if (any(x$Actual_Error < 0) ||
      any(x$Baseline_Risk < 0) ||
      any(x$Extended_Risk < 0)) {
    stop("Negative absolute error or risk score")
  }

  origin_date <- as.Date(x$Test_Origin)
  max_train_origin <- as.Date(x$Max_Training_Origin)
  max_train_target <- as.Date(x$Max_Training_Forecast_Date)
  forecast_date <- as.Date(x$Forecast_Date)

  if (anyNA(origin_date) ||
      anyNA(max_train_origin) ||
      anyNA(max_train_target) ||
      anyNA(forecast_date)) {
    stop("Date conversion failed")
  }
  if (any(max_train_origin >= origin_date) ||
      any(max_train_target >= origin_date) ||
      any(forecast_date <= origin_date)) {
    stop("Temporal leakage guard FAILED")
  }

  month_index <- function(z) {
    12L * as.integer(format(z, "%Y")) +
      as.integer(format(z, "%m"))
  }
  if (any(month_index(forecast_date) -
          month_index(origin_date) != x$Horizon)) {
    stop("Forecast date / horizon inconsistency")
  }

  origins <- sort(unique(x$Test_Origin))
  models <- c("SARIMA", "Random_Forest", "XGBoost")
  horizons <- 1:3
  units <- sort(unique(x$Unit))

  if (!identical(
      origins, c("2025-06-01", "2025-12-01")
  ) || !setequal(unique(x$Model), models) ||
      length(units) != 17L ||
      !identical(sort(unique(x$Horizon)), horizons)) {
    stop("Unexpected test-origins/models/units/horizons")
  }
  key <- paste(
    x$Test_Origin, x$Model, x$Unit, x$Horizon, sep = "|"
  )
  if (anyDuplicated(key)) stop("Duplicate score keys")
  if (any(table(x$Test_Origin, x$Model, x$Horizon) != 17L)) {
    stop("Each origin/model/horizon must have exactly 17 unit rows")
  }

  # Helper: produce one vector ordered identically by police unit.
  get_group <- function(origin, model, h) {
    z <- x[
      x$Test_Origin == origin &
      x$Model == model &
      x$Horizon == h,
      ,
      drop = FALSE
    ]
    idx <- match(units, z$Unit)
    if (nrow(z) != 17L || anyNA(idx)) {
      stop("Missing police unit: ", origin, "/", model, "/", h)
    }
    z <- z[idx, , drop = FALSE]
    if (!identical(z$Unit, units)) stop("Unit ordering mismatch")

    eb <- z$Actual_Error - z$Baseline_Risk
    ee <- z$Actual_Error - z$Extended_Risk
    list(
      abs_diff = abs(ee) - abs(eb),
      b_sq = eb^2,
      e_sq = ee^2
    )
  }

  # -----------------------------------------------------------------
  # R35.1: Reproduce R32/R33 point MAE & RMSE from the stratified rows.
  # -----------------------------------------------------------------

  cat("\n===== R35.1 - POINT-ESTIMATE RECONCILIATION =====\n")
  point_by_h <- list()
  pooled_model <- list()
  for (model in models) {
    origin_mae <- numeric(2L)
    origin_rmse <- numeric(2L)
    for (j in seq_along(origins)) {
      orig <- origins[j]
      origin_data <- x[
        x$Test_Origin == orig & x$Model == model,
        ,
        drop = FALSE
      ]
      eb <- origin_data$Actual_Error - origin_data$Baseline_Risk
      ee <- origin_data$Actual_Error - origin_data$Extended_Risk

      origin_mae[j] <- mean(abs(ee) - abs(eb))
      origin_rmse[j] <- sqrt(mean(ee^2)) - sqrt(mean(eb^2))

      idx <- which(
        as.character(paired$Test_Origin) == orig &
        as.character(paired$Model) == model
      )
      if (length(idx) != 1L) stop("Missing saved origin/model pair")

      saved <- c(
        as.numeric(paired$MAE_Difference[idx]),
        as.numeric(paired$RMSE_Difference[idx])
      )
      if (any(abs(c(origin_mae[j], origin_rmse[j]) - saved) >
              tolerance)) {
        stop("R32 metric reproduction FAILED: ", orig, "/", model)
      }
    }

    point_mae <- mean(origin_mae)
    point_rmse <- mean(origin_rmse)

    for (metric in c("MAE_Difference", "RMSE_Difference")) {
      saved_index <- which(
        as.character(pooled$Model) == model &
        as.character(pooled$Metric) == metric
      )
      if (length(saved_index) != 1L) {
        stop("Missing R33 pooled metric: ", model, "/", metric)
      }
      observed <- if (metric == "MAE_Difference") point_mae else point_rmse
      if (abs(observed - as.numeric(
          pooled$Point_Difference[saved_index]
      )) > tolerance) {
        stop("R33 pooled-point mismatch: ", model, "/", metric)
      }
    }
    pooled_model[[model]] <- c(
      MAE_Difference = point_mae,
      RMSE_Difference = point_rmse
    )
  }
  cat("R32 / R33 pooled effects: PASS (3 models x 2 metrics)\n")
  cat("All data and dates: PASS\n")

  # -----------------------------------------------------------------
  # R35.2: Paired police-unit bootstrap, reusing the same unit sample.
  # -----------------------------------------------------------------

  set.seed(seed)
  unit_draw <- matrix(
    sample.int(length(units), B * length(units), replace = TRUE),
    nrow = B,
    ncol = length(units)
  )

  sampled_mean <- function(z) {
    rowMeans(matrix(
      z[as.vector(unit_draw)],
      nrow = B,
      ncol = length(units)
    ))
  }

  # Pooled two-origin effects: MAE is the unweighted average of
  # origin-specific MAE differences; RMSE is computed separately per
  # origin and then averaged (it is NOT pooled before square-rooting).
  boot_mae <- list()
  boot_rmse <- list()
  point_mae <- list()
  point_rmse <- list()

  for (model in models) {
    for (h in horizons) {
      k <- paste(model, h, sep = "|")
      groups <- lapply(origins, get_group, model = model, h = h)

      pmae <- mean(vapply(
        groups, function(g) mean(g$abs_diff), numeric(1)
      ))
      prmse <- mean(vapply(groups, function(g) {
        sqrt(mean(g$e_sq)) - sqrt(mean(g$b_sq))
      }, numeric(1)))

      mae_draws <- 0.5 * (
        sampled_mean(groups[[1]]$abs_diff) +
        sampled_mean(groups[[2]]$abs_diff)
      )
      rmse_draws <- 0.5 * (
        sqrt(sampled_mean(groups[[1]]$e_sq)) -
        sqrt(sampled_mean(groups[[1]]$b_sq)) +
        sqrt(sampled_mean(groups[[2]]$e_sq)) -
        sqrt(sampled_mean(groups[[2]]$b_sq))
      )

      point_mae[[k]] <- pmae
      point_rmse[[k]] <- prmse
      boot_mae[[k]] <- mae_draws
      boot_rmse[[k]] <- rmse_draws
    }
  }
  cat("\nPaired police-unit cluster replicates:", B, "\n")
  cat("Same draws applied across origins, models, and horizons.\n")

  # MAE consistency: mean of horizon-specific effects must equal the
  # pooled 51-row MAE point effect, since each horizon has 17 units.
  for (model in models) {
    h_vals <- vapply(horizons, function(h) {
      point_mae[[paste(model, h, sep = "|")]]
    }, numeric(1))
    full_mae <- pooled_model[[model]]["MAE_Difference"]
    if (abs(mean(h_vals) - full_mae) > tolerance) {
      stop("Horizon vs all-horizon MAE reconciliation FAILED: ", model)
    }
  }
  cat("HORIZON-WEIGHTED MAE POINT RECONCILIATION: PASS\n")

  # -----------------------------------------------------------------
  # R35.3: percentile intervals and directional bootstrap fractions.
  # -----------------------------------------------------------------

  summary_effect <- function(effect, point, label) {
    if (length(effect) != B || any(!is.finite(effect))) {
      stop("Invalid bootstrap effect in ", label)
    }
    q95 <- as.numeric(quantile(
      effect, c(alpha / 2, 1 - alpha / 2), type = 7
    ))
    qsim <- as.numeric(quantile(
      effect,
      c(alpha / (2 * family_size),
        1 - alpha / (2 * family_size)),
      type = 7
    ))
    data.frame(
      Point_Difference = unname(point),
      Bootstrap_Mean = mean(effect),
      CI95_Lower = q95[1],
      CI95_Upper = q95[2],
      CI95_Includes_Zero = q95[1] <= 0 && q95[2] >= 0,
      CI_Bonf_Lower = qsim[1],
      CI_Bonf_Upper = qsim[2],
      CI_Bonf_Includes_Zero = qsim[1] <= 0 && qsim[2] >= 0,
      Bootstrap_Fraction_Effect_Negative = mean(effect < 0),
      Bootstrap_N = length(effect)
    )
  }

  mae_rows <- list()
  rmse_rows <- list()
  contrast_rows <- list()

  for (model in models) {
    for (h in horizons) {
      k <- paste(model, h, sep = "|")
      sm <- summary_effect(boot_mae[[k]], point_mae[[k]], k)
      sm$Model <- model
      sm$Horizon <- h
      mae_rows[[length(mae_rows) + 1L]] <- sm

      sr <- summary_effect(boot_rmse[[k]], point_rmse[[k]], k)
      sr$Model <- model
      sr$Horizon <- h
      rmse_rows[[length(rmse_rows) + 1L]] <- sr
    }

    k1 <- paste(model, 1L, sep = "|")
    k2 <- paste(model, 2L, sep = "|")
    d <- boot_mae[[k1]] - boot_mae[[k2]]
    p <- point_mae[[k1]] - point_mae[[k2]]
    s <- summary_effect(d, p, paste0(model, " H1-H2"))
    s$Model <- model
    s$Contrast <- "Horizon_1_minus_Horizon_2"
    contrast_rows[[length(contrast_rows) + 1L]] <- s
  }

  mae <- do.call(rbind, mae_rows)
  rmse <- do.call(rbind, rmse_rows)
  contrast <- do.call(rbind, contrast_rows)

  reorder <- function(z, identifying) {
    z[, c(
      identifying,
      "Point_Difference", "Bootstrap_Mean",
      "CI95_Lower", "CI95_Upper", "CI95_Includes_Zero",
      "CI_Bonf_Lower", "CI_Bonf_Upper", "CI_Bonf_Includes_Zero",
      "Bootstrap_Fraction_Effect_Negative", "Bootstrap_N"
    ), drop = FALSE]
  }

  mae <- reorder(mae, c("Model", "Horizon"))
  rmse <- reorder(rmse, c("Model", "Horizon"))
  contrast <- reorder(contrast, c("Model", "Contrast"))

  cat("\n===== R35.2 - TWO-ORIGIN MEAN MAE BY HORIZON =====\n")
  print(mae[, c(
    "Model", "Horizon", "Point_Difference",
    "CI95_Lower", "CI95_Upper", "CI95_Includes_Zero",
    "CI_Bonf_Lower", "CI_Bonf_Upper", "CI_Bonf_Includes_Zero",
    "Bootstrap_Fraction_Effect_Negative"
  )], row.names = FALSE, digits = 6)

  cat("\n===== R35.3 - DIRECT HORIZON 1 MINUS HORIZON 2 CONTRAST =====\n")
  print(contrast[, c(
    "Model", "Point_Difference",
    "CI95_Lower", "CI95_Upper", "CI95_Includes_Zero",
    "CI_Bonf_Lower", "CI_Bonf_Upper", "CI_Bonf_Includes_Zero",
    "Bootstrap_Fraction_Effect_Negative"
  )], row.names = FALSE, digits = 6)

  cat("\n===== R35.4 - TWO-ORIGIN MEAN RMSE BY HORIZON =====\n")
  print(rmse[, c(
    "Model", "Horizon", "Point_Difference",
    "CI95_Lower", "CI95_Upper", "CI95_Includes_Zero",
    "Bootstrap_Fraction_Effect_Negative"
  )], row.names = FALSE, digits = 6)

  cat("\n===== R35.5 - SUMMARY =====\n")
  cat("9 MAE horizon effects, 3 H1-H2 MAE contrasts.\n")
  cat("MAE intervals excluding zero at 95%: ",
      sum(!mae$CI95_Includes_Zero), "/9\n", sep = "")
  cat("MAE intervals excluding zero after Bonferroni: ",
      sum(!mae$CI_Bonf_Includes_Zero), "/9\n", sep = "")
  cat("H1-H2 contrasts excluding zero after Bonferroni: ",
      sum(!contrast$CI_Bonf_Includes_Zero), "/3\n", sep = "")

  # The 9/3 Bonferroni summary is a narrow, exploratory family
  # defined *after seeing* R34 horizon heterogeneity. It does NOT
  # provide confirmatory familywise error control for all prior analyses.
  # RMSE Bonferroni columns are saved for uniform structure only;
  # they do not form part of the 12-comparison MAE family.

  replicate_data <- data.frame(
    Bootstrap_Replicate = seq_len(B)
  )
  for (model in models) {
    for (h in horizons) {
      k <- paste(model, h, sep = "|")
      name <- paste0(model, "_H", h)
      replicate_data[[paste0(name, "_MAE")]] <- boot_mae[[k]]
      replicate_data[[paste0(name, "_RMSE")]] <- boot_rmse[[k]]
    }
  }

  # -----------------------------------------------------------------
  # 4. Write only to a new, never-overwritten, versioned directory.
  # -----------------------------------------------------------------

  if (file.exists(out_dir) || dir.exists(out_dir)) {
    stop("Output path appeared during analysis; refusing overwrite")
  }
  if (!dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)) {
    stop("Failed to create versioned output directory")
  }

  write.csv(mae, file.path(
    out_dir, "phase5b_horizon_mae_bootstrap.csv"
  ), row.names = FALSE)
  write.csv(contrast, file.path(
    out_dir, "phase5b_h1_vs_h2_mae_contrast.csv"
  ), row.names = FALSE)
  write.csv(rmse, file.path(
    out_dir, "phase5b_horizon_rmse_bootstrap.csv"
  ), row.names = FALSE)
  write.csv(replicate_data, file.path(
    out_dir, "phase5b_horizon_bootstrap_replicates.csv"
  ), row.names = FALSE)

  notes <- c(
    "PHASE 5B R35 V1 — HORIZON-STRATIFIED CLUSTER SENSITIVITY",
    "NEW exploratory post-hoc analysis. NOT legacy Phase 5 reproduction.",
    "Data: Phase 5B v2 risk scores, 306 rows, two fixed 2025 origins.",
    "There are 17 police units x 3 horizons x 3 models x 2 origins.",
    "Outcome: predicting the absolute error of each forecasting model",
    "in units of crime cases, NOT direct crime-count forecasting error.",
    paste0("Bootstrap repetitions: ", B, "; seed: ", seed),
    "Cluster: police unit, sampled with replacement.",
    "Each 17-unit sample is shared across all origins/models/horizons.",
    "Extended minus Baseline; negative error-score MAE/RMSE is favorable.",
    "Pooled effect = mean of the two fixed origin-specific effects.",
    "H1-minus-H2 MAE contrast compares estimator benefits by horizon.",
    "95% interval = bootstrap percentile with quantile(type=7).",
    "Exploratory MAE multiplicity family: 9 horizon MAE effects + ",
    "3 H1-H2 MAE contrasts = 12 post-hoc comparisons.",
    paste0("Bonferroni per-comparison confidence level: ",
           format(100 * conf_simultaneous, digits = 9), "%"),
    "Bonferroni CIs here do not correct for earlier exploratory",
    "analyses or non-prespecified choice of these comparisons.",
    "RMSE Bonferroni columns for display only, NOT part of MAE family.",
    "Fraction negative = fraction of bootstrap replicates favoring",
    "Extended for MAE/RMSE; NOT a p-value or posterior probability.",
    "Unit-cluster bootstrap conditions on the two observed origins.",
    "It does not estimate uncertainty over future time origins;",
    "17 police regions may have spatial dependence; only two OOT origins.",
    "No model retraining. Legacy Phase 5 and Phase 5B v2 unchanged.",
    paste0("Input score md5: ",
           unname(tools::md5sum(score_path))),
    paste0("R version: ", R.version.string)
  )
  writeLines(
    notes,
    file.path(out_dir, "README_design_and_limitations.txt"),
    useBytes = TRUE
  )

  cat("\n===========================================================\n")
  cat("R35 COMPLETE — NEW HORIZON SENSITIVITY OUTPUTS SAVED\n")
  cat("Output directory: ", out_dir, "\n", sep = "")
  cat("MAE horizon rows: ", nrow(mae), "\n", sep = "")
  cat("H1-H2 contrast rows: ", nrow(contrast), "\n", sep = "")
  cat("RMSE horizon rows: ", nrow(rmse), "\n", sep = "")
  cat("Bootstrap replicate rows: ", nrow(replicate_data), "\n",
      sep = "")
  cat("No forecasting model retrained, no original files modified.\n")
  cat("===========================================================\n")
})
