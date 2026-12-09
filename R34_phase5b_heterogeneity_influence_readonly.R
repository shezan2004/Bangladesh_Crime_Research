# ================================================================
# R34 — PHASE 5B ORIGIN/HORIZON HETEROGENEITY & INFLUENCE AUDIT
# Read-only audit of the already generated Phase 5B v2 risk scores.
#
# No new model fitting. No bootstrap. No file changes.
# No new source search. Prints results to the R Console only.
#
# Aims:
#   1. Verify R32/R33 published MAE and RMSE point differences.
#   2. Compare error improvements across forecast horizons (1,2,3).
#   3. Check whether improvements are dominated by a few police units.
#   4. Leave-one-police-unit-out (LOUO) origin-specific and
#      two-origin average sensitivity (NOT formal significance tests).
# ================================================================

local({

  project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  scores_file <- file.path(
    project, "results", "phase5b_reconstruction_v2",
    "phase5b_row_level_risk_scores.csv"
  )
  paired_file <- file.path(
    project, "results", "phase5b_reconstruction_v2",
    "phase5b_paired_differences.csv"
  )
  r33_file <- file.path(
    project, "results", "phase5b_uncertainty_v1",
    "phase5b_two_origin_cluster_bootstrap_summary.csv"
  )

  cat("\n========================================================\n")
  cat("R34 — PHASE 5B HETEROGENEITY / INFLUENCE AUDIT\n")
  cat("READ ONLY — EXISTING SCORES ONLY\n")
  cat("========================================================\n")

  inputs <- c(scores_file, paired_file, r33_file)
  if (!all(file.exists(inputs))) {
    stop("Missing source file(s):\n",
         paste(inputs[!file.exists(inputs)], collapse = "\n"),
         "\nNO PROJECT FILE MODIFIED.")
  }

  scores <- read.csv(scores_file, stringsAsFactors = FALSE,
                     check.names = FALSE)
  paired <- read.csv(paired_file, stringsAsFactors = FALSE,
                     check.names = FALSE)
  r33 <- read.csv(r33_file, stringsAsFactors = FALSE,
                  check.names = FALSE)

  required <- c(
    "Test_Origin", "Model", "Unit", "Horizon", "Forecast_Date",
    "Actual_Error", "Baseline_Risk", "Extended_Risk",
    "Max_Training_Origin", "Max_Training_Forecast_Date"
  )
  missing <- setdiff(required, names(scores))
  if (length(missing)) {
    stop("Missing score fields: ", paste(missing, collapse = ", "))
  }
  for (col in c("Actual_Error", "Baseline_Risk", "Extended_Risk")) {
    scores[[col]] <- as.numeric(scores[[col]])
  }
  scores$Test_Origin <- as.character(scores$Test_Origin)
  scores$Model <- as.character(scores$Model)
  scores$Unit <- as.character(scores$Unit)
  scores$Horizon <- as.integer(scores$Horizon)

  if (anyNA(scores[, required])) stop("NA detected in required score fields")
  if (any(!is.finite(as.matrix(scores[, c(
      "Actual_Error", "Baseline_Risk", "Extended_Risk"
  )])))) stop("Nonfinite score fields")
  if (any(as.Date(scores$Max_Training_Origin) >=
          as.Date(scores$Test_Origin)) ||
      any(as.Date(scores$Max_Training_Forecast_Date) >=
          as.Date(scores$Test_Origin))) {
    stop("Temporal leakage guard failed")
  }

  models <- c("SARIMA", "Random_Forest", "XGBoost")
  origins <- sort(unique(scores$Test_Origin))
  units <- sort(unique(scores$Unit))
  horizons <- sort(unique(scores$Horizon))

  if (nrow(scores) != 306L ||
      length(origins) != 2L ||
      length(units) != 17L ||
      !identical(horizons, 1:3) ||
      !setequal(unique(scores$Model), models)) {
    stop("Unexpected Phase 5B data dimensions / labels")
  }

  row_key <- paste(
    scores$Test_Origin, scores$Model, scores$Unit,
    scores$Horizon, sep = "|"
  )
  if (anyDuplicated(row_key)) stop("Duplicate score row keys")

  for (orig in origins) {
    for (model in models) {
      d <- scores[
        scores$Test_Origin == orig &
        scores$Model == model, , drop = FALSE
      ]
      if (nrow(d) != 51L ||
          any(table(d$Unit) != 3L) ||
          any(table(d$Horizon) != 17L)) {
        stop("Incomplete evaluation block: ", orig, " / ", model)
      }
    }
  }
  cat("INPUT VALIDATION: PASS\n")
  cat("Models: ", paste(models, collapse = ", "), "\n", sep = "")
  cat("Test origins: ", paste(origins, collapse = ", "), "\n", sep = "")
  cat("Units: ", length(units),
      " | Horizons: ", length(horizons),
      " | Scored rows: ", nrow(scores), "\n", sep = "")

  # Calculate exactly the error-score MAE/RMSE effects used by R32.
  delta <- function(d) {
    if (!nrow(d)) stop("Empty metric subset")
    ab <- d$Actual_Error - d$Baseline_Risk
    ae <- d$Actual_Error - d$Extended_Risk
    c(
      MAE_Difference = mean(abs(ae)) - mean(abs(ab)),
      RMSE_Difference =
        sqrt(mean(ae^2)) - sqrt(mean(ab^2))
    )
  }

  # 1. Independent point-estimate consistency check.
  cat("\n===== R34.1 — POINT-ESTIMATE REPRODUCTION =====\n")
  saved_r33_metrics <- c("MAE_Difference", "RMSE_Difference")
  max_r32_error <- 0
  max_r33_error <- 0

  for (model in models) {
    per_origin <- matrix(NA_real_, nrow = 2L, ncol = 2L)
    colnames(per_origin) <- saved_r33_metrics

    for (j in seq_along(origins)) {
      orig <- origins[j]
      d <- scores[
        scores$Model == model & scores$Test_Origin == orig, ,
        drop = FALSE
      ]
      actual_delta <- delta(d)
      idx <- which(paired$Model == model &
                   paired$Test_Origin == orig)
      if (length(idx) != 1L) {
        stop("Cannot find single R32 paired result: ",
             model, " / ", orig)
      }
      expected <- vapply(
        saved_r33_metrics,
        function(nm) as.numeric(paired[[nm]][idx]),
        numeric(1)
      )
      max_r32_error <- max(
        max_r32_error, abs(actual_delta - expected)
      )
      per_origin[j, ] <- actual_delta
    }

    pooled_delta <- colMeans(per_origin)

    for (metric in saved_r33_metrics) {
      idx <- which(r33$Model == model & r33$Metric == metric)
      if (length(idx) != 1L) {
        stop("Cannot find single R33 pooled result: ", model, " / ", metric)
      }
      max_r33_error <- max(
        max_r33_error,
        abs(pooled_delta[metric] - r33$Point_Difference[idx])
      )
    }
  }

  cat("Max R32 paired-effect discrepancy: ",
      format(max_r32_error, digits = 10), "\n", sep = "")
  cat("Max R33 pooled-point discrepancy: ",
      format(max_r33_error, digits = 10), "\n", sep = "")
  if (max_r32_error > 1e-8 || max_r33_error > 1e-8) {
    stop("Point estimate reproduction FAILED")
  }
  cat("R32 / R33 POINT-ESTIMATE REPRODUCTION: PASS\n")

  # 2. Horizon-level patterns.
  cat("\n===== R34.2 — HORIZON-SPECIFIC ERROR-SCORE EFFECTS =====\n")
  horizon_rows <- list()
  n <- 0L

  for (orig in origins) {
    for (model in models) {
      for (h in horizons) {
        d <- scores[
          scores$Test_Origin == orig &
          scores$Model == model &
          scores$Horizon == h, , drop = FALSE
        ]
        v <- delta(d)
        unit_diff <- abs(d$Actual_Error - d$Extended_Risk) -
          abs(d$Actual_Error - d$Baseline_Risk)
        n <- n + 1L
        horizon_rows[[n]] <- data.frame(
          Test_Origin = orig,
          Model = model,
          Horizon = h,
          N_Units = nrow(d),
          MAE_Difference = unname(v["MAE_Difference"]),
          RMSE_Difference = unname(v["RMSE_Difference"]),
          Units_MAE_Improved = sum(unit_diff < 0),
          Units_MAE_Worsened = sum(unit_diff > 0),
          Units_MAE_Tied = sum(unit_diff == 0)
        )
      }
    }
  }

  horizon_table <- do.call(rbind, horizon_rows)
  print(horizon_table, row.names = FALSE, digits = 6)

  # 3. Unit-level mean improvements across both test origins.
  cat("\n===== R34.3 — UNIT-LEVEL MAE INFLUENCE =====\n")
  unit_rows <- list()
  n <- 0L
  for (model in models) {
    for (u in units) {
      d <- scores[
        scores$Model == model & scores$Unit == u, ,
        drop = FALSE
      ]
      n <- n + 1L
      unit_rows[[n]] <- data.frame(
        Model = model,
        Unit = u,
        N = nrow(d),
        Avg_Absolute_Error_Change =
          mean(abs(d$Actual_Error - d$Extended_Risk) -
               abs(d$Actual_Error - d$Baseline_Risk))
      )
    }
  }

  unit_table <- do.call(rbind, unit_rows)

  unit_summary <- do.call(rbind, lapply(models, function(model) {
    d <- unit_table[unit_table$Model == model, ]
    x <- d$Avg_Absolute_Error_Change
    data.frame(
      Model = model,
      Units_Improved = sum(x < 0),
      Units_Worsened = sum(x > 0),
      Units_Tied = sum(x == 0),
      Median_Unit_MAE_Change = median(x),
      Min_Unit_MAE_Change = min(x),
      Max_Unit_MAE_Change = max(x)
    )
  }))
  print(unit_summary, row.names = FALSE, digits = 6)

  # 4. Leave-one-unit-out sensitivity on two-origin mean effect.
  #    This is a deterministic robustness check, not a new confidence interval.
  cat("\n===== R34.4 — LEAVE-ONE-POLICE-UNIT-OUT AUDIT =====\n")
  loo_rows <- list()
  n <- 0L

  for (model in models) {
    full_origin <- lapply(origins, function(orig) {
      delta(scores[
        scores$Model == model & scores$Test_Origin == orig, ,
        drop = FALSE
      ])
    })
    full_effect <- colMeans(do.call(rbind, full_origin))

    for (metric in saved_r33_metrics) {
      loo_values <- vapply(units, function(u) {
        vals <- lapply(origins, function(orig) {
          d <- scores[
            scores$Model == model &
            scores$Test_Origin == orig &
            scores$Unit != u, , drop = FALSE
          ]
          delta(d)[metric]
        })
        mean(unlist(vals))
      }, numeric(1))

      names(loo_values) <- units
      n <- n + 1L
      loo_rows[[n]] <- data.frame(
        Model = model,
        Metric = metric,
        Full_Two_Origin_Effect = unname(full_effect[metric]),
        LOO_Min = min(loo_values),
        LOO_Max = max(loo_values),
        NonImprovement_On_Removal = sum(loo_values >= 0),
        Most_Unfavorable_Removed_Unit = names(which.max(loo_values)),
        stringsAsFactors = FALSE
      )
    }
  }

  loo_summary <- do.call(rbind, loo_rows)
  print(loo_summary, row.names = FALSE, digits = 7)

  cat("\nINTERPRETATION:\n")
  cat("- Negative MAE/RMSE difference favors Extended.\n")
  cat("- A unit removal with non-negative effect overturns that\n")
  cat("  model/metric's favorable two-origin point difference.\n")
  cat("- Two test origins are not sufficient for time-generalization claims.\n")
  cat("- This is deterministic sensitivity, NOT statistical significance.\n")
  cat("- R33 percentile intervals are conditional on the observed origins\n")
  cat("  and the 17 resampled police units; multiple testing remains.\n")

  cat("\n========================================================\n")
  cat("R34 COMPLETE — READ ONLY\n")
  cat("NO MODEL TRAINED, NO BOOTSTRAP GENERATED, NO FILE MODIFIED\n")
  cat("========================================================\n")
})
