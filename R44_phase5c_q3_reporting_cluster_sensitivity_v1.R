# ========================================================================
# R44 -- PHASE 5C Q3 FINAL REPORTING AND CLUSTER SENSITIVITY (VERSION 1)
#
# An exploratory SECONDARY ANALYSIS of saved R43 outcomes and policies.
# Not a prospective study, not an additional test origin, not a formal
# independence claim and not a refitting of any forecasting model.
#
# 1. Check row-level values against R43 metric and comparison CSVs.
# 2. Reproduce MAE, RMSE, and Leave-One-Unit-Out directions.
# 3. Summarize all three prespecified policies as manuscript tables.
# 4. For the 17 police-unit clusters, bootstrap paired differences for:
#      Frozen - Baseline (primary)
#      Frozen - Always-Extended (secondary ablation)
#    Resample units WITH replacement; preserve their 3 horizons; use
#    the same unit draw across all 3 models/policies within a replicate.
# 5. Save a paper-ready figure and conservative interpretation notes.
#
# LIMITS: Exactly ONE fixed forecast origin with three target months.
# Confidence intervals are descriptive cluster-bootstrap sensitivity,
# conditional on the observed June-end/2026Q3 window. They do NOT
# incorporate uncertainty over time origins or spatially dependent
# police units. They are not confirmatory significance evidence.
#
# SAFETY: R43 and all earlier outputs are read-only. R44 writes only
# to results/phase5c_q3_reporting_sensitivity_v1 if it does not exist.
# ========================================================================

local({
  root <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  input_dir <- file.path(root, "results", "phase5c_q3_frozen_policy_eval_v1")
  output_dir <- file.path(root, "results", "phase5c_q3_reporting_sensitivity_v1")
  src <- c(
    scores = file.path(input_dir, "q3_row_level_error_risk_scores_and_actuals.csv"),
    metrics = file.path(input_dir, "q3_policy_metrics_by_model_scope.csv"),
    comparisons = file.path(input_dir, "q3_policy_paired_comparisons.csv"),
    loo = file.path(input_dir, "q3_leave_one_unit_out.csv"),
    provenance = file.path(input_dir, "q3_input_md5_manifest.csv")
  )
  B <- 5000L
  seed <- 20261209L
  tol <- 1e-8
  models <- c("SARIMA", "Random_Forest", "XGBoost")
  policies <- c(
    Baseline = "Baseline_Risk",
    Always_Extended = "Always_Extended_Risk",
    Frozen_Horizon_Aware = "Frozen_Horizon_Aware_Risk"
  )
  comparison_specs <- list(
    Frozen_minus_Baseline = c("Frozen_Horizon_Aware", "Baseline"),
    Frozen_minus_Extended = c("Frozen_Horizon_Aware", "Always_Extended")
  )
  horizons <- 1:3
  dates <- c("2026-07-01", "2026-08-01", "2026-09-01")

  cat("\n===========================================================\n")
  cat("R44 -- PHASE 5C Q3 REPORTING / UNIT-CLUSTER SENSITIVITY\n")
  cat("===========================================================\n")
  cat("ONE retrospective June-end 2026 origin, NOT prospective.\n")
  cat("Read-only input: ", input_dir, "\n", sep = "")
  cat("New output: ", output_dir, "\n", sep = "")
  cat("Bootstrap draws: ", B, "; seed: ", seed, "\n", sep = "")

  if (!all(file.exists(src))) {
    stop("Missing R43 input(s): ", paste(names(src)[!file.exists(src)], collapse = ", "))
  }
  if (file.exists(output_dir) || dir.exists(output_dir)) {
    stop("Output directory already exists; refusing overwrite: ", output_dir)
  }
  read_csv <- function(path) utils::read.csv(
    path, stringsAsFactors = FALSE, check.names = FALSE
  )
  x <- read_csv(src[["scores"]])
  archived_metrics <- read_csv(src[["metrics"]])
  archived_comparisons <- read_csv(src[["comparisons"]])
  archived_loo <- read_csv(src[["loo"]])
  manifest <- read_csv(src[["provenance"]])

  req <- c("Information_Cutoff_Month", "Unit", "Forecast_Date", "Horizon",
           "Model", "Predicted", "Actual_Crime_Cases",
           "Realized_Absolute_Forecast_Error", unname(policies))
  if (!all(req %in% names(x)) || nrow(x) != 153L) {
    stop("R43 risk score schema or row count changed")
  }
  x$Unit <- trimws(as.character(x$Unit))
  x$Model <- trimws(as.character(x$Model))
  x$Forecast_Date <- as.character(as.Date(x$Forecast_Date))
  x$Horizon <- as.integer(x$Horizon)
  for (col in c("Predicted", "Actual_Crime_Cases",
                "Realized_Absolute_Forecast_Error", unname(policies))) {
    x[[col]] <- as.numeric(x[[col]])
  }
  if (anyNA(x[, req, drop = FALSE])) stop("Missing required data")
  if (any(!is.finite(as.matrix(x[, c("Predicted", "Actual_Crime_Cases",
      "Realized_Absolute_Forecast_Error", unname(policies)), drop = FALSE])))) {
    stop("Nonfinite numeric values")
  }
  if (any(as.matrix(x[, c("Predicted", "Actual_Crime_Cases",
      "Realized_Absolute_Forecast_Error", unname(policies)), drop = FALSE]) < 0)) {
    stop("Negative count/risk/error value")
  }
  if (!setequal(unique(x$Model), models) ||
      !identical(sort(unique(x$Horizon)), horizons) ||
      !identical(sort(unique(x$Forecast_Date)), dates) ||
      !identical(unique(as.character(x$Information_Cutoff_Month)), "2026-06-01")) {
    stop("Unexpected model, horizon, target dates, or cutoff")
  }
  units <- sort(unique(x$Unit))
  if (length(units) != 17L ||
      any(table(x$Model, x$Horizon) != 17L) ||
      anyDuplicated(x[, c("Model", "Unit", "Horizon")]) ||
      any(x$Forecast_Date != dates[x$Horizon])) {
    stop("Incomplete/duplicated unit-horizon coverage")
  }
  # Same actual crime count per unit & horizon, across forecasting models.
  actual_key <- paste(x$Unit, x$Horizon, sep = "|")
  actual_spread <- tapply(x$Actual_Crime_Cases, actual_key,
                          function(z) max(z) - min(z))
  if (length(actual_spread) != 51L || any(actual_spread > tol)) {
    stop("Observed actual counts inconsistent across models")
  }
  if (max(abs(x$Realized_Absolute_Forecast_Error -
              abs(x$Predicted - x$Actual_Crime_Cases))) > tol) {
    stop("Realized absolute forecasting-error values inconsistent")
  }
  h1 <- x$Horizon == 1L
  if (any(abs(x$Frozen_Horizon_Aware_Risk[h1] -
              x$Always_Extended_Risk[h1]) > tol) ||
      any(abs(x$Frozen_Horizon_Aware_Risk[!h1] -
              x$Baseline_Risk[!h1]) > tol)) {
    stop("Frozen policy deviates from the specified H1-only gate")
  }
  if (nrow(archived_metrics) != 36L ||
      nrow(archived_comparisons) != 36L ||
      nrow(archived_loo) != 51L || nrow(manifest) < 5L) {
    stop("Saved R43 evaluation artifacts incomplete")
  }
  cat("\nR44.1 ROW / POLICY COVERAGE AND TARGET RECONCILIATION: PASS\n")
  cat("17 units x 3 horizons x 3 models = 153 error-risk predictions.\n")

  risk_metrics <- function(z, policy) {
    actual <- z$Realized_Absolute_Forecast_Error
    risk <- as.numeric(z[[policies[[policy]]]])
    c(
      MAE = mean(abs(actual - risk)),
      RMSE = sqrt(mean((actual - risk)^2)),
      Signed_Bias = mean(risk - actual)
    )
  }
  difference <- function(z, pair) {
    a <- risk_metrics(z, pair[1]); b <- risk_metrics(z, pair[2])
    c(Delta_MAE = unname(a["MAE"] - b["MAE"]),
      Delta_RMSE = unname(a["RMSE"] - b["RMSE"]))
  }
  scopes <- c("All_Horizons", "H1", "H2", "H3")
  metric_rows <- list()
  diff_rows <- list()
  largest_discrepancy <- 0

  for (model in models) {
    for (scope in scopes) {
      scope_filter <- if (scope == "All_Horizons") {
        rep(TRUE, nrow(x))
      } else {
        x$Horizon == as.integer(sub("H", "", scope))
      }
      z <- x[x$Model == model & scope_filter, , drop = FALSE]
      expected_n <- if (scope == "All_Horizons") 51L else 17L
      if (nrow(z) != expected_n) {
        stop("Incomplete metric scope: ", model, "/", scope)
      }
      for (pol in names(policies)) {
        calc <- risk_metrics(z, pol)
        saved_idx <- which(archived_metrics$Model == model &
                           archived_metrics$Scope == scope &
                           archived_metrics$Policy == pol)
        if (length(saved_idx) != 1L) stop("Missing saved metric scope")
        saved <- as.numeric(archived_metrics[saved_idx,
                          c("MAE", "RMSE", "Signed_Bias"), drop = TRUE])
        discrepancy <- max(abs(unname(calc) - saved))
        if (!is.finite(discrepancy)) stop("Invalid metric discrepancy")
        largest_discrepancy <- max(largest_discrepancy, discrepancy)
        metric_rows[[length(metric_rows) + 1L]] <- data.frame(
          Model = model, Scope = scope, Policy = pol,
          MAE = unname(calc["MAE"]), RMSE = unname(calc["RMSE"]),
          Signed_Bias = unname(calc["Signed_Bias"]),
          stringsAsFactors = FALSE
        )
      }
      for (cmp in names(comparison_specs)) {
        calc <- difference(z, comparison_specs[[cmp]])
        saved_idx <- which(archived_comparisons$Model == model &
                           archived_comparisons$Scope == scope &
                           archived_comparisons$Comparison == cmp)
        if (length(saved_idx) != 1L) stop("Missing saved paired difference")
        saved <- as.numeric(archived_comparisons[saved_idx,
                        c("Delta_MAE", "Delta_RMSE"), drop = TRUE])
        discrepancy <- max(abs(unname(calc) - saved))
        if (!is.finite(discrepancy)) stop("Invalid difference discrepancy")
        largest_discrepancy <- max(largest_discrepancy, discrepancy)
        diff_rows[[length(diff_rows) + 1L]] <- data.frame(
          Model = model, Scope = scope, Comparison = cmp,
          Delta_MAE = unname(calc["Delta_MAE"]),
          Delta_RMSE = unname(calc["Delta_RMSE"]),
          stringsAsFactors = FALSE
        )
      }
    }
  }
  if (largest_discrepancy > tol) {
    stop("R43 metric reproduction failed: ", largest_discrepancy)
  }
  metric_table <- do.call(rbind, metric_rows)
  diff_table <- do.call(rbind, diff_rows)
  cat("\nR44.2 R43 MAE / RMSE / BIAS REPRODUCTION: PASS\n")
  cat("Max metric discrepancy: ", format(largest_discrepancy,
      digits = 12), "\n", sep = "")

  # Validate 51 saved Leave-One-Unit-Out comparisons.
  loo_max_delta <- 0
  for (model in models) {
    for (u in units) {
      z <- x[x$Model == model & x$Unit != u, , drop = FALSE]
      val <- difference(z, comparison_specs[["Frozen_minus_Baseline"]])
      saved_idx <- which(archived_loo$Model == model &
                         archived_loo$Removed_Unit == u)
      if (length(saved_idx) != 1L) stop("Missing LOO unit: ", model, "/", u)
      original <- as.numeric(archived_loo[saved_idx,
                      c("Delta_MAE", "Delta_RMSE"), drop = TRUE])
      loo_max_delta <- max(loo_max_delta, abs(unname(val) - original))
    }
  }
  if (loo_max_delta > tol) stop("Saved R43 LOO scores mismatch")
  cat("R44.3 SAVED LOO METRICS REPRODUCED: PASS (51/51)\n")

  cat("\n===== R44.4 -- R43 MANUSCRIPT-READY POLICY ABLATION =====\n")
  print(metric_table[metric_table$Scope == "All_Horizons",
        c("Model", "Policy", "MAE", "RMSE", "Signed_Bias")],
        row.names = FALSE, digits = 7)
  cat("\n===== R44.5 -- DIRECT POLICY COMPARISONS =====\n")
  print(diff_table[diff_table$Scope == "All_Horizons", ],
        row.names = FALSE, digits = 7)

  # Cluster bootstrap: the same resampled 17 police-unit indices are used
  # across all models and all comparisons within a replicate. This is a
  # single-origin sensitivity, NOT repeated independent temporal validation.
  groups <- lapply(models, function(model) {
    d <- x[x$Model == model, , drop = FALSE]
    d <- d[order(d$Unit, d$Horizon), , drop = FALSE]
    if (!identical(sort(unique(d$Unit)), units) ||
        any(table(d$Unit) != 3L)) stop("Incomplete bootstrap unit block")
    list(data = d, row_ids = split(seq_len(nrow(d)), d$Unit))
  })
  names(groups) <- models
  set.seed(seed)
  draws <- replicate(B, sample(units, 17L, replace = TRUE), simplify = FALSE)
  cat("\nBOOTSTRAP STARTED -- 5000 SHARED PAIRED UNIT-CLUSTER DRAWS\n")

  records <- list()
  kk <- 0L
  for (model in models) {
    g <- groups[[model]]
    for (cmp in names(comparison_specs)) {
      pair <- comparison_specs[[cmp]]
      point <- difference(g$data, pair)
      boot <- matrix(NA_real_, nrow = B, ncol = 2L,
                     dimnames = list(NULL, c("Delta_MAE", "Delta_RMSE")))
      for (b in seq_len(B)) {
        z_ids <- unlist(g$row_ids[draws[[b]]], use.names = FALSE)
        if (length(z_ids) != 51L) stop("Bootstrap unit draw mismatch")
        boot[b, ] <- difference(g$data[z_ids, , drop = FALSE], pair)
      }
      for (metric in colnames(boot)) {
        vals <- boot[, metric]
        if (any(!is.finite(vals))) stop("Invalid bootstrap values")
        ci <- as.numeric(stats::quantile(vals, c(0.025, 0.975),
                                          names = FALSE, type = 7))
        kk <- kk + 1L
        records[[kk]] <- data.frame(
          Model = model, Comparison = cmp, Metric = metric,
          Point_Difference = unname(point[metric]),
          Bootstrap_Mean = mean(vals), CI95_Lower = ci[1],
          CI95_Upper = ci[2],
          CI95_Includes_Zero = ci[1] <= 0 && ci[2] >= 0,
          Bootstrap_Fraction_Improved = mean(vals < 0),
          N_Clusters = 17L, Bootstrap_N = B,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  bootstrap_table <- do.call(rbind, records)
  cat("\n===== R44.6 -- CONDITIONAL CLUSTER-BOOTSTRAP SENSITIVITY =====\n")
  print(bootstrap_table, row.names = FALSE, digits = 7)
  cat("CAUTION: one origin; 17 possible spatially dependent police units.\n")
  cat("These 95% percentile intervals are exploratory, NOT p-values.\n")

  # Publish-ready horizon comparison: only three rows per model, clearly
  # showing exact H2/H3 ties to Baseline by design.
  horizon_deltas <- diff_table[
    diff_table$Comparison == "Frozen_minus_Baseline" &
    diff_table$Scope %in% c("H1", "H2", "H3"),
    c("Model", "Scope", "Delta_MAE", "Delta_RMSE"), drop = FALSE]
  if (nrow(horizon_deltas) != 9L ||
      any(abs(horizon_deltas$Delta_MAE[horizon_deltas$Scope != "H1"]) > tol)) {
    stop("H2/H3 baseline equality failed")
  }

  # All validation/analysis done; create a never-overwritten output folder.
  if (file.exists(output_dir) || dir.exists(output_dir)) {
    stop("Output appeared during run; refusing overwrite")
  }
  if (!dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
    stop("Could not create output folder")
  }
  utils::write.csv(metric_table,
    file.path(output_dir, "table_policy_mae_rmse_bias.csv"), row.names = FALSE)
  utils::write.csv(diff_table,
    file.path(output_dir, "table_policy_paired_differences.csv"), row.names = FALSE)
  utils::write.csv(horizon_deltas,
    file.path(output_dir, "table_horizon_effects.csv"), row.names = FALSE)
  utils::write.csv(bootstrap_table,
    file.path(output_dir, "table_exploratory_unit_cluster_ci.csv"), row.names = FALSE)
  utils::write.csv(data.frame(Input_Name = names(src), Input_Path = unname(src),
      MD5 = unname(tools::md5sum(src)), stringsAsFactors = FALSE),
    file.path(output_dir, "input_md5_manifest.csv"), row.names = FALSE)

  # Publication-style black/gray figure, generated from validated effects.
  matrix_plot <- sapply(models, function(model) {
    vapply(c("H1", "H2", "H3"), function(s) {
      z <- horizon_deltas[horizon_deltas$Model == model &
                           horizon_deltas$Scope == s, "Delta_MAE"]
      if (length(z) != 1L) stop("Missing horizon result")
      as.numeric(z)
    }, numeric(1))
  })
  rownames(matrix_plot) <- c("H1", "H2", "H3")
  colnames(matrix_plot) <- c("SARIMA", "Random Forest", "XGBoost")
  figure_path <- file.path(output_dir, "figure_q3_frozen_vs_baseline_horizon_mae.png")
  grDevices::png(figure_path, width = 1550, height = 900, res = 155)
  graphics::par(mar = c(5, 5, 4, 2) + 0.1)
  graphics::barplot(matrix_plot, beside = TRUE,
     col = c("#404040", "#999999", "#DDDDDD"),
     names.arg = colnames(matrix_plot), border = "#333333",
     ylab = "Frozen - Baseline: error-risk MAE (cases)",
     main = "Q3 2026 retrospective evaluation: horizon-specific effect",
     ylim = c(min(-1, matrix_plot) * 1.2, 7),
     legend.text = c("Horizon 1", "Horizon 2 (same as baseline)",
                     "Horizon 3 (same as baseline)"),
     args.legend = list(x = "bottomright", bty = "n", cex = 0.8))
  graphics::abline(h = 0, lty = 2, lwd = 1.2)
  graphics::mtext(
    "One fixed origin; negative values favor Frozen. H2/H3 ties are by design.",
    side = 1, line = 3.7, cex = 0.8)
  grDevices::dev.off()

  report <- c(
    "# Phase 5C — Q3 2026 Retrospective Reliability Policy Evaluation",
    "",
    "## Evidence classification",
    "- One fixed-origin retrospective external window (June-end 2026 information; July–September outcomes).",
    "- 17 police units, three horizons and three forecasting models (153 model-specific risk predictions).",
    "- Underlying forecasts were reproduced exactly in R41/R42 (204 including Seasonal Naive).",
    "- Historical reliability labels complete through March 2026; Q3 outcomes joined after risk scores locked in R43.",
    "- This is **not prospective, originally pre-outcome issued, or multi-origin independent validation**.",
    "- Q3 performance was already examined in an earlier Phase 3 workflow; the Q3 window is not globally untouched.",
    "",
    "## Method",
    "- Baseline: past model+police-unit mean absolute forecasting error.",
    "- Always-Extended: unit+horizon historical error shrunk toward baseline, fixed k=2.",
    "- Frozen Horizon-Aware: Extended at H1; Baseline at H2/H3.",
    "- Outcome: realized absolute crime-count forecasting error. MAE/RMSE in the report evaluate prediction of this **error magnitude**, not the accuracy of the original crime forecasts.",
    "- Negative paired MAE/RMSE difference favors the first-named policy.",
    "",
    "## Descriptive results",
    "- See `table_policy_mae_rmse_bias.csv`, `table_policy_paired_differences.csv`, and `table_horizon_effects.csv`.",
    "- H2/H3 Frozen-vs-Baseline differences are exactly zero by policy definition, not newly demonstrated performance gains.",
    "- Conditional 17-unit-cluster sensitivity: `table_exploratory_unit_cluster_ci.csv`.",
    "- Percentile intervals are exploratory; there are only 17 units, possibly spatially dependent, and exactly one test origin.",
    "- No across-origin variance can be assessed; no claim of formal statistical significance or temporal generalization.",
    "- Policy was created after reviewing 2025 horizon effects. No additional parameter tuning on Q3 was done.",
    "- Earlier historical forecasting prediction provenance and June official data release timing are not documented as contemporaneous issuance.",
    "",
    "## Audit",
    paste0("- R43 metric reproduction maximum discrepancy: ",
           format(largest_discrepancy, digits = 12)),
    paste0("- R43 leave-one-unit-out reproduction maximum discrepancy: ",
           format(loo_max_delta, digits = 12)),
    paste0("- Police-unit bootstrap iterations: ", B,
           "; shared resamples across models/policies; seed ", seed, "."),
    "- All original R43 and earlier project files were read-only.",
    paste0("- R version: ", R.version.string),
    ""
  )
  writeLines(report, file.path(output_dir, "MANUSCRIPT_RESULTS_NOTES.md"), useBytes = TRUE)

  cat("\n===========================================================\n")
  cat("R44 FINISHED -- REPORTING TABLES AND SENSITIVITY SAVED\n")
  cat("New folder: ", output_dir, "\n", sep = "")
  cat("Policy rows: ", nrow(metric_table),
      "; paired effect rows: ", nrow(diff_table), "\n", sep = "")
  cat("Bootstrap summary rows: ", nrow(bootstrap_table), "\n", sep = "")
  cat("Manuscript notes and one figure saved.\n")
  cat("R43 / earlier results NOT modified. No forecasting model fitted.\n")
  cat("===========================================================\n")
})
