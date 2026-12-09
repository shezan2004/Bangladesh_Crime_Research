# ===========================================================================
# R43 -- PHASE 5C Q3 2026 FROZEN RELIABILITY POLICY EVALUATION (v1)
#
# Scientific status: RETROSPECTIVE OUT-OF-TIME WINDOW, NOT PROSPECTIVE.
# Test months: July, August and September 2026, ONE June-end information set.
# Actual Q3 outcomes are not loaded until AFTER all risk-policy scores are
# produced from strictly historical (completed) error labels.
#
# Model forecasts are REUSED from cleanly regenerated R41 v3; NO retraining.
# The following THREE error-risk estimators are compared WITHOUT tuning:
#   Baseline: model/unit historical mean absolute forecasting error
#   Extended: unit/horizon mean error shrunk to Baseline, k=2
#   Frozen Horizon-Aware: Extended at h=1; Baseline at h=2,3
# All risk scores are in crime cases. Primary loss: MAE of ABSOLUTE ERROR
# prediction, NOT underlying crime-count forecast error.
#
# Safeguards: R42 prediction-only reproducibility audit must pass; frozen
# source hashes must match; no old files overwritten; new directory only.
# ===========================================================================

local({
  root <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  source_historical <- file.path(root, "results", "phase4_2_historical_origin_robustness", "phase4_2_historical_origin_predictions.csv")
  phase5b_scores <- file.path(root, "results", "phase5b_reconstruction_v2", "phase5b_row_level_risk_scores.csv")
  rebuilt_long <- file.path(root, "results", "phase5c_q3_clean_rebuild_v3", "q3_fixed_origin_regenerated_predictions_long_NO_ACTUAL.csv")
  r41_manifest <- file.path(root, "results", "phase5c_q3_clean_rebuild_v3", "input_manifest_md5.csv")
  r42_compare <- file.path(root, "results", "phase5c_q3_forecast_repro_audit_v1", "r42_row_prediction_differences.csv")
  r42_hashes <- file.path(root, "results", "phase5c_q3_forecast_repro_audit_v1", "r42_input_file_hashes.csv")
  archived_csv <- file.path(root, "results", "phase3_external_2026Q3", "phase3_fixed_origin_recursive_predictions.csv")
  q3_outcomes <- file.path(root, "external_data", "external_model_compatible_2026.csv")
  out_dir <- file.path(root, "results", "phase5c_q3_frozen_policy_eval_v1")
  self_script <- file.path(root, "R43_phase5c_q3_frozen_policy_retrospective_evaluation_v1.R")
  expected_hash <- c(
    historical="8b1a48ece1de646cd16dd2a71225c293",
    phase5b_scores="5bb3786c5b3239cb88b9f97987e8237b",
    archived="888cef4f3eea694bea4cfe6fc431441c",
    outcomes="1a97b0cb9b8be83be3b4858d28727d0e"
  )
  models <- c("SARIMA", "Random_Forest", "XGBoost")
  policies <- c("Baseline", "Always_Extended", "Frozen_Horizon_Aware")
  target_dates <- c("2026-07-01", "2026-08-01", "2026-09-01")
  evaluation_boundary <- as.Date("2026-07-01")  # June-end known information
  k_shrink <- 2.0
  tolerance <- 1e-8

  cat("\n===============================================================\n")
  cat("R43 -- PHASE 5C Q3 FROZEN ERROR-RISK POLICY EVALUATION\n")
  cat("===============================================================\n")
  cat("ONE RETROSPECTIVE 2026Q3 WINDOW; NOT PROSPECTIVE VALIDATION\n")
  cat("Forecasts: June-end 2026 fixed-origin recursive, rebuilt in R41\n")
  cat("Risk policy: H1 Extended; H2/H3 Baseline; k=2 fixed\n")
  cat("No Q3 outcomes are loaded until risk scores have been calculated.\n")
  cat("NEW output: ", out_dir, "\n", sep="")

  inputs <- c(historical=source_historical, phase5b_scores=phase5b_scores,
              rebuilt_long=rebuilt_long, r41_manifest=r41_manifest,
              r42_compare=r42_compare, r42_hashes=r42_hashes,
              archived=archived_csv, outcomes=q3_outcomes)
  if (!all(file.exists(inputs))) {
    stop("Missing required input(s): ", paste(names(inputs)[!file.exists(inputs)], collapse=", "))
  }
  if (dir.exists(out_dir) || file.exists(out_dir)) {
    stop("Output folder already exists; refusing to overwrite: ", out_dir)
  }
  current_hash <- unname(tools::md5sum(inputs))
  names(current_hash) <- names(inputs)
  for (nm in names(expected_hash)) {
    if (is.na(current_hash[[nm]]) || current_hash[[nm]] != expected_hash[[nm]]) {
      stop("Frozen input MD5 changed: ", nm, ". No files written.")
    }
  }

  historical <- utils::read.csv(source_historical, stringsAsFactors=FALSE, check.names=FALSE)
  needed_historical <- c("Origin", "Unit", "Forecast_Date", "Horizon", "Model", "Actual", "Predicted")
  if (!identical(names(historical), needed_historical) || nrow(historical) != 1020L) {
    stop("Historical forecast schema / row count changed")
  }
  historical$Origin <- as.Date(historical$Origin)
  historical$Forecast_Date <- as.Date(historical$Forecast_Date)
  historical$Horizon <- as.integer(historical$Horizon)
  historical$Actual <- as.numeric(historical$Actual)
  historical$Predicted <- as.numeric(historical$Predicted)
  historical$Unit <- trimws(as.character(historical$Unit))
  historical$Model <- trimws(as.character(historical$Model))
  if (anyNA(historical) ||
      any(!is.finite(historical$Actual)) ||
      any(!is.finite(historical$Predicted)) ||
      any(historical$Actual < 0) ||
      any(historical$Origin >= historical$Forecast_Date)) {
    stop("Invalid historical values")
  }
  month_id <- function(x) 12L * as.integer(format(x, "%Y")) + as.integer(format(x, "%m"))
  if (any(month_id(historical$Forecast_Date) - month_id(historical$Origin) != historical$Horizon)) {
    stop("Historical forecast horizon is inconsistent")
  }
  hist_key <- paste(historical$Origin, historical$Unit,
                    historical$Horizon, historical$Model, sep="|")
  if (anyDuplicated(hist_key)) stop("Duplicated historical forecast key")
  observed_key <- paste(historical$Unit, historical$Forecast_Date, sep="|")
  obs_conflicts <- tapply(historical$Actual, observed_key, function(z) length(unique(z)))
  if (any(obs_conflicts != 1L)) stop("Historical actual value conflict")
  historical$Absolute_Error <- abs(historical$Actual - historical$Predicted)
  if (!setequal(unique(historical$Model), c(models, "Seasonal_Naive"))) {
    stop("Historical model label mismatch")
  }

  # Same estimator definitions as R32. No Q3 actual values are in scope.
  compute_risk <- function(model, unit, horizon, boundary) {
    train <- historical[
      historical$Model == model &
      historical$Origin < boundary &
      historical$Forecast_Date < boundary,
      , drop=FALSE
    ]
    if (!nrow(train)) stop("No historical risk labels: ", model)
    t_unit <- train[train$Unit == unit, , drop=FALSE]
    base <- if (nrow(t_unit)) mean(t_unit$Absolute_Error) else mean(train$Absolute_Error)
    t_uh <- t_unit[t_unit$Horizon == horizon, , drop=FALSE]
    n_uh <- nrow(t_uh)
    mean_uh <- if (n_uh) mean(t_uh$Absolute_Error) else 0
    extended <- (n_uh * mean_uh + k_shrink * base) / (n_uh + k_shrink)
    c(Baseline=base, Extended=extended,
      Train_N_Model=nrow(train), Train_N_Unit=nrow(t_unit),
      Train_N_Unit_Horizon=n_uh)
  }

  # Reproduce R32's existing scores to validate the risk scoring formula.
  saved <- utils::read.csv(phase5b_scores, stringsAsFactors=FALSE,
                           check.names=FALSE)
  needed_saved <- c("Test_Origin", "Model", "Unit", "Horizon",
                    "Baseline_Risk", "Extended_Risk")
  if (nrow(saved) != 306L || !all(needed_saved %in% names(saved))) {
    stop("R32 Phase 5B scores unavailable for formula reproduction")
  }
  saved$Test_Origin <- as.character(saved$Test_Origin)
  saved$Model <- as.character(saved$Model)
  saved$Unit <- as.character(saved$Unit)
  saved$Horizon <- as.integer(saved$Horizon)
  discrepancies <- numeric(nrow(saved))
  for (j in seq_len(nrow(saved))) {
    z <- compute_risk(saved$Model[j], saved$Unit[j],
                      saved$Horizon[j], as.Date(saved$Test_Origin[j]))
    discrepancies[j] <- max(abs(
      as.numeric(z[c("Baseline", "Extended")]) -
      as.numeric(saved[j, c("Baseline_Risk", "Extended_Risk")])
    ))
  }
  if (anyNA(discrepancies) || max(discrepancies) > tolerance) {
    stop("R32 historical risk-score formula reproduction FAILED; maximum mismatch: ",
         max(discrepancies))
  }
  cat("\n===== R43.1 -- FROZEN HISTORICAL FORMULA GATE =====\n")
  cat("R32 Phase 5B risk scores reproduced: 306/306\n")
  cat("Max baseline/extended risk-score difference: ",
      format(max(discrepancies), digits=11), "\n", sep="")

  # Verify clean-rebuilt forecasts and archived prediction-only R42 audit.
  prediction_rows <- utils::read.csv(rebuilt_long, stringsAsFactors=FALSE, check.names=FALSE)
  expected_forecast_schema <- c("Information_Cutoff_Month", "Unit", "Forecast_Date",
                                "Horizon", "Model", "Predicted")
  if (!identical(names(prediction_rows), expected_forecast_schema) ||
      nrow(prediction_rows) != 204L) {
    stop("Clean-rebuilt forecast schema/count unexpected")
  }
  prediction_rows$Unit <- trimws(as.character(prediction_rows$Unit))
  prediction_rows$Model <- as.character(prediction_rows$Model)
  prediction_rows$Forecast_Date <- as.character(as.Date(prediction_rows$Forecast_Date))
  prediction_rows$Horizon <- as.integer(prediction_rows$Horizon)
  prediction_rows$Predicted <- as.numeric(prediction_rows$Predicted)
  if (anyNA(prediction_rows) || any(!is.finite(prediction_rows$Predicted)) ||
      any(prediction_rows$Predicted < 0) ||
      !setequal(unique(prediction_rows$Model), c(models, "Seasonal_Naive")) ||
      !identical(sort(unique(prediction_rows$Forecast_Date)), target_dates) ||
      !identical(unique(as.character(prediction_rows$Information_Cutoff_Month)), "2026-06-01") ||
      length(unique(prediction_rows$Unit)) != 17L) {
    stop("Invalid regenerated forecast values or Q3 coverage")
  }
  if (any(match(prediction_rows$Forecast_Date, target_dates) != prediction_rows$Horizon)) {
    stop("Regenerated forecast date / horizon mismatch")
  }
  pkey <- paste(prediction_rows$Forecast_Date, prediction_rows$Unit,
                prediction_rows$Model, sep="|")
  if (anyDuplicated(pkey)) stop("Duplicate regenerated Q3 key")

  cmp <- utils::read.csv(r42_compare, stringsAsFactors=FALSE, check.names=FALSE)
  cmp_needed <- c("Forecast_Date", "Unit", "Horizon", "Model",
                  "Regenerated_Predicted", "Abs_Prediction_Difference",
                  "Within_Strict_Tolerance")
  if (nrow(cmp) != 204L || !all(cmp_needed %in% names(cmp)) ||
      anyNA(cmp[, cmp_needed]) ||
      !all(as.logical(cmp$Within_Strict_Tolerance)) ||
      any(as.numeric(cmp$Abs_Prediction_Difference) > tolerance)) {
    stop("R42 numeric reproducibility audit is incomplete / failed")
  }
  cmpkey <- paste(cmp$Forecast_Date, cmp$Unit, cmp$Model, sep="|")
  if (anyDuplicated(cmpkey) || !setequal(cmpkey, pkey)) {
    stop("R42 comparison keys do not match regenerated forecasts")
  }
  ci <- match(pkey, cmpkey)
  if (any(abs(prediction_rows$Predicted - cmp$Regenerated_Predicted[ci]) > tolerance)) {
    stop("R42 comparison no longer agrees with rebuilt Q3 predictions")
  }
  audit_hashes <- utils::read.csv(r42_hashes, stringsAsFactors=FALSE, check.names=FALSE)
  ix <- which(audit_hashes$Artifact == "regenerated_long")
  if (length(ix) != 1L || audit_hashes$MD5[ix] != current_hash[["rebuilt_long"]]) {
    stop("R42 frozen rebuilt-long forecast file hash does not match")
  }
  manifest <- utils::read.csv(r41_manifest, stringsAsFactors=FALSE, check.names=FALSE)
  must <- c(historical="458158f26d9384be0a2285a6728deca9",
            ml="19a38d0b78248c74e47b3e7b99fa3073",
            primary="861adce57bbb0bf6b2456aff6e1a9d0e")
  for (nm in names(must)) {
    mrow <- which(manifest$Input_File == nm)
    if (length(mrow) != 1L || manifest$MD5[mrow] != must[[nm]]) {
      stop("R41 frozen training manifest changed: ", nm)
    }
  }
  cat("R41/R42 regenerated prediction/provenance audit: PASS (204/204)\n")

  # Build ALL Q3 reliability scores before importing ANY Q3 outcomes.
  selected <- prediction_rows[prediction_rows$Model %in% models, , drop=FALSE]
  if (nrow(selected) != 153L) stop("Expected exactly 153 model-specific Q3 forecasts")
  hist_train <- historical[
    historical$Model %in% models &
    historical$Origin < evaluation_boundary &
    historical$Forecast_Date < evaluation_boundary,
    , drop=FALSE
  ]
  if (nrow(hist_train) != 765L ||
      any(hist_train$Forecast_Date >= evaluation_boundary) ||
      any(hist_train$Origin >= evaluation_boundary)) {
    stop("Invalid Q3 historical reliability training cutoff")
  }
  if (any(hist_train$Forecast_Date > as.Date("2026-03-01"))) {
    stop("Unexpected Phase 4.2 history beyond March 2026")
  }
  risk_mat <- t(vapply(seq_len(nrow(selected)), function(j) {
    compute_risk(selected$Model[j], selected$Unit[j],
                 selected$Horizon[j], evaluation_boundary)
  }, numeric(5)))
  selected <- cbind(selected, as.data.frame(risk_mat))
  selected$Frozen_Horizon_Aware <- ifelse(
    selected$Horizon == 1L, selected$Extended, selected$Baseline
  )
  names(selected)[names(selected) == "Baseline"] <- "Baseline_Risk"
  names(selected)[names(selected) == "Extended"] <- "Always_Extended_Risk"
  names(selected)[names(selected) == "Frozen_Horizon_Aware"] <- "Frozen_Horizon_Aware_Risk"
  for (nm in c("Baseline_Risk", "Always_Extended_Risk", "Frozen_Horizon_Aware_Risk")) {
    if (anyNA(selected[[nm]]) || any(!is.finite(selected[[nm]])) ||
        any(selected[[nm]] < 0)) stop("Invalid Q3 risk predictions: ", nm)
  }
  if (!all(selected$Frozen_Horizon_Aware_Risk[selected$Horizon == 1] ==
           selected$Always_Extended_Risk[selected$Horizon == 1]) ||
      !all(selected$Frozen_Horizon_Aware_Risk[selected$Horizon != 1] ==
           selected$Baseline_Risk[selected$Horizon != 1])) {
    stop("Frozen horizon gate is not exactly the prespecified policy")
  }

  cat("\n===== R43.2 -- Q3 RISK POLICY LOCK (NO Q3 ACTUALS LOADED) =====\n")
  cat("Old completed historical forecast-error labels: ", nrow(hist_train), "\n", sep="")
  cat("Frozen risk predictions: ", nrow(selected), "\n", sep="")
  cat("Historical label cutoff: March 2026\n")
  cat("Q3 outcomes loaded at this point: NO\n")
  cat("Three policies frozen; no test data used for tuning: PASS\n")

  # --------------------------------------------------------------------
  # Actuals are loaded ONLY after every risk prediction is in memory.
  # --------------------------------------------------------------------
  actuals <- utils::read.csv(q3_outcomes, stringsAsFactors=FALSE, check.names=FALSE)
  required_actual <- c("unit", "date", "total_cases")
  if (!all(required_actual %in% names(actuals)) || nrow(actuals) != 51L) {
    stop("Q3 observed target source has unexpected schema / row count")
  }
  actuals <- actuals[, required_actual, drop=FALSE]
  actuals$unit <- trimws(as.character(actuals$unit))
  actuals$date <- as.character(as.Date(actuals$date))
  actuals$total_cases <- as.numeric(actuals$total_cases)
  if (anyNA(actuals) || any(!is.finite(actuals$total_cases)) ||
      any(actuals$total_cases < 0) ||
      !identical(sort(unique(actuals$date)), target_dates) ||
      length(unique(actuals$unit)) != 17L) {
    stop("Invalid Q3 actual counts / dates")
  }
  akey <- paste(actuals$date, actuals$unit, sep="|")
  if (anyDuplicated(akey)) stop("Duplicated Q3 observed target")

  # Independently reconcile the archived fixed CSV actual column.
  archived <- utils::read.csv(archived_csv, stringsAsFactors=FALSE,
                              check.names=FALSE)
  if (!identical(names(archived), c("date", "unit", "actual",
                                    "SARIMA", "Random_Forest", "XGBoost",
                                    "Seasonal_Naive")) || nrow(archived) != 51L) {
    stop("Archived Q3 fixed CSV schema mismatch")
  }
  archive_key <- paste(as.character(as.Date(archived$date)),
                       trimws(as.character(archived$unit)), sep="|")
  im <- match(akey, archive_key)
  if (anyNA(im) || anyDuplicated(archive_key) ||
      any(abs(actuals$total_cases - as.numeric(archived$actual[im])) > tolerance)) {
    stop("Q3 actual totals conflict with archived Phase 3 outcomes")
  }

  pred_actual_key <- paste(selected$Forecast_Date, selected$Unit, sep="|")
  ai <- match(pred_actual_key, akey)
  if (anyNA(ai)) stop("Q3 actuals missing for regenerated forecast keys")
  selected$Actual_Crime_Cases <- actuals$total_cases[ai]
  selected$Realized_Absolute_Forecast_Error <- abs(
    selected$Predicted - selected$Actual_Crime_Cases
  )
  if (anyNA(selected$Realized_Absolute_Forecast_Error) ||
      any(!is.finite(selected$Realized_Absolute_Forecast_Error))) {
    stop("Nonfinite Q3 realized forecast-error targets")
  }
  cat("\n===== R43.3 -- OUTCOME JOIN GATE =====\n")
  cat("Q3 observation source identity: PASS\n")
  cat("Q3 actual counts match archived Phase 3 panel: 51/51\n")
  cat("Q3 model-specific evaluated risk rows: 153\n")

  # Metrics deliberately match the R32 analysis for comparability.
  # Top 25% is computed WITHIN the reported evaluation scope.
  score_metrics <- function(d, risk_col) {
    y <- d$Realized_Absolute_Forecast_Error
    p <- as.numeric(d[[risk_col]])
    n <- length(y)
    if (!n || anyNA(y) || anyNA(p) || any(!is.finite(p))) stop("Metric input invalid")
    top_n <- max(1L, ceiling(0.25 * n))
    ranked <- order(-p, d$Unit, d$Horizon)
    top <- ranked[seq_len(top_n)]
    bottom <- ranked[(n-top_n+1L):n]
    bottom_avg <- mean(y[bottom])
    safe_cor <- function(x,y) {
      if (length(unique(x)) < 2L || length(unique(y)) < 2L) return(NA_real_)
      suppressWarnings(stats::cor(x,y,method="spearman"))
    }
    c(N=n, MAE=mean(abs(y-p)), RMSE=sqrt(mean((y-p)^2)),
      Spearman=safe_cor(p,y), Signed_Bias=mean(p-y),
      Top25_N=top_n,
      Top25_Error_Capture=if (sum(y)>0) sum(y[top])/sum(y) else NA_real_,
      Risk_Ratio_Top_Bottom=if (bottom_avg>0) mean(y[top])/bottom_avg else NA_real_,
      Mean_Realized_Error=mean(y), Mean_Predicted_Risk=mean(p))
  }
  pol_col <- c(Baseline="Baseline_Risk",
               Always_Extended="Always_Extended_Risk",
               Frozen_Horizon_Aware="Frozen_Horizon_Aware_Risk")

  metric_rows <- list()
  diff_rows <- list()
  unit_rows <- list()
  r <- 0L; s <- 0L; t <- 0L
  for (model in models) {
    for (scope in c("All_Horizons", "H1", "H2", "H3")) {
      in_scope <- if (scope == "All_Horizons") {
        rep(TRUE, nrow(selected))
      } else {
        selected$Horizon == as.integer(sub("H", "", scope))
      }
      z <- selected[selected$Model == model & in_scope, , drop=FALSE]
      expected_n <- if (scope == "All_Horizons") 51L else 17L
      if (nrow(z) != expected_n) stop("Wrong evaluation group: ", model,"/",scope)
      values <- list()
      for (policy in policies) {
        met <- score_metrics(z, pol_col[[policy]])
        values[[policy]] <- met
        r <- r+1L
        metric_rows[[r]] <- data.frame(Model=model, Scope=scope,
          Policy=policy, as.list(met), check.names=FALSE,
          stringsAsFactors=FALSE)
      }
      for (comparison in c("Frozen_minus_Baseline", "Extended_minus_Baseline",
                           "Frozen_minus_Extended")) {
        parts <- switch(comparison,
          Frozen_minus_Baseline=c("Frozen_Horizon_Aware","Baseline"),
          Extended_minus_Baseline=c("Always_Extended","Baseline"),
          Frozen_minus_Extended=c("Frozen_Horizon_Aware","Always_Extended"))
        p1 <- values[[parts[1]]]; p0 <- values[[parts[2]]]
        absdiff <- abs(z$Realized_Absolute_Forecast_Error - z[[pol_col[[parts[1]]]]]) -
                   abs(z$Realized_Absolute_Forecast_Error - z[[pol_col[[parts[2]]]]])
        s <- s+1L
        diff_rows[[s]] <- data.frame(Model=model, Scope=scope,
          Comparison=comparison,
          Delta_MAE=unname(p1["MAE"] - p0["MAE"]),
          Delta_RMSE=unname(p1["RMSE"] - p0["RMSE"]),
          Delta_Spearman=unname(p1["Spearman"] - p0["Spearman"]),
          Delta_Top25_Capture=unname(p1["Top25_Error_Capture"] - p0["Top25_Error_Capture"]),
          Units_Improved=sum(absdiff < -tolerance),
          Units_Worsened=sum(absdiff > tolerance),
          Units_Tied=sum(abs(absdiff) <= tolerance),
          N=nrow(z), stringsAsFactors=FALSE)
      }
    }
  }
  metrics_out <- do.call(rbind, metric_rows)
  comparisons_out <- do.call(rbind, diff_rows)
  if (nrow(metrics_out) != 36L || nrow(comparisons_out) != 36L ||
      anyNA(comparisons_out[,c("Delta_MAE","Delta_RMSE")])) {
    stop("Metric output assembly failed")
  }

  # Strict algebraic guard: the frozen H2/H3 policy equals Baseline.
  checks <- comparisons_out[
    comparisons_out$Comparison == "Frozen_minus_Baseline" &
    comparisons_out$Scope %in% c("H2", "H3"), , drop=FALSE]
  if (nrow(checks) != 6L ||
      any(abs(checks$Delta_MAE) > tolerance) ||
      any(abs(checks$Delta_RMSE) > tolerance) ||
      any(checks$Units_Improved != 0L) ||
      any(checks$Units_Worsened != 0L)) {
    stop("H2/H3 frozen-policy equality guard FAILED")
  }
  # LOO: report whether any one police unit drives full-group direction.
  loo <- list(); idx <- 0L
  for (model in models) {
    for (removed in sort(unique(selected$Unit))) {
      d <- selected[selected$Model == model & selected$Unit != removed,,drop=FALSE]
      y <- d$Realized_Absolute_Forecast_Error
      base <- d$Baseline_Risk
      frozen <- d$Frozen_Horizon_Aware_Risk
      idx <- idx+1L
      loo[[idx]] <- data.frame(Model=model, Removed_Unit=removed,
        Delta_MAE=mean(abs(y-frozen))-mean(abs(y-base)),
        Delta_RMSE=sqrt(mean((y-frozen)^2))-sqrt(mean((y-base)^2)),
        N=nrow(d), stringsAsFactors=FALSE)
    }
  }
  loo_out <- do.call(rbind, loo)

  cat("\n===== R43.4 -- MAIN FROZEN POLICY RESULTS (Q3, ONE ORIGIN) =====\n")
  main <- comparisons_out[comparisons_out$Scope=="All_Horizons" &
    comparisons_out$Comparison %in% c("Frozen_minus_Baseline", "Extended_minus_Baseline"),,
    drop=FALSE]
  print(main[,c("Model","Comparison","Delta_MAE","Delta_RMSE",
                "Units_Improved","Units_Worsened","Units_Tied","N")],
        row.names=FALSE, digits=7)
  cat("\n===== R43.5 -- FROZEN POLICY VS BASELINE BY HORIZON =====\n")
  main_h <- comparisons_out[comparisons_out$Scope %in% c("H1","H2","H3") &
    comparisons_out$Comparison == "Frozen_minus_Baseline",,drop=FALSE]
  print(main_h[,c("Model","Scope","Delta_MAE","Delta_RMSE",
                 "Units_Improved","Units_Worsened","Units_Tied")],
        row.names=FALSE, digits=7)
  cat("\n===== R43.6 -- LEAVE-ONE-UNIT-OUT DIRECTION =====\n")
  loo_sum <- do.call(rbind, lapply(models, function(model) {
    z <- loo_out[loo_out$Model==model,,drop=FALSE]
    data.frame(Model=model, Delta_MAE_Min=min(z$Delta_MAE),
      Delta_MAE_Max=max(z$Delta_MAE),
      Sign_Change_to_Nonimprovement=sum(z$Delta_MAE>=0),
      Delta_RMSE_Min=min(z$Delta_RMSE),
      Delta_RMSE_Max=max(z$Delta_RMSE))
  }))
  print(loo_sum, row.names=FALSE, digits=7)

  # All validation and evaluation complete; save ONLY to a new directory.
  if (dir.exists(out_dir) || file.exists(out_dir)) {
    stop("Output directory appeared; refusing overwrite")
  }
  if (!dir.create(out_dir, recursive=TRUE, showWarnings=FALSE)) {
    stop("Cannot create new output directory")
  }
  utils::write.csv(selected,
    file.path(out_dir,"q3_row_level_error_risk_scores_and_actuals.csv"),row.names=FALSE)
  utils::write.csv(metrics_out,
    file.path(out_dir,"q3_policy_metrics_by_model_scope.csv"),row.names=FALSE)
  utils::write.csv(comparisons_out,
    file.path(out_dir,"q3_policy_paired_comparisons.csv"),row.names=FALSE)
  utils::write.csv(loo_out,
    file.path(out_dir,"q3_leave_one_unit_out.csv"),row.names=FALSE)
  provenance <- data.frame(Artifact=names(inputs),Path=unname(inputs),
                           MD5=unname(current_hash),stringsAsFactors=FALSE)
  utils::write.csv(provenance,
    file.path(out_dir,"q3_input_md5_manifest.csv"),row.names=FALSE)
  if (file.exists(self_script)) {
    writeLines(paste0("R43 script MD5: ", unname(tools::md5sum(self_script))),
               file.path(out_dir,"r43_script_md5.txt"))
  }
  readme <- c(
    "PHASE 5C R43 V1 -- RETROSPECTIVE Q3 2026 ERROR-RISK POLICY EVALUATION",
    "NOT an original pre-outcome issued forecast; NOT prospective validation.",
    "Source models: new clean-session R41 v3 fitted using input labels <= June 2026.",
    "Numerical reproduction vs archived Phase 3 forecast panel: R42 204/204.",
    "Frozen horizon gate: H1 Extended; H2/H3 Baseline, shrinkage k=2.",
    "The horizon policy was devised after seeing earlier 2025 results.",
    "July-September 2026 is ONE target window, not 3 independent origins.",
    "Q3 target outcomes entered only AFTER all Q3 risk estimates were computed.",
    "Risk training: Phase 4.2 historical error labels, completed by March 2026.",
    "Base=historical model+unit mean absolute forecast error; fallback model mean.",
    "Extended=(n_uh*mean_uh+2*Baseline)/(n_uh+2).",
    "Outcome=absolute error of the fixed crime-count forecast, in crime cases.",
    "MAE/RMSE are losses predicting error magnitudes, NOT crime-count forecast MAE/RMSE.",
    "Primary comparison=Frozen minus Baseline in overall 51 rows per model.",
    "Secondary=Always Extended, horizon-wise and ranking/capture diagnostics.",
    "Top25 selection within each reported scope; n=51=>13, n=17=>5.",
    "Ranking tie break: descending risk, then Unit ascending, then Horizon ascending.",
    "For H2/H3 the frozen and Baseline policies are identical by definition.",
    "No parameter tuning on Q3; no inferential or bootstrap significance claims.",
    "Earlier Phase 3 work may have inspected Q3 performance; this is not a",
    "fully untouched performance dataset across the entire research project.",
    "Only one origin, potentially dependent police units, no spatial correction.",
    "Phase 4.2 historical forecast provenance and June data release timing",
    "have not been independently proven contemporaneous with forecast issuance.",
    "Preexisting original Phase 3/4/5/5B/5C files are never overwritten.",
    paste0("Run time: ",as.character(Sys.time())),
    paste0("R version: ",R.version.string)
  )
  writeLines(readme,file.path(out_dir,"README_interpretation_and_limitations.txt"),useBytes=TRUE)
  cat("\n===============================================================\n")
  cat("R43 COMPLETE -- FROZEN POLICY RETROSPECTIVE Q3 RESULTS SAVED\n")
  cat("Output: ",out_dir,"\n",sep="")
  cat("Row-level outcomes/predicted risks: ",nrow(selected),"\n",sep="")
  cat("Policy metric rows: ",nrow(metrics_out),"\n",sep="")
  cat("Paired policy comparison rows: ",nrow(comparisons_out),"\n",sep="")
  cat("Prior research output files overwritten: NO\n")
  cat("This is descriptive, retrospective, one-origin external-window evidence.\n")
  cat("===============================================================\n")

})
