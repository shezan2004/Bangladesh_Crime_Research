# ===========================================================================
# R42 -- PHASE 5C Q3 2026 SAVED vs CLEAN-REBUILT FORECAST COMPARISON (v1)
#
# Objective: prediction-only reproducibility audit, NOT error evaluation.
# The original Phase 3 Q3 file has an 'actual' column, but read.csv imports
# that column as class NULL, so NO observed Q3 values enter R objects.
#
# Read-only inputs:
#  - results/phase3_external_2026Q3/phase3_fixed_origin_recursive_predictions.csv
#  - results/phase5c_q3_clean_rebuild_v3/q3_fixed_origin_regenerated_predictions_wide_NO_ACTUAL.csv
#  - results/phase5c_q3_clean_rebuild_v3/q3_fixed_origin_regenerated_predictions_long_NO_ACTUAL.csv
#  - results/phase5c_q3_clean_rebuild_v3/input_manifest_md5.csv
#  - hashes / metadata from R41 regenerated model artifacts (read as hashes)
#
# Outputs: results/phase5c_q3_forecast_repro_audit_v1/ ONLY, freshly created.
# Never overwrites anything; halts if output folder already exists.
# No training, no bootstrap, no read of Q3 actuals, no MAE/RMSE.
#
# This is RETROSPECTIVE REPRODUCIBILITY, not proof predictions were
# issued before July--September 2026 observed outcomes.
# ===========================================================================

local({
  root <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  old_path <- file.path(root, "results", "phase3_external_2026Q3",
                        "phase3_fixed_origin_recursive_predictions.csv")
  rebuild <- file.path(root, "results", "phase5c_q3_clean_rebuild_v3")
  new_wide_path <- file.path(
    rebuild, "q3_fixed_origin_regenerated_predictions_wide_NO_ACTUAL.csv")
  new_long_path <- file.path(
    rebuild, "q3_fixed_origin_regenerated_predictions_long_NO_ACTUAL.csv")
  manifest_path <- file.path(rebuild, "input_manifest_md5.csv")
  rf_path <- file.path(rebuild, "new_rf_fixed_model.rds")
  xgb_path <- file.path(rebuild, "new_xgb_fixed_model.rds")
  sarima_path <- file.path(rebuild, "new_sarima_fixed_models.rds")
  output_dir <- file.path(root, "results", "phase5c_q3_forecast_repro_audit_v1")

  expected_old_hash <- "888cef4f3eea694bea4cfe6fc431441c"
  expected_train_hashes <- c(
    historical = "458158f26d9384be0a2285a6728deca9",
    ml = "19a38d0b78248c74e47b3e7b99fa3073",
    primary = "861adce57bbb0bf6b2456aff6e1a9d0e"
  )
  models <- c("SARIMA", "Random_Forest", "XGBoost", "Seasonal_Naive")
  target_dates <- c("2026-07-01", "2026-08-01", "2026-09-01")
  strict_tolerance <- 1e-8
  case_tolerance <- 0.01  # Diagnostic threshold: hundredth of one crime case

  cat("\n==========================================================\n")
  cat("R42 -- Q3 SAVED vs CLEAN-REBUILT PREDICTION AUDIT\n")
  cat("==========================================================\n")
  cat("PREDICTION VALUES ONLY; NO Q3 ACTUALS IMPORTED\n")
  cat("No forecast error or performance metric calculated.\n")
  cat("Output directory (new only): ", output_dir, "\n", sep = "")

  paths <- c(
    archived_fixed = old_path,
    regenerated_wide = new_wide_path,
    regenerated_long = new_long_path,
    rebuild_manifest = manifest_path,
    regenerated_RF_model = rf_path,
    regenerated_XGBoost_model = xgb_path,
    regenerated_SARIMA_models = sarima_path
  )
  if (!all(file.exists(paths))) {
    stop("Missing input(s): ", paste(names(paths)[!file.exists(paths)],
                                      collapse = ", "))
  }
  if (file.exists(output_dir) || dir.exists(output_dir)) {
    stop("Refusing to overwrite existing output directory: ", output_dir)
  }
  old_hash <- unname(tools::md5sum(old_path))
  if (is.na(old_hash) || old_hash != expected_old_hash) {
    stop("Archived fixed-origin CSV MD5 does not match R38--R40; aborting")
  }

  manifest <- utils::read.csv(manifest_path, stringsAsFactors=FALSE,
                              check.names=FALSE)
  if (!all(c("Input_File", "Path", "MD5") %in% names(manifest))) {
    stop("R41 manifest schema mismatch")
  }
  if (anyDuplicated(manifest$Input_File)) stop("Duplicate R41 manifest input")
  for (nm in names(expected_train_hashes)) {
    ix <- which(manifest$Input_File == nm)
    if (length(ix) != 1L ||
        is.na(manifest$MD5[ix]) ||
        manifest$MD5[ix] != expected_train_hashes[[nm]]) {
      stop("R41 training manifest does not match frozen hash: ", nm)
    }
    if (!file.exists(manifest$Path[ix]) ||
        unname(tools::md5sum(manifest$Path[ix])) !=
          expected_train_hashes[[nm]]) {
      stop("Original training file changed since R41: ", nm)
    }
  }
  cat("\n===== R42.1 -- INPUT IDENTITY =====\n")
  cat("Archived fixed CSV MD5: PASS\n")
  cat("R41 training/source manifest: PASS\n")

  # Read CSV header only, without reading actual data values.
  archived_headers <- names(utils::read.csv(
    old_path, nrows=0L, check.names=FALSE))
  expected_old_columns <- c("date", "unit", "actual", models)
  if (!identical(archived_headers, expected_old_columns)) {
    stop("Unexpected original CSV columns; refusing to import outcomes")
  }

  # The third (actual) column is discarded BY THE PARSER. No observed Q3
  # outcome appears in the 'old' object, even transiently.
  old <- utils::read.csv(
    old_path, stringsAsFactors=FALSE, check.names=FALSE,
    colClasses=c("character", "character", "NULL",
                 "numeric", "numeric", "numeric", "numeric"))
  if ("actual" %in% names(old) ||
      !identical(names(old), c("date", "unit", models))) {
    stop("Outcome exclusion FAILED")
  }
  regenerated <- utils::read.csv(
    new_wide_path, stringsAsFactors=FALSE, check.names=FALSE)
  regenerated_long <- utils::read.csv(
    new_long_path, stringsAsFactors=FALSE, check.names=FALSE)
  expected_wide <- c("date", "unit", "Horizon", models)
  expected_long <- c("Information_Cutoff_Month", "Unit", "Forecast_Date",
                     "Horizon", "Model", "Predicted")
  if (!identical(names(regenerated), expected_wide) ||
      !identical(names(regenerated_long), expected_long)) {
    stop("Regenerated wide/long CSV schema unexpected")
  }
  if (any(c("actual", "Actual", "total_cases") %in%
          c(names(old), names(regenerated), names(regenerated_long)))) {
    stop("Q3 observed outcome column entered a prediction-only table")
  }

  # All date/unit keys must match, without relying on existing row order.
  old$date <- as.character(as.Date(old$date))
  regenerated$date <- as.character(as.Date(regenerated$date))
  regenerated_long$Forecast_Date <- as.character(
    as.Date(regenerated_long$Forecast_Date))
  old$unit <- trimws(as.character(old$unit))
  regenerated$unit <- trimws(as.character(regenerated$unit))
  regenerated_long$Unit <- trimws(as.character(regenerated_long$Unit))
  regenerated$Horizon <- as.integer(regenerated$Horizon)
  regenerated_long$Horizon <- as.integer(regenerated_long$Horizon)

  if (nrow(old) != 51L || nrow(regenerated) != 51L ||
      nrow(regenerated_long) != 204L ||
      length(unique(old$unit)) != 17L ||
      length(unique(regenerated$unit)) != 17L ||
      length(unique(regenerated_long$Unit)) != 17L ||
      !identical(sort(unique(old$date)), target_dates) ||
      !identical(sort(unique(regenerated$date)), target_dates) ||
      !identical(sort(unique(regenerated_long$Forecast_Date)), target_dates) ||
      !setequal(unique(old$unit), unique(regenerated$unit)) ||
      !setequal(unique(old$unit), unique(regenerated_long$Unit))) {
    stop("Model/unit/date coverage mismatch")
  }
  old_key <- paste(old$date, old$unit, sep="|")
  rebuilt_key <- paste(regenerated$date, regenerated$unit, sep="|")
  long_key <- paste(regenerated_long$Forecast_Date,
                    regenerated_long$Unit, regenerated_long$Model, sep="|")
  if (anyDuplicated(old_key) || anyDuplicated(rebuilt_key) ||
      anyDuplicated(long_key) || !setequal(old_key, rebuilt_key)) {
    stop("Duplicate or missing forecast keys")
  }
  regenerated <- regenerated[match(old_key, rebuilt_key), , drop=FALSE]
  if (!identical(old_key, paste(regenerated$date, regenerated$unit,
                                sep="|"))) {
    stop("Saved/rebuilt row alignment failed")
  }
  expected_h <- match(regenerated$date, target_dates)
  if (anyNA(expected_h) ||
      !identical(regenerated$Horizon, as.integer(expected_h))) {
    stop("Regenerated horizon/date relationship mismatch")
  }
  if (anyNA(old) || anyNA(regenerated) || anyNA(regenerated_long) ||
      any(!is.finite(as.matrix(old[, models]))) ||
      any(!is.finite(as.matrix(regenerated[, models]))) ||
      any(!is.finite(as.numeric(regenerated_long$Predicted))) ||
      !identical(sort(unique(as.character(regenerated_long$Model))),
                 sort(models)) ||
      !identical(unique(as.character(
        regenerated_long$Information_Cutoff_Month)), "2026-06-01")) {
    stop("Invalid/nonfinite regenerated or archived predictions")
  }

  # Check regenerated long and wide agree exactly up to floating-point
  # CSV serialization. No legacy actual values are used.
  wide_long_max_difference <- 0
  for (model in models) {
    matching_long <- match(
      paste(regenerated$date, regenerated$unit, model, sep="|"), long_key)
    if (anyNA(matching_long)) stop("Missing long forecast keys: ", model)
    if (!identical(regenerated_long$Horizon[matching_long],
                   regenerated$Horizon)) {
      stop("Long vs wide horizon mismatch: ", model)
    }
    value_gap <- abs(regenerated[[model]] -
                     as.numeric(regenerated_long$Predicted[matching_long]))
    if (anyNA(value_gap) || any(!is.finite(value_gap))) {
      stop("Regenerated wide-vs-long numeric mismatch: ", model)
    }
    wide_long_max_difference <- max(wide_long_max_difference, value_gap)
  }
  if (wide_long_max_difference > strict_tolerance) {
    stop("Regenerated WIDE vs LONG values mismatch: ",
         format(wide_long_max_difference, digits=12))
  }
  cat("Regenerated wide/long forecast reconciliation: PASS\n")
  cat("Maximum wide/long difference: ",
      format(wide_long_max_difference, digits=12), "\n", sep="")
  cat("Q3 actual column imported: NO (parser skipped actual)\n")

  # Prediction-only numeric comparison.
  differences <- list()
  z <- 0L
  for (model in models) {
    z <- z + 1L
    diff <- regenerated[[model]] - old[[model]]
    differences[[z]] <- data.frame(
      Forecast_Date=old$date,
      Unit=old$unit,
      Horizon=as.integer(match(old$date, target_dates)),
      Model=model,
      Original_Predicted=old[[model]],
      Regenerated_Predicted=regenerated[[model]],
      Regenerated_Minus_Original=diff,
      Abs_Prediction_Difference=abs(diff),
      Within_Strict_Tolerance=(abs(diff) <= strict_tolerance),
      Within_0_01_Case=(abs(diff) <= case_tolerance),
      stringsAsFactors=FALSE
    )
  }
  row_compare <- do.call(rbind, differences)
  rownames(row_compare) <- NULL
  if (nrow(row_compare) != 204L) stop("Expected 204 model prediction pairs")

  summary_group <- function(d, label, h=NA_integer_) {
    a <- d$Abs_Prediction_Difference
    data.frame(
      Model=label, Horizon=h, N=nrow(d),
      Identical_N=sum(a == 0),
      Within_1e_8_N=sum(a <= strict_tolerance),
      Above_1e_8_N=sum(a > strict_tolerance),
      Above_0_01_N=sum(a > case_tolerance),
      Mean_Abs_Prediction_Difference=mean(a),
      Median_Abs_Prediction_Difference=stats::median(a),
      Max_Abs_Prediction_Difference=max(a),
      Max_Signed_Difference=d$Regenerated_Minus_Original[
        which.max(a)],
      stringsAsFactors=FALSE
    )
  }
  summary_model <- do.call(rbind, lapply(models, function(model) {
    summary_group(row_compare[row_compare$Model == model, , drop=FALSE],
                  model)
  }))
  summary_horizon <- do.call(rbind, lapply(models, function(model) {
    do.call(rbind, lapply(1:3, function(h) {
      summary_group(row_compare[
        row_compare$Model == model & row_compare$Horizon == h,
        , drop=FALSE], model, h)
    }))
  }))
  all_strict <- all(row_compare$Within_Strict_Tolerance)

  cat("\n===== R42.2 -- SAVED vs REGENERATED (MODEL) =====\n")
  print(summary_model, row.names=FALSE, digits=10)
  cat("\n===== R42.3 -- SAVED vs REGENERATED (MODEL x HORIZON) =====\n")
  print(summary_horizon, row.names=FALSE, digits=10)
  cat("\n===== R42.4 -- LARGEST PREDICTION DIFFERENCES =====\n")
  ranked <- row_compare[order(-row_compare$Abs_Prediction_Difference,
                               row_compare$Model, row_compare$Forecast_Date,
                               row_compare$Unit), , drop=FALSE]
  print(utils::head(ranked[, c("Forecast_Date", "Unit", "Horizon", "Model",
                             "Original_Predicted", "Regenerated_Predicted",
                             "Regenerated_Minus_Original",
                             "Abs_Prediction_Difference")], 12L),
        row.names=FALSE, digits=10)
  cat("\n===== R42.5 -- REPRODUCIBILITY GATE =====\n")
  cat("Forecast keys and model coverage: PASS\n")
  cat("No realized Q3 targets entered comparison: PASS\n")
  cat("Regenerated wide/long consistency: PASS\n")
  cat("All 204 pairs within 1e-8 numeric tolerance: ",
      if (all_strict) "YES" else "NO", "\n", sep="")
  if (!all_strict) {
    cat("DISCREPANCIES REQUIRE EXPLANATION: do not claim exact\n")
    cat("reproduction of the old Phase 3 saved model predictions.\n")
    cat("Clean R41 forecasts may still support separately labeled\n")
    cat("retrospective backtesting after the provenance gate.\n")
  } else {
    cat("SAVED FORECAST VALUES NUMERICALLY REPRODUCED at 1e-8.\n")
  }
  cat("Prospective/pre-outcome forecast issuance: NOT established\n")
  cat("Performance evaluated or reliability policy selected: NO\n")

  # Output only to a completely new versioned folder after audits.
  if (file.exists(output_dir) || dir.exists(output_dir)) {
    stop("Output directory appeared; refusing overwrite")
  }
  if (!dir.create(output_dir, recursive=TRUE, showWarnings=FALSE)) {
    stop("Cannot create fresh output folder")
  }
  utils::write.csv(summary_model,
                   file.path(output_dir, "r42_model_prediction_comparison.csv"),
                   row.names=FALSE)
  utils::write.csv(summary_horizon,
                   file.path(output_dir, "r42_horizon_prediction_comparison.csv"),
                   row.names=FALSE)
  utils::write.csv(row_compare,
                   file.path(output_dir, "r42_row_prediction_differences.csv"),
                   row.names=FALSE)

  file_hashes <- data.frame(
    Artifact=names(paths), Path=unname(paths),
    MD5=unname(tools::md5sum(paths)), stringsAsFactors=FALSE
  )
  utils::write.csv(file_hashes,
                   file.path(output_dir, "r42_input_file_hashes.csv"),
                   row.names=FALSE)
  notes <- c(
    "R42 Q3 2026 PREDICTION-ONLY REPRODUCIBILITY AUDIT",
    paste("Created at:", as.character(Sys.time())),
    "This comparison is retrospective, not proof of prospective forecasts.",
    "Archived Phase 3 fixed-origin CSV had an 'actual' column, but R's",
    "read.csv(colClasses=...,'NULL',...) SKIPPED THE ACTUAL COLUMN.",
    "Q3 realized outcome values were not imported or used by R42.",
    "Only predictor/model forecast values were compared, 17 units x 3 months.",
    "Four models include Seasonal_Naive as an optional provenance control.",
    "R41 training source and data MD5s were rechecked before comparison.",
    "Original fixed CSV MD5 must match frozen R38/R39/R40 hash.",
    "Row pairing uses (Forecast_Date,Unit,Model) and exact horizon checks.",
    "Pointwise differences are regenerated forecast minus saved forecast.",
    "Strict diagnostic equivalence threshold is absolute difference <= 1e-8.",
    "0.01-case threshold is an additional descriptive diagnostic only.",
    "Model versions and stochastic computation may cause differences.",
    "An exact numeric match does not certify model hyperparameter-selection",
    "chronology or genuine forecast issuance before outcomes were known.",
    "An inequality does not make the new R41 rebuild invalid by itself.",
    "No Q3 actuals, reliability scores, MAE, RMSE or bootstrap used.",
    "No model trained. No old file or folder modified.",
    paste("All 204 predictions within 1e-8:", all_strict)
  )
  writeLines(notes, file.path(output_dir, "README_eligibility_limitations.txt"),
             useBytes=TRUE)

  cat("\n==========================================================\n")
  cat("R42 COMPLETE -- PREDICTION COMPARISON OUTPUT SAVED\n")
  cat("New directory: ", output_dir, "\n", sep="")
  cat("Model summary rows: ", nrow(summary_model), "\n", sep="")
  cat("Model/horizon rows: ", nrow(summary_horizon), "\n", sep="")
  cat("Row prediction comparisons: ", nrow(row_compare), "\n", sep="")
  cat("NO OLD FILES MODIFIED; NO Q3 ERROR METRICS COMPUTED\n")
  cat("==========================================================\n")

}, envir=new.env(parent=baseenv()))
