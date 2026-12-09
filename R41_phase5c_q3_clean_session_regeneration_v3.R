# ============================================================================
# R41 -- PHASE 5C CLEAN-ROOM Q3 FIXED-ORIGIN FORECAST REGENERATION (v3 -- BASE-ONLY NAMESPACE FIX)
#
# Scientific status: RETROSPECTIVE BACKTEST REGENERATION, not prospective.
# Training cutoff: June 2026 (month label), not a verified issuance date.
# No Q3 actuals or Q3 lag/features are read. No forecast accuracy is computed.
#
# Input files read:
#   crime_data_cleaned.csv                (through June 2026 only)
#   crime_ml_features.csv                 (through June 2026 only)
#   phase3_external_forecast.R            (READ as text for literal parameters)
#
# Output: ONLY results/phase5c_q3_clean_rebuild_v3 (new folder, no overwrite).
# Uses newly fitted RF, XGBoost and SARIMA models, not recovered RStudio models.
# The same per-model recursive history design as the earlier Phase 3 code is used.
#
# To run in a clean process, from Windows Terminal (Rscript must be on PATH):
# Rscript --vanilla "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working/R41_phase5c_q3_clean_session_regeneration_v3.R"
# Or restart R in RStudio and source this file.
# ============================================================================

local({
  project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  historical_path <- file.path(project, "crime_data_cleaned.csv")
  ml_path <- file.path(project, "crime_ml_features.csv")
  source_path <- file.path(project, "phase3_external_forecast.R")
  self_path <- file.path(project, "R41_phase5c_q3_clean_session_regeneration_v3.R")
  out_dir <- file.path(project, "results", "phase5c_q3_clean_rebuild_v3")

  # Freeze source/data identity at the values verified by R39/R40.
  expected_md5 <- c(
    historical = "458158f26d9384be0a2285a6728deca9",
    ml = "19a38d0b78248c74e47b3e7b99fa3073",
    primary = "861adce57bbb0bf6b2456aff6e1a9d0e"
  )
  paths <- c(historical = historical_path, ml = ml_path,
             primary = source_path)

  cat("\n===========================================================\n")
  cat("R41 -- Q3 2026 CLEAN-ROOM FIXED-ORIGIN REGENERATION\n")
  cat("===========================================================\n")
  cat("Retrospective rebuild only; NOT proven pre-outcome issuance.\n")
  cat("No Q3 actual outcomes/features will be read.\n")
  cat("No original Phase 3, Phase 4, Phase 5, or 5B file overwritten.\n")
  cat("Output: ", out_dir, "\n", sep="")

  if (!all(file.exists(paths))) {
    stop("Missing input file(s): ", paste(names(paths)[!file.exists(paths)],
                                         collapse=", "))
  }
  if (file.exists(out_dir) || dir.exists(out_dir)) {
    stop("Output folder exists: ", out_dir,
         "\nTo avoid overwriting, do NOT rerun this v3 script.")
  }
  actual_md5 <- unname(tools::md5sum(paths))
  names(actual_md5) <- names(paths)
  print(data.frame(File=names(paths), Expected_MD5=expected_md5[names(paths)],
                   Actual_MD5=actual_md5, row.names=NULL))
  if (anyNA(actual_md5) ||
      any(actual_md5 != expected_md5[names(paths)])) {
    stop("R39/R40 SOURCE-DATA HASH CHECK FAILED. Inspect changed inputs; ",
         "no model trained and no files written.")
  }
  cat("R39/R40 input identity: PASS\n")

  required_pkgs <- c("forecast", "ranger", "xgboost")
  missing_pkgs <- required_pkgs[!vapply(
    required_pkgs, requireNamespace, logical(1), quietly=TRUE
  )]
  if (length(missing_pkgs)) {
    stop("Required R package(s) missing: ", paste(missing_pkgs, collapse=", "),
         ". Install them separately; no files written.")
  }

  # Read original generator configuration without executing the source.
  # Never source/execute phase3_external_forecast.R (it reads Q3 outcomes).
  exprs <- parse(file=source_path, keep.source=FALSE)
  assignment_rhs <- function(symbol) {
    candidates <- Filter(function(z) {
      is.call(z) && length(z) == 3L &&
        as.character(z[[1]]) %in% c("<-", "=") &&
        is.symbol(z[[2]]) && identical(as.character(z[[2]]), symbol)
    }, as.list(exprs))
    if (length(candidates) != 1L) {
      stop("Expected one top-level literal definition of ", symbol,
           " in original source, got ", length(candidates), ".")
    }
    candidates[[1]][[3]]
  }
  # The original source uses a verified safe SYMBOL binding in xgb_params:
  #   MASTER_SEED <- 123L
  #   xgb_params <- list(..., seed = MASTER_SEED)
  # v1 rejected that symbol because it accepted only self-contained literals.
  # Decode a deliberately small subset of the R AST; NEVER evaluate the
  # original generator, arbitrary function calls, or dynamic expressions.
  decode_config <- function(node, bindings=list()) {
    if (is.atomic(node)) {
      if (length(node) != 1L || is.na(node) ||
          (is.numeric(node) && !is.finite(node))) {
        stop("Configuration contains a non-scalar / non-finite literal")
      }
      return(node)
    }
    if (is.symbol(node)) {
      name <- as.character(node)
      if (!name %in% names(bindings)) {
        stop("Disallowed or unresolved configuration symbol: ", name,
             ". Only previously checked MASTER_SEED is permitted.")
      }
      return(bindings[[name]])
    }
    if (!is.call(node)) {
      stop("Unsupported configuration expression type")
    }
    op <- as.character(node[[1L]])
    if (op %in% c("list", "c")) {
      args <- as.list(node)[-1L]
      vals <- lapply(args, decode_config, bindings=bindings)
      names(vals) <- names(args)
      if (op == "list") return(vals)
      if (!length(vals) || !all(vapply(vals, is.atomic, logical(1)))) {
        stop("Unsupported c() configuration contents")
      }
      ans <- unlist(vals, use.names=FALSE)
      names(ans) <- names(args)
      return(ans)
    }
    if (op %in% c("+", "-") && length(node) == 2L) {
      val <- decode_config(node[[2L]], bindings=bindings)
      if (!is.numeric(val) || length(val) != 1L) {
        stop("Unary +/- configuration must have a numeric scalar")
      }
      if (op == "-") return(-val)
      return(+val)
    }
    stop("Unsafe/dynamic config operation not allowed: ", op)
  }

  seed_expr <- assignment_rhs("MASTER_SEED")
  param_expr <- assignment_rhs("xgb_params")
  MASTER_SEED <- decode_config(seed_expr)
  # The ONLY symbolic reference permitted inside xgb_params is MASTER_SEED.
  xgb_params <- decode_config(param_expr,
                              bindings=list(MASTER_SEED=MASTER_SEED))
  if (!is.numeric(MASTER_SEED) || length(MASTER_SEED) != 1L ||
      !is.finite(MASTER_SEED) || MASTER_SEED < 0 ||
      MASTER_SEED != as.integer(MASTER_SEED)) {
    stop("Invalid literal MASTER_SEED in original generator")
  }
  MASTER_SEED <- as.integer(MASTER_SEED)
  if (!is.list(xgb_params) || length(xgb_params) == 0L ||
      anyDuplicated(names(xgb_params)) ||
      any(!nzchar(names(xgb_params)))) {
    stop("Invalid literal xgb_params in original generator")
  }
  if (!"seed" %in% names(xgb_params) ||
      !identical(as.integer(xgb_params$seed), MASTER_SEED)) {
    stop("Original xgb_params$seed does not match verified MASTER_SEED")
  }
  cat("\nORIGINAL GENERATOR CONFIGURATION (READ-ONLY):\n")
  cat("MASTER_SEED: ", MASTER_SEED, "\n", sep="")
  print(xgb_params)
  cat("RF: 500 trees; mtry=3; min.node.size=10; permutation importance.\n")
  cat("XGBoost: 300 rounds; checked static parameters above.\n")
  cat("SARIMA: auto.arima seasonal=TRUE, stepwise=FALSE, approximation=FALSE.\n")

  # Historical and feature inputs contain no July--September 2026 outcomes.
  hist <- utils::read.csv(historical_path, stringsAsFactors=FALSE,
                          check.names=FALSE)
  ml <- utils::read.csv(ml_path, stringsAsFactors=FALSE,
                        check.names=FALSE)
  features <- c("unit", "year", "month_number", "lag_1", "lag_3",
                "lag_12", "rolling_mean_3", "rolling_mean_6")
  needed_hist <- c("date", "unit", "total_cases")
  needed_ml <- c("date", features, "total_cases")
  if (!all(needed_hist %in% names(hist)) ||
      !all(needed_ml %in% names(ml))) {
    stop("Missing historical or model-feature columns")
  }

  hist$date <- as.Date(hist$date)
  ml$date <- as.Date(ml$date)
  hist$unit <- trimws(as.character(hist$unit))
  ml$unit <- trimws(as.character(ml$unit))
  hist$total_cases <- as.numeric(hist$total_cases)
  ml$total_cases <- as.numeric(ml$total_cases)
  for (nm in setdiff(features, "unit")) ml[[nm]] <- as.numeric(ml[[nm]])
  if (anyNA(hist[, needed_hist]) || anyNA(ml[, needed_ml]) ||
      any(!is.finite(hist$total_cases)) ||
      any(!is.finite(as.matrix(ml[, setdiff(needed_ml,
                                           c("date", "unit"))]))) ||
      any(hist$total_cases < 0) || any(ml$total_cases < 0)) {
    stop("Historical/ML data contain missing or invalid values")
  }
  cutoff <- as.Date("2026-06-01")
  hist_expected <- seq(as.Date("2019-01-01"), cutoff, by="month")
  ml_expected <- seq(as.Date("2020-01-01"), cutoff, by="month")
  units <- sort(unique(hist$unit))
  if (length(units) != 17L || !setequal(units, unique(ml$unit)) ||
      nrow(hist) != 1530L || nrow(ml) != 1326L ||
      any(hist$date > cutoff) || any(ml$date > cutoff) ||
      anyDuplicated(hist[, c("unit", "date")]) ||
      anyDuplicated(ml[, c("unit", "date")])) {
    stop("Training cutoff, row count, units or uniqueness check failed")
  }
  if (length(hist_expected) != 90L || length(ml_expected) != 78L) {
    stop("Unexpected monthly calendar length")
  }

  # Audit all ML feature lags against history BEFORE the observation month.
  feature_mismatches <- character(0)
  tolerance <- 0.0011  # handles 3-decimal rounded rolling means
  for (u in units) {
    hu <- hist[hist$unit == u, , drop=FALSE]
    mu <- ml[ml$unit == u, , drop=FALSE]
    hu <- hu[order(hu$date), , drop=FALSE]
    mu <- mu[order(mu$date), , drop=FALSE]
    if (!identical(as.character(hu$date), as.character(hist_expected)) ||
        !identical(as.character(mu$date), as.character(ml_expected))) {
      stop("Missing or misordered calendar in unit ", u)
    }
    idx <- match(mu$date, hu$date)
    prev_values <- hu$total_cases
    target_feature_checks <- list(
      target=prev_values[idx],
      lag_1=prev_values[idx-1L],
      lag_3=prev_values[idx-3L],
      lag_12=prev_values[idx-12L],
      rolling_mean_3=vapply(idx, function(i)
        mean(prev_values[(i-3L):(i-1L)]), numeric(1)),
      rolling_mean_6=vapply(idx, function(i)
        mean(prev_values[(i-6L):(i-1L)]), numeric(1))
    )
    observed_values <- list(
      target=mu$total_cases, lag_1=mu$lag_1,
      lag_3=mu$lag_3, lag_12=mu$lag_12,
      rolling_mean_3=mu$rolling_mean_3,
      rolling_mean_6=mu$rolling_mean_6
    )
    for (nm in names(target_feature_checks)) {
      num_bad <- sum(abs(target_feature_checks[[nm]] -
                         observed_values[[nm]]) > tolerance)
      if (num_bad > 0L) {
        feature_mismatches <- c(feature_mismatches,
                                paste(u, nm, num_bad, sep=" / "))
      }
    }
    if (any(mu$year != as.integer(format(mu$date, "%Y"))) ||
        any(mu$month_number != as.integer(format(mu$date, "%m")))) {
      feature_mismatches <- c(feature_mismatches,
                              paste(u, "calendar-feature mismatch"))
    }
  }
  if (length(feature_mismatches)) {
    cat("ML FEATURE ORIGIN AUDIT FAILED:\n")
    print(utils::head(feature_mismatches, 40L))
    stop("Feature lag or target mismatch: possible leakage / data mismatch. ",
         "Aborting before fitting.")
  }
  cat("\nTRAINING DATA AUDIT: PASS\n")
  cat("Historical rows: ", nrow(hist), "; ML rows: ", nrow(ml), "\n", sep="")
  cat("All training dates <= June 2026 month label: PASS\n")
  cat("ML lag/rolling features use only previous observed months: PASS\n")
  cat("17 units, monthly calendar complete: PASS\n")

  # Identical fixed-origin RF/XGBoost parameters to primary generator.
  train_fixed <- ml[ml$date <= cutoff, , drop=FALSE]
  train_fixed <- train_fixed[order(train_fixed$date, train_fixed$unit), ,
                             drop=FALSE]
  if (nrow(train_fixed) != 1326L) stop("Incorrect training row count")

  cat("\nTRAINING NEW RF / XGBOOST OBJECTS FROM DISK INPUTS...\n")
  rf_train <- train_fixed[, c(features, "total_cases"), drop=FALSE]
  rf_train$unit <- factor(rf_train$unit)
  rf_levels <- levels(rf_train$unit)
  set.seed(MASTER_SEED)
  rf_model <- ranger::ranger(
    total_cases ~ ., data=rf_train, num.trees=500, mtry=3,
    min.node.size=10, importance="permutation",
    respect.unordered.factors="order", seed=MASTER_SEED
  )
  cat("New RF fitted.\n")

  xgb_train <- train_fixed[, features, drop=FALSE]
  xgb_train$unit <- factor(xgb_train$unit)
  xgb_matrix <- stats::model.matrix(~ . - 1, data=xgb_train)
  set.seed(MASTER_SEED)
  xgb_model <- xgboost::xgb.train(
    params=xgb_params,
    data=xgboost::xgb.DMatrix(data=xgb_matrix,
                             label=train_fixed$total_cases),
    nrounds=300, verbose=0
  )
  cat("New XGBoost fitted.\n")

  # The script runs in a deliberately base-only evaluation environment.
  # Therefore functions supplied by recommended R packages (e.g.,
  # utils::tail) must be namespace-qualified.
  # IMPORTANT: no future-month Q3 feature file is read here. Each model
  # maintains its own recursive history; we append its own predictions.
  future_dates <- as.Date(c("2026-07-01", "2026-08-01", "2026-09-01"))
  make_row <- function(u, h, date) {
    m <- length(h)
    if (m < 12L) stop("Insufficient historical values")
    data.frame(
      unit=u,
      year=as.integer(format(date, "%Y")),
      month_number=as.integer(format(date, "%m")),
      lag_1=h[m], lag_3=h[m-2L], lag_12=h[m-11L],
      rolling_mean_3=mean(utils::tail(h, 3)),
      rolling_mean_6=mean(utils::tail(h, 6)),
      stringsAsFactors=FALSE
    )
  }

  out_rows <- list()
  sarima_models <- list()
  k <- 0L
  for (u in units) {
    hu <- hist[hist$unit == u, , drop=FALSE]
    hu <- hu[order(hu$date), , drop=FALSE]
    if (nrow(hu) != 90L || max(hu$date) != cutoff) {
      stop("History length/cutoff failed: ", u)
    }
    h_rf <- hu$total_cases
    h_xgb <- hu$total_cases
    h_naive <- hu$total_cases

    # SARIMA gets the same 90-month history with no Q3 actual inputs.
    history_ts <- stats::ts(hu$total_cases, start=c(2019,1), frequency=12)
    sarima_models[[u]] <- forecast::auto.arima(
      history_ts, seasonal=TRUE, stepwise=FALSE, approximation=FALSE
    )
    sarima_pred <- as.numeric(forecast::forecast(
      sarima_models[[u]], h=3
    )$mean)

    for (j in seq_along(future_dates)) {
      d <- future_dates[j]  # Date-safe indexing; never for(d in Dates)
      rr <- make_row(u, h_rf, d)
      rr$unit <- factor(rr$unit, levels=rf_levels)
      rr <- rr[, features, drop=FALSE]
      p_rf <- as.numeric(stats::predict(rf_model, data=rr)$predictions)

      rx <- make_row(u, h_xgb, d)
      rx$unit <- factor(rx$unit, levels=levels(xgb_train$unit))
      rx <- rx[, features, drop=FALSE]
      mx <- stats::model.matrix(~ . - 1, data=rx)
      if (!identical(colnames(mx), colnames(xgb_matrix))) {
        stop("XGBoost design-column mismatch in ", u, " / ", as.character(d))
      }
      p_xgb <- as.numeric(stats::predict(
        xgb_model, xgboost::xgb.DMatrix(data=mx)
      ))
      p_naive <- as.numeric(h_naive[length(h_naive) - 11L])

      k <- k + 1L
      out_rows[[k]] <- data.frame(
        date=as.character(d), unit=u, Horizon=as.integer(j),
        SARIMA=sarima_pred[j], Random_Forest=p_rf,
        XGBoost=p_xgb, Seasonal_Naive=p_naive,
        stringsAsFactors=FALSE
      )
      h_rf <- c(h_rf, p_rf)
      h_xgb <- c(h_xgb, p_xgb)
      h_naive <- c(h_naive, p_naive)
    }
    cat("Completed fixed-origin unit: ", u, "\n", sep="")
  }

  predictions <- do.call(rbind, out_rows)
  predictions <- predictions[order(predictions$date, predictions$unit), ,
                             drop=FALSE]
  rownames(predictions) <- NULL
  model_names <- c("SARIMA", "Random_Forest", "XGBoost", "Seasonal_Naive")
  if (nrow(predictions) != 51L ||
      length(unique(predictions$unit)) != 17L ||
      any(table(predictions$date) != 17L) ||
      anyDuplicated(predictions[, c("date", "unit")]) ||
      !identical(sort(unique(predictions$date)), as.character(future_dates)) ||
      anyNA(predictions[, model_names]) ||
      any(!is.finite(as.matrix(predictions[, model_names])))) {
    stop("Generated prediction panel validation FAILED; no output written")
  }

  # Long format intentionally contains NO realized outcomes.
  long_rows <- list()
  z <- 0L
  for (model in model_names) {
    z <- z + 1L
    long_rows[[z]] <- data.frame(
      Information_Cutoff_Month="2026-06-01",
      Unit=predictions$unit,
      Forecast_Date=predictions$date,
      Horizon=predictions$Horizon,
      Model=model,
      Predicted=predictions[[model]],
      stringsAsFactors=FALSE
    )
  }
  predictions_long <- do.call(rbind, long_rows)
  predictions_long <- predictions_long[order(
    predictions_long$Forecast_Date, predictions_long$Unit,
    predictions_long$Model
  ), , drop=FALSE]
  rownames(predictions_long) <- NULL
  if (nrow(predictions_long) != 204L ||
      anyDuplicated(predictions_long[, c("Unit", "Forecast_Date", "Model")])) {
    stop("Generated long-format validation FAILED")
  }

  cat("\n===== R41.1 -- GENERATION VALIDATION =====\n")
  cat("Source/data hashes: PASS\n")
  cat("Q3 outcome data READ: NO\n")
  cat("Training sample includes only <= June 2026 labels: PASS\n")
  cat("RF and XGBoost fitted in R41: YES\n")
  cat("SARIMA refitted for 17 units in R41: YES\n")
  cat("Fixed-origin wide rows: ", nrow(predictions), "\n", sep="")
  cat("Fixed-origin long predictions: ", nrow(predictions_long), "\n", sep="")
  cat("Negative raw forecast counts by model:\n")
  print(colSums(predictions[, model_names] < 0))
  cat("Forecast MAE/RMSE/actual outcome metrics: NOT CALCULATED\n")

  # Write only AFTER successful training and panel validation.
  if (file.exists(out_dir) || dir.exists(out_dir)) {
    stop("Output folder appeared during fitting; no overwrite permitted")
  }
  if (!dir.create(out_dir, recursive=TRUE, showWarnings=FALSE)) {
    stop("Failed to create fresh output directory")
  }
  utils::write.csv(predictions, file.path(out_dir,
    "q3_fixed_origin_regenerated_predictions_wide_NO_ACTUAL.csv"),
    row.names=FALSE)
  utils::write.csv(predictions_long, file.path(out_dir,
    "q3_fixed_origin_regenerated_predictions_long_NO_ACTUAL.csv"),
    row.names=FALSE)
  saveRDS(rf_model, file.path(out_dir, "new_rf_fixed_model.rds"))
  saveRDS(xgb_model, file.path(out_dir, "new_xgb_fixed_model.rds"))
  saveRDS(sarima_models, file.path(out_dir, "new_sarima_fixed_models.rds"))

  manifest <- data.frame(
    Input_File=c(names(paths), "R41_script"),
    Path=c(unname(paths), self_path),
    MD5=c(unname(actual_md5),
          if (file.exists(self_path)) unname(tools::md5sum(self_path))
          else NA_character_),
    stringsAsFactors=FALSE
  )
  utils::write.csv(manifest, file.path(out_dir, "input_manifest_md5.csv"),
                   row.names=FALSE)
  versions <- data.frame(
    Package=c("R", required_pkgs),
    Version=c(R.version.string,
              vapply(required_pkgs, function(pkg)
                as.character(utils::packageVersion(pkg)), character(1))),
    stringsAsFactors=FALSE
  )
  utils::write.csv(versions,
    file.path(out_dir, "software_versions.csv"), row.names=FALSE)
  utils::capture.output(utils::sessionInfo(), file=file.path(out_dir,
    "sessionInfo.txt"))

  notes <- c(
    "PHASE 5C -- R41 CLEAN-ROOM Q3 2026 FIXED-ORIGIN REGENERATION",
    "THIS IS RETROSPECTIVE. NOT VALIDATED AS A PROSPECTIVE FORECAST.",
    paste("R generation system timestamp:", Sys.time()),
    "Information cutoff MONTH LABEL: June 2026 (2026-06-01).",
    "This label is not a proof of when June totals were publicly released.",
    "No July, August, or September actuals or external feature files are read.",
    "Only crime_data_cleaned.csv, crime_ml_features.csv and primary source",
    "are read; the primary source is PARSED FOR SAFE STATIC CONFIG ONLY, NEVER RUN.",
    "Original source/data hashes must match R39/R40 values.",
    "Config AST permits only literal values and the verified MASTER_SEED binding.",
    "RF and XGBoost are fit from scratch with fixed June 2026 cutoff.",
    "SARIMA models are fit from scratch for the 17 units.",
    "August and September RF/XGBoost inputs recursively use previous",
    "predictions from the SAME model and not observed Q3 totals.",
    "Forecasts are generated prior to any join with observed Q3 outcomes.",
    "No evaluation statistics or model selection is performed here.",
    paste("MASTER_SEED:", MASTER_SEED),
    paste("XGBoost params:", paste(
      paste(names(xgb_params), unlist(xgb_params), sep="="),
      collapse="; ")),
    "Model hyperparameters were taken from existing generator source,",
    "not tuned against July-September 2026 performance in this step.",
    "This does NOT establish that the original hyperparameters were",
    "selected without examining later results in the broader project.",
    "Existing Phase 3 fixed-origin CSVs may be compared in a LATER",
    "prediction-only audit; they were never consulted during fitting.",
    "R41 does not modify any pre-existing file or result folder."
  )
  writeLines(notes, file.path(out_dir,
    "README_methods_provenance_limitations.txt"), useBytes=TRUE)

  cat("\n===========================================================\n")
  cat("R41 COMPLETED -- NEW FORECAST PANEL SAVED\n")
  cat("Output folder: ", out_dir, "\n", sep="")
  cat("Files include wide+long NO-ACTUAL forecasts, new model RDS,\n")
  cat("input hashes, package versions, session info, README.\n")
  cat("All prior experiment files UNMODIFIED.\n")
  cat("NEXT GATE: verify saved-vs-rebuilt FORECASTS WITHOUT ACTUALS.\n")
  cat("===========================================================\n")

}, envir=new.env(parent=baseenv()))
