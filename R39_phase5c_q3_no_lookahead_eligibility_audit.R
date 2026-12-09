# =====================================================================
# R39 — PHASE 5C Q3 2026 NO-LOOKAHEAD & PROVENANCE ELIGIBILITY AUDIT
# =====================================================================
# PURPOSE: Determine whether the archived July–September 2026 fixed-origin
#          forecasts can be considered for a NEW retrospective out-of-time
#          evaluation, without examining forecast performance.
#
# READ ONLY. DOES NOT execute generation scripts, train models, compare
# predictions to actuals, compute forecast errors, or modify any file.
# A source-code scan is evidence, NOT proof that historical outputs were
# issued before the target outcomes became known.
# =====================================================================

local({
  project <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  q3_dir <- file.path(project, "results", "phase3_external_2026Q3")
  files <- c(
    fixed = file.path(q3_dir, "phase3_fixed_origin_recursive_predictions.csv"),
    rolling = file.path(q3_dir, "phase3_rolling_one_step_predictions.csv"),
    features = file.path(project, "working_data", "external_2026Q3_features.csv"),
    historical = file.path(project, "crime_data_cleaned.csv"),
    ml = file.path(project, "crime_ml_features.csv"),
    source_primary = file.path(project, "phase3_external_forecast.R"),
    source_recovery = file.path(project, "phase3_recovery_after_date_error.R")
  )

  cat("\n============================================================\n")
  cat("R39 — Q3 FIXED-ORIGIN PROVENANCE / NO-LOOKAHEAD ELIGIBILITY\n")
  cat("============================================================\n")
  cat("READ ONLY — NO FORECAST PERFORMANCE OR ERROR METRICS\n")

  missing <- names(files)[!file.exists(files)]
  if (length(missing)) {
    stop("Missing mandatory artifact(s): ", paste(missing, collapse = ", "))
  }

  csv <- function(path) {
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  }
  fixed <- csv(files[["fixed"]])
  rolling <- csv(files[["rolling"]])
  features <- csv(files[["features"]])
  historical <- csv(files[["historical"]])
  ml <- csv(files[["ml"]])

  expected_wide <- c(
    "date", "unit", "actual", "SARIMA", "Random_Forest",
    "XGBoost", "Seasonal_Naive"
  )
  expected_targets <- as.Date(c(
    "2026-07-01", "2026-08-01", "2026-09-01"
  ))
  expected_models <- c("SARIMA", "Random_Forest", "XGBoost")

  cat("\n===== R39.1 — FILE IDENTITIES / POSSIBLE REWRITES =====\n")
  hashes <- tools::md5sum(files)
  info <- file.info(files)
  print(data.frame(
    Artifact = names(files),
    MD5 = unname(hashes),
    Size_Bytes = info$size,
    Modified_Local = format(info$mtime, "%Y-%m-%d %H:%M:%S %z"),
    row.names = NULL
  ), row.names = FALSE)
  cat("WARNING: file modification timestamps do NOT prove forecast issue time.\n")
  cat("The recovery script may have regenerated/replaced CSVs.\n")

  cat("\n===== R39.2 — FIXED AND ROLLING PANEL STRUCTURE =====\n")
  if (!setequal(names(fixed), expected_wide) ||
      !setequal(names(rolling), expected_wide)) {
    stop("Unexpected wide prediction schema; review manually")
  }

  for (name in c("fixed", "rolling")) {
    dat <- if (name == "fixed") fixed else rolling
    dt <- as.Date(dat$date)
    units <- sort(unique(trimws(dat$unit)))
    key <- paste(dt, dat$unit, sep = "|")
    cat("\n", toupper(name), ":\n", sep = "")
    cat("Rows: ", nrow(dat), " | units: ", length(units),
        " | date counts: ", paste(as.vector(table(dt)), collapse = ","),
        "\n", sep = "")
    cat("Dates: ", paste(sort(unique(as.character(dt))), collapse = ", "),
        "\n", sep = "")
    cat("Duplicate (date, unit) keys: ", sum(duplicated(key)), "\n", sep = "")
    if (nrow(dat) != 51L || length(units) != 17L ||
        anyNA(dt) || !identical(sort(unique(dt)), expected_targets) ||
        any(table(dt) != 17L) || anyDuplicated(key)) {
      stop("Incomplete or invalid ", name, " forecast panel")
    }
    nums <- c("actual", expected_models, "Seasonal_Naive")
    for (nm in nums) {
      z <- suppressWarnings(as.numeric(dat[[nm]]))
      if (anyNA(z) || any(!is.finite(z))) {
        stop("Missing/nonfinite numeric values in ", name, "$", nm)
      }
    }
  }

  fixed_key <- paste(as.character(as.Date(fixed$date)), fixed$unit, sep = "|")
  roll_key <- paste(as.character(as.Date(rolling$date)), rolling$unit, sep = "|")
  same_keys <- setequal(fixed_key, roll_key)
  if (!same_keys) stop("Fixed and rolling target keys do not align")
  roll_aligned <- rolling[match(fixed_key, roll_key), , drop = FALSE]
  same_actual <- identical(
    as.numeric(fixed$actual), as.numeric(roll_aligned$actual)
  )
  cat("\nFixed / rolling target key alignment: ",
      if (same_keys) "PASS" else "FAIL", "\n", sep = "")
  cat("Fixed / rolling observed actual equality: ",
      if (same_actual) "PASS" else "FAIL", "\n", sep = "")
  if (!same_actual) stop("Conflicting actual targets between fixed and rolling")
  cat("Both are wide-format stored predictions with NO per-row issue timestamp.\n")
  cat("No performance or prediction-error comparison has been performed.\n")

  cat("\n===== R39.3 — HISTORICAL TRAINING DATA CUTOFF =====\n")
  if (!all(c("date", "unit", "total_cases") %in% names(historical))) {
    stop("Historical data schema lacks date/unit/total_cases")
  }
  if (!all(c("date", "unit", "total_cases") %in% names(ml))) {
    stop("Model-training feature schema lacks date/unit/total_cases")
  }
  hist_dates <- as.Date(historical$date)
  ml_dates <- as.Date(ml$date)
  cat("Historical data date span: ",
      paste(range(hist_dates), collapse = " to "), "\n", sep = "")
  cat("Model-feature date span: ",
      paste(range(ml_dates), collapse = " to "), "\n", sep = "")
  cat("Historical rows: ", nrow(historical),
      " | model-feature rows: ", nrow(ml), "\n", sep = "")
  cat("Rows with target date AFTER 2026-06-01: historical=",
      sum(hist_dates > as.Date("2026-06-01"), na.rm = TRUE),
      ", model-features=",
      sum(ml_dates > as.Date("2026-06-01"), na.rm = TRUE), "\n", sep = "")
  if (anyNA(hist_dates) || anyNA(ml_dates) ||
      any(hist_dates > as.Date("2026-06-01")) ||
      any(ml_dates > as.Date("2026-06-01"))) {
    stop("Historical input extends beyond declared June 2026 cutoff")
  }
  cat("CRITICAL: 2026-06-01 is a MONTH LABEL, not a proven June 1 issue time.\n")
  cat("June 2026 totals require end-of-June availability / release evidence.\n")

  cat("\n===== R39.4 — Q3 FEATURE TARGET-LEAKAGE RISK =====\n")
  if (!all(c("date", "unit", "lag_1", "total_cases") %in%
           names(features))) stop("Q3 feature schema mismatch")
  feature_date <- as.Date(features$date)
  if (nrow(features) != 51L || anyNA(feature_date) ||
      !identical(sort(unique(feature_date)), expected_targets)) {
    stop("Unexpected Q3 feature dates")
  }
  feature_key <- paste(features$unit, feature_date, sep = "|")
  if (anyDuplicated(feature_key)) stop("Duplicate Q3 feature rows")
  matches_previous_actual <- function(target, previous) {
    z <- features[feature_date == as.Date(target), , drop = FALSE]
    prior <- features[feature_date == as.Date(previous), , drop = FALSE]
    ind <- match(z$unit, prior$unit)
    if (anyNA(ind)) stop("Q3 unit mismatch for lag check")
    sum(abs(as.numeric(z$lag_1) -
            as.numeric(prior$total_cases[ind])) < 1e-8)
  }
  n_aug <- matches_previous_actual("2026-08-01", "2026-07-01")
  n_sep <- matches_previous_actual("2026-09-01", "2026-08-01")
  cat("August lag_1 matches July ACTUAL totals: ", n_aug, "/17\n", sep = "")
  cat("September lag_1 matches August ACTUAL totals: ", n_sep, "/17\n", sep = "")
  cat("This is valid for rolling one-step AFTER earlier actuals become known,\n")
  cat("but these features must NOT feed a June-end fixed 3-month forecast.\n")
  cat("Do not infer Q3 fixed-origin leakage from this feature file alone.\n")

  cat("\n===== R39.5 — STATIC SOURCE PROVENANCE REVIEW =====\n")
  # Both sources must be inspected because a date-recovery script is able to
  # rewrite the final Q3 output, which makes generator identity ambiguous.
  primary <- readLines(files[["source_primary"]], warn = FALSE)
  recovery <- readLines(files[["source_recovery"]], warn = FALSE)
  cat("Primary generator lines: ", length(primary), "\n", sep = "")
  cat("Recovery generator lines: ", length(recovery), "\n", sep = "")

  patterns <- c(
    "train_fixed", "2026-06-01", "make_row", "recursive", "rf_fixed",
    "xgb_fixed", "sarima_fixed", "auto.arima", "forecast\\(",
    "ext_rf", "ext_xgb", "rf_roll", "xgb_roll", "ext_source",
    "fixed <-", "rolling <-", "fixed_metrics", "predict\\(",
    "write.csv", "source\\(", "read.csv", "load\\(",
    "fit", "refit", "actual", "total_cases", "date_error",
    "historical", "phase3_fixed_origin_recursive_predictions"
  )
  pattern <- paste(patterns, collapse = "|")

  excerpt <- function(lines, label, max_output_lines = 155L) {
    hit <- grep(pattern, lines, ignore.case = TRUE, perl = TRUE)
    if (!length(hit)) {
      cat(label, ": no matches\n", sep = "")
      return(invisible(NULL))
    }
    # Combine nearby context to understand actual source code, not just
    # keywords. Give earlier matches precedence if the source is long.
    context <- sort(unique(unlist(lapply(hit, function(i) {
      seq.int(max(1L, i - 2L), min(length(lines), i + 3L))
    }))))
    total <- length(context)
    if (total > max_output_lines) {
      idx <- unique(as.integer(round(seq(1, total,
                                         length.out = max_output_lines))))
      context <- context[idx]
    }
    cat("\n", label, " | matched original lines: ", length(hit),
        " | source lines shown: ", length(context), "/", total, "\n",
        sep = "")
    prev <- 0L
    for (i in context) {
      if (i > prev + 1L) cat("   ...\n")
      cat(sprintf("%04d | %s\n", i, lines[[i]]))
      prev <- i
    }
    if (total > max_output_lines) {
      cat("NOTE: Source excerpts sampled; manual review of full code still required.\n")
    }
  }
  excerpt(primary, "PRIMARY: phase3_external_forecast.R")
  excerpt(recovery, "RECOVERY: phase3_recovery_after_date_error.R")

  # Only static literal-pattern flags: a flag is not a causal leak finding.
  has <- function(z, p) any(grepl(p, z, ignore.case = TRUE, perl = TRUE))
  cat("\nSTATIC CODE EVIDENCE FLAGS (not a verified no-leakage certificate):\n")
  flags <- data.frame(
    Condition = c(
      "Primary declares fixed June-end training cutoff",
      "Primary references recursive fixed predictions",
      "Primary references Q3 actual-outcome source",
      "Recovery references fixed June cutoff",
      "Recovery can overwrite fixed-origin prediction CSV"
    ),
    Found = c(
      has(primary, "train_fixed.*2026-06-01|ml\\$date.*2026-06-01"),
      has(primary, "recursive|make_row"),
      has(primary, "ext_source|external.*2026Q3"),
      has(recovery, "2026-06-01"),
      has(recovery, "phase3_fixed_origin_recursive_predictions\\.csv")
    )
  )
  print(flags, row.names = FALSE)

  cat("\n===== R39.6 — CONSERVATIVE ELIGIBILITY DECISION =====\n")
  cat("STRUCTURAL Q3 TARGET/MODEL COVERAGE: PASS\n")
  cat("SOURCE-LEVEL NO-LOOKAHEAD CERTIFICATION: NOT YET ESTABLISHED\n")
  cat("JUNE 2026 DATA RELEASE TIMING: NOT ESTABLISHED\n")
  cat("PRE-OUTCOME FORECAST CREATION TIMESTAMP: NOT ESTABLISHED\n")
  cat("FUTURE VALIDATION CATEGORY: POSSIBLE RETROSPECTIVE OOT BACKTEST\n")
  cat("NOT appropriate to claim: prospective or originally issued ex-ante.\n")
  cat("DO NOT COMPUTE Q3 PERFORMANCE UNTIL SOURCE SECTIONS REVIEWED.\n")
  cat("NO FILES WRITTEN, NO MODELS TRAINED, NO ERRORS EVALUATED.\n")
  cat("R39 COMPLETE.\n")
})
