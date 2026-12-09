# ======================================================================
# R40 — PHASE 5C Q3 FIXED-ORIGIN SOURCE DEPENDENCY & SESSION AUDIT
# READ-ONLY | NO FORECAST MODEL FIT | NO FORECAST PERFORMANCE EVALUATION
#
# Purpose:
#   (A) check whether the saved primary/recovery source appears to keep
#       July–September observed outcomes OUT of fixed forecast generation;
#   (B) investigate the recovery script's reliance on RStudio workspace
#       models, which prevents source-only certification of saved forecasts;
#   (C) display the exact relevant source blocks for human inspection.
#
# This is a static review; it CANNOT prove an ex-ante prediction date,
# actual historical artifact creation, or that saved CSVs were generated
# by precisely these code versions and model objects.
# ======================================================================

local({
  root <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  files <- c(
    primary = file.path(root, "phase3_external_forecast.R"),
    recovery = file.path(root, "phase3_recovery_after_date_error.R"),
    fixed = file.path(root, "results", "phase3_external_2026Q3",
                      "phase3_fixed_origin_recursive_predictions.csv"),
    historical = file.path(root, "crime_data_cleaned.csv"),
    ml = file.path(root, "crime_ml_features.csv")
  )

  expected_hash <- c(
    primary = "861adce57bbb0bf6b2456aff6e1a9d0e",
    recovery = "5f7908050af0a1939a2bac18ff79656f",
    fixed = "888cef4f3eea694bea4cfe6fc431441c",
    historical = "458158f26d9384be0a2285a6728deca9",
    ml = "19a38d0b78248c74e47b3e7b99fa3073"
  )

  cat("\n============================================================\n")
  cat("R40 — Q3 FIXED-ORIGIN SOURCE / SESSION PROVENANCE AUDIT\n")
  cat("READ ONLY / NO FITTING / NO FORECAST ERROR ANALYSIS\n")
  cat("============================================================\n")

  if (!all(file.exists(files))) {
    stop("Missing expected input(s): ",
         paste(names(files)[!file.exists(files)], collapse = ", "))
  }
  hashes <- unname(tools::md5sum(files))
  names(hashes) <- names(files)
  print(data.frame(
    File = names(files),
    MD5 = hashes,
    Matches_R39 = unname(hashes == expected_hash[names(files)]),
    row.names = NULL
  ), row.names = FALSE)

  if (anyNA(hashes) || any(hashes != expected_hash[names(files)])) {
    stop("Input changed since R39. Stop before comparing differing versions.")
  }
  cat("R39 FILE IDENTITY RECONCILIATION: PASS\n")

  src <- readLines(files[["primary"]], warn = FALSE)
  rec <- readLines(files[["recovery"]], warn = FALSE)

  # Return a 1-based line-number range bounded by an unambiguous code marker.
  # No source execution or function evaluation is performed.
  span <- function(lines, begin, end, label) {
    s <- grep(begin, lines, perl = TRUE)
    if (length(s) != 1L) {
      stop("Cannot locate unique start of ", label, ": ", length(s))
    }
    e <- grep(end, lines, perl = TRUE)
    e <- e[e > s]
    if (!length(e)) stop("Cannot locate end of ", label)
    idx <- seq.int(s + 1L, e[1] - 1L)
    if (!length(idx)) stop("Empty code section for ", label)
    idx
  }
  section <- function(lines, idx) lines[idx]
  noncomment <- function(lines) {
    # Conservative line scan only. Not a complete R parser / dataflow proof.
    z <- sub("#.*$", "", lines)
    z[nzchar(trimws(z))]
  }
  has <- function(lines, pattern) {
    any(grepl(pattern, noncomment(lines), perl = TRUE))
  }
  hits <- function(lines, pattern) {
    grep(pattern, noncomment(lines), perl = TRUE, value = TRUE)
  }

  # Primary: Section 7 ends just before the first Q3 actual join.
  primary_forecast_idx <- span(
    src, "^\\s*#\\s*7\\.\\s*Track B",
    "^\\s*actual_key\\s*<-", "primary fixed forecast generation"
  )
  # Recovery: The method starts with resuming recursive forecasts and ends
  # just before the first Q3 actual join.
  recovery_forecast_idx <- span(
    rec, "^\\s*#\\s*1\\.\\s*Resume Track B",
    "^\\s*actual_key\\s*<-", "recovery fixed forecast generation"
  )

  primary_forecast <- section(src, primary_forecast_idx)
  recovery_forecast <- section(rec, recovery_forecast_idx)

  cat("\n===== R40.1 — STATIC FORECAST-DATAFLOW FLAGS =====\n")
  flags <- data.frame(
    Check = c(
      "Primary fixed training uses rows through June 2026",
      "Primary fixed RF is fitted from train_fixed",
      "Primary fixed XGBoost trained from train_fixed",
      "Primary fixed uses per-model recursive feature history",
      "Primary fixed appends RF predictions to RF history",
      "Primary fixed appends XGB predictions to XGB history",
      "Primary fixed SARIMA forecasts three steps",
      "Recovery rebuilds RF history from historical totals",
      "Recovery rebuilds XGB history from historical totals",
      "Recovery appends RF predictions to RF history",
      "Recovery appends XGB predictions to XGB history",
      "Recovery fixed SARIMA forecasts three steps"
    ),
    Seen = c(
      has(primary_forecast, "train_fixed\\s*<-\\s*ml\\[ml\\$date\\s*<=\\s*as.Date\\(\\\"2026-06-01\\\"\\)"),
      has(primary_forecast, "rf_fixed\\s*<-\\s*ranger::ranger"),
      has(primary_forecast, "xgb_fixed\\s*<-\\s*xgboost::xgb.train"),
      has(primary_forecast, "make_row\\(u,\\s*h_rf") &&
        has(primary_forecast, "make_row\\(u,\\s*h_xgb"),
      has(primary_forecast, "h_rf\\s*<-\\s*c\\(h_rf,\\s*p_rf\\)"),
      has(primary_forecast, "h_xgb\\s*<-\\s*c\\(h_xgb,\\s*p_xgb\\)"),
      has(primary_forecast, "forecast::forecast\\(fitted,\\s*h\\s*=\\s*3\\)"),
      has(recovery_forecast, "h_rf\\s*<-\\s*hu\\$total_cases"),
      has(recovery_forecast, "h_xgb\\s*<-\\s*hu\\$total_cases"),
      has(recovery_forecast, "h_rf\\s*<-\\s*c\\(h_rf,\\s*p_rf\\)"),
      has(recovery_forecast, "h_xgb\\s*<-\\s*c\\(h_xgb,\\s*p_xgb\\)"),
      has(recovery_forecast, "forecast::forecast\\(fitted,\\s*h\\s*=\\s*3\\)")
    ), stringsAsFactors = FALSE
  )
  print(flags, row.names = FALSE)
  cat("Static flags are clues, not runtime verification.\n")

  cat("\n===== R40.2 — Q3 ACTUAL ACCESS BEFORE FORECAST JOIN =====\n")
  # Check for mentions of Q3 target-outcome object names in sections of
  # primary and recovery source that build fixed forecasts.
  suspicious <- paste0(
    "\\bext\\s*(\\$|\\[)|\\bext_source\\b|",
    "\\bactual_match\\b|\\bfixed\\$actual\\b"
  )
  p_suspicious <- hits(primary_forecast, suspicious)
  r_suspicious <- hits(recovery_forecast, suspicious)
  cat("Primary pre-join Q3 actual references:", length(p_suspicious), "\n")
  if (length(p_suspicious)) print(p_suspicious)
  cat("Recovery pre-join Q3 actual references:", length(r_suspicious), "\n")
  if (length(r_suspicious)) print(r_suspicious)
  cat("NOTE: This line scan is NOT comprehensive variable lineage analysis.\n")

  cat("\n===== R40.3 — MODEL OBJECTS / SESSION DEPENDENCY =====\n")
  required_header <- rec[seq_len(min(40L, length(rec)))]
  cat("Recovery code first 40 lines (objects expected in workspace):\n")
  for (i in seq_along(required_header)) {
    cat(sprintf("%04d | %s\n", i, required_header[i]))
  }
  cached_names <- c("rf_fixed", "rf_fixed_levels", "xgb_fixed",
                    "xgb_train_fixed", "xgb_fixed_matrix")
  rec_require <- any(grepl("required_objects\\s*<-", rec, perl = TRUE))
  rec_fits_rf <- has(recovery_forecast, "rf_fixed\\s*<-\\s*ranger::ranger")
  rec_fits_xgb <- has(recovery_forecast, "xgb_fixed\\s*<-\\s*xgboost::xgb.train")
  cat("Recovery declares required workspace objects:", rec_require, "\n")
  cat("Recovery retrains RF inside fixed forecast section:", rec_fits_rf, "\n")
  cat("Recovery retrains XGB inside fixed forecast section:", rec_fits_xgb, "\n")
  cat("Cached RF/XGB object identity cannot be reconstructed from CSVs.\n")
  cat("Current RStudio workspace contents do NOT prove 2026-12-05 contents.\n")

  cat("\n===== R40.4 — FULL FORECAST-GENERATION SOURCE SEGMENTS =====\n")
  display <- function(lines, idx, title) {
    cat("\n--- ", title, " (", length(idx), " source lines) ---\n", sep = "")
    for (i in idx) cat(sprintf("%04d | %s\n", i, lines[i]))
  }
  display(src, primary_forecast_idx, "PRIMARY FIXED FORECAST SECTION")
  display(rec, recovery_forecast_idx, "RECOVERY FIXED FORECAST SECTION")

  cat("\n===== R40.5 — RECONSTRUCTED FEATURE-HISTORY TRACE =====\n")
  # Trace the documented recursive scheme without executing the original
  # model code. Importantly, Q3 actuals are NEVER read in this calculation.
  fixed <- read.csv(files[["fixed"]], stringsAsFactors = FALSE)
  hist <- read.csv(files[["historical"]], stringsAsFactors = FALSE)
  ml <- read.csv(files[["ml"]], stringsAsFactors = FALSE)
  dates <- c("2026-07-01", "2026-08-01", "2026-09-01")
  models <- c("Random_Forest", "XGBoost")
  units <- sort(unique(as.character(fixed$unit)))
  if (!all(c("date", "unit", "SARIMA", models, "actual") %in% names(fixed)) ||
      !all(c("date", "unit", "total_cases") %in% names(hist)) ||
      !all(c("date", "unit", "total_cases") %in% names(ml)) ||
      nrow(fixed) != 51L || length(units) != 17L ||
      anyNA(as.Date(fixed$date)) ||
      !setequal(as.character(unique(fixed$date)), dates)) {
    stop("Unexpected source table structure")
  }
  if (any(as.Date(hist$date) > as.Date("2026-06-01")) ||
      any(as.Date(ml$date) > as.Date("2026-06-01"))) {
    stop("Historical training file extends past June 2026")
  }
  if (anyDuplicated(paste(fixed$date, fixed$unit, sep = "|"))) {
    stop("Duplicate fixed forecast target key")
  }
  trace <- list()
  ii <- 0L
  for (model in models) {
    for (u in units) {
      hu <- hist[hist$unit == u, , drop = FALSE]
      hu <- hu[order(as.Date(hu$date)), , drop = FALSE]
      history <- as.numeric(hu$total_cases)
      if (nrow(hu) != 90L || anyNA(history) || any(!is.finite(history))) {
        stop("Invalid June-ended historical series: ", u)
      }
      if (max(as.Date(hu$date)) != as.Date("2026-06-01")) {
        stop("Unit history does not end June 2026: ", u)
      }
      # Forecast history begins with June 2026 observed outcome.
      for (j in seq_along(dates)) {
        d <- dates[j]
        row <- fixed[as.character(fixed$date) == d & fixed$unit == u,
                     , drop = FALSE]
        if (nrow(row) != 1L) stop("Missing fixed model forecast row")
        lag1_source <- if (j == 1L) "June_2026_observed" else
          paste0("Previous_month_", model, "_forecast")
        lag1 <- tail(history, 1L)
        predicted <- as.numeric(row[[model]])
        if (!is.finite(predicted) || predicted < 0) {
          stop("Invalid fixed forecast input: ", model, ", ", u, ", ", d)
        }
        ii <- ii + 1L
        trace[[ii]] <- data.frame(
          Model = model, Target = d, Unit = u,
          Lag1_Source_In_Reconstructed_Policy = lag1_source,
          stringsAsFactors = FALSE
        )
        # Feed the model's OWN saved prediction into the following step.
        history <- c(history, predicted)
      }
    }
  }
  trace <- do.call(rbind, trace)
  counts <- aggregate(
    list(Units = trace$Unit),
    by = trace[c("Model", "Target", "Lag1_Source_In_Reconstructed_Policy")],
    FUN = length
  )
  print(counts, row.names = FALSE)
  cat("IMPORTANT: This is the reconstructed intended dependency,\n")
  cat("NOT a replay or verification of the original model inputs.\n")
  cat("No Q3 target actuals were used in this reconstructed feature trace.\n")

  cat("\n===== R40.6 — CONSERVATIVE RESEARCH DECISION =====\n")
  code_indicators <- all(flags$Seen) &&
    length(p_suspicious) == 0L && length(r_suspicious) == 0L
  cat("STATIC FIXED-FORECAST DESIGN INDICATORS:",
      if (code_indicators) "CONSISTENT WITH NO LOOKAHEAD" else
        "NEEDS MANUAL SOURCE REVIEW", "\n")
  cat("RECOVERY OUTPUT MODEL OBJECT PROVENANCE: NOT CERTIFIED\n")
  cat("FORECASTS ISSUED BEFORE JUL-SEP TARGET OUTCOMES: NOT CERTIFIED\n")
  cat("JUNE 2026 SOURCE AVAILABILITY TIMESTAMP: NOT CERTIFIED\n")
  cat("Q3 INDEPENDENT PROSPECTIVE EVALUATION: NOT CERTIFIED\n")
  cat("NEXT: CLEAN-SESSION, NO-Q3-ACTUAL FORECAST REGENERATION\n")
  cat("      WITH RESULTS WRITTEN ONLY TO A NEW VERSIONED DIRECTORY.\n")
  cat("No forecasts fitted, no Q3 forecast accuracy computed.\n")
  cat("R40 COMPLETE — NO FILES WRITTEN OR MODIFIED.\n")
})
