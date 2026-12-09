# =====================================================================
# R37 — PHASE 5C: INDEPENDENT TEMPORAL VALIDATION FEASIBILITY AUDIT
#
# READ ONLY. NO MODEL FITTING. NO BOOTSTRAP. NO CSV MODIFICATION.
# PURPOSE: freeze existing evidence boundaries, inspect whether a NEW
#          forecast-origin test exists, and find candidate actual data.
# This script does NOT claim that a structurally complete CSV contains
# forecasts generated prospectively. That provenance requires evidence.
# =====================================================================

local({
  root <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  repro <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest"
  folders <- c(root, repro)
  folders <- folders[dir.exists(folders)]
  if (!length(folders)) stop("Project folders were not found.")

  dir42 <- file.path(root, "results", "phase4_2_historical_origin_robustness")
  file42 <- file.path(dir42, "phase4_2_historical_origin_predictions.csv")
  score_file <- file.path(root, "results", "phase5b_reconstruction_v2",
                          "phase5b_row_level_risk_scores.csv")
  paired_file <- file.path(root, "results", "phase5b_reconstruction_v2",
                           "phase5b_paired_differences.csv")
  needed_files <- c(file42, score_file, paired_file)
  if (!all(file.exists(needed_files))) {
    stop("Missing required input(s):\n",
         paste(needed_files[!file.exists(needed_files)], collapse = "\n"))
  }

  cat("\n=============================================================\n")
  cat("R37 — PHASE 5C INDEPENDENT-TEST FEASIBILITY CHECK\n")
  cat("READ ONLY / NO RE-TRAINING / NO MODEL SELECTION\n")
  cat("=============================================================\n")

  read_clean <- function(path) {
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  }
  ph4 <- read_clean(file42)
  scores <- read_clean(score_file)
  paired <- read_clean(paired_file)

  require_cols <- function(df, cols, label) {
    miss <- setdiff(cols, names(df))
    if (length(miss)) stop(label, " missing: ", paste(miss, collapse = ", "))
  }
  origin_schema <- c("Origin", "Unit", "Forecast_Date", "Horizon",
                     "Model", "Actual", "Predicted")
  require_cols(ph4, origin_schema, "Phase 4.2 predictions")
  require_cols(scores, c("Test_Origin", "Forecast_Date", "Model", "Unit",
                         "Horizon", "Actual_Error", "Baseline_Risk",
                         "Extended_Risk"), "Phase 5B scores")
  require_cols(paired, c("Test_Origin", "Model", "MAE_Difference"),
               "Phase 5B paired differences")

  ph4$Origin <- as.Date(ph4$Origin)
  ph4$Forecast_Date <- as.Date(ph4$Forecast_Date)
  ph4$Horizon <- as.integer(ph4$Horizon)
  ph4$Model <- trimws(as.character(ph4$Model))
  ph4$Unit <- trimws(as.character(ph4$Unit))
  ph4$Actual <- as.numeric(ph4$Actual)
  ph4$Predicted <- as.numeric(ph4$Predicted)
  scores$Test_Origin <- as.Date(scores$Test_Origin)
  scores$Forecast_Date <- as.Date(scores$Forecast_Date)
  scores$Horizon <- as.integer(scores$Horizon)

  if (nrow(ph4) != 1020L || nrow(scores) != 306L) {
    stop("Unexpected source row counts (1020 / 306 expected).")
  }
  if (anyNA(ph4[, origin_schema]) ||
      anyNA(scores[, c("Test_Origin", "Forecast_Date", "Model",
                        "Unit", "Horizon", "Actual_Error")]) ||
      any(!is.finite(ph4$Actual)) ||
      any(!is.finite(ph4$Predicted))) {
    stop("Source files contain missing/nonfinite values")
  }
  mon <- function(date) {
    12L * as.integer(format(date, "%Y")) + as.integer(format(date, "%m"))
  }
  if (any(ph4$Forecast_Date <= ph4$Origin) ||
      any(mon(ph4$Forecast_Date) - mon(ph4$Origin) != ph4$Horizon) ||
      any(mon(scores$Forecast_Date) - mon(scores$Test_Origin) !=
          scores$Horizon)) {
    stop("Origin / forecast-date / horizon validation failed")
  }
  if (anyDuplicated(ph4[c("Origin", "Model", "Unit", "Horizon")]) ||
      anyDuplicated(scores[c("Test_Origin", "Model", "Unit", "Horizon")])) {
    stop("Duplicate forecast keys detected")
  }
  evaluated_origins <- sort(unique(scores$Test_Origin))
  if (!identical(as.character(evaluated_origins),
                 c("2025-06-01", "2025-12-01"))) {
    stop("The frozen 2025 experimental origins changed")
  }
  max_old_origin <- max(evaluated_origins)
  max_old_target <- max(scores$Forecast_Date)
  expected_models <- c("SARIMA", "Random_Forest", "XGBoost")
  expected_units <- sort(unique(scores$Unit))
  if (length(expected_units) != 17L ||
      !setequal(unique(scores$Model), expected_models) ||
      !identical(sort(unique(scores$Horizon)), 1:3)) {
    stop("Frozen design has unexpected model/unit/horizon coverage")
  }

  cat("\n===== R37.1 — FROZEN EVIDENCE BOUNDARY =====\n")
  cat("Existing test origins:",
      paste(as.character(evaluated_origins), collapse = ", "), "\n")
  cat("Most recent existing test origin:", as.character(max_old_origin), "\n")
  cat("Latest already-evaluated target month:",
      as.character(max_old_target), "\n")
  cat("Latest Phase 4.2 saved forecast origin:",
      as.character(max(ph4$Origin)), "\n")
  cat("Historical prediction rows:", nrow(ph4), "\n")
  cat("Existing Phase 5B risk-score rows:", nrow(scores), "\n")
  cat("Existing Phase 5B paired rows:", nrow(paired), "\n")
  cat("Next independent origin must be later than:",
      as.character(max_old_origin), "\n")
  cat("Its forecast target months must ALL be later than:",
      as.character(max_old_target), "\n")
  cat("New origin cannot be selected based on good model performance.\n")

  # All CSVs only. Avoid repeating the extensive R29/R30 source search.
  csv_files <- unique(unlist(lapply(folders, function(p) {
    list.files(p, pattern = "\\.csv$", recursive = TRUE,
               ignore.case = TRUE, full.names = TRUE)
  })))
  csv_files <- csv_files[file.exists(csv_files)]
  cat("\n===== R37.2 — STRUCTURAL FORECAST CANDIDATE INVENTORY =====\n")
  cat("CSV files inspected by header:", length(csv_files), "\n")

  forecast_candidates <- list()
  observation_candidates <- list()

  for (file in csv_files) {
    sz <- file.info(file)$size
    if (!is.finite(sz) || sz > 100 * 1024^2) next
    hdr <- tryCatch(
      names(read.csv(file, nrows = 0, check.names = FALSE)),
      error = function(e) character()
    )
    if (!length(hdr)) next

    if (all(origin_schema %in% hdr)) {
      z <- tryCatch(read_clean(file), error = function(e) NULL)
      if (is.null(z)) next
      orig <- as.Date(z$Origin)
      targ <- as.Date(z$Forecast_Date)
      h <- suppressWarnings(as.integer(z$Horizon))
      m <- trimws(as.character(z$Model))
      u <- trimws(as.character(z$Unit))
      actual <- suppressWarnings(as.numeric(z$Actual))
      pred <- suppressWarnings(as.numeric(z$Predicted))
      good <- !is.na(orig) & !is.na(targ) & !is.na(h) &
        is.finite(actual) & is.finite(pred) & !is.na(m) & !is.na(u)
      eligible <- good & orig > max_old_origin & targ > max_old_target &
        m %in% expected_models & u %in% expected_units
      eligible[is.na(eligible)] <- FALSE
      forecast_candidates[[length(forecast_candidates) + 1L]] <- list(
        file = file, rows = nrow(z), max_origin = if (any(good))
          as.character(max(orig[good])) else "NA",
        candidate_rows = sum(eligible),
        distinct_candidate_origins = if (any(eligible))
          paste(sort(unique(as.character(orig[eligible]))), collapse = ", ")
          else "none",
        eligible_data = if (any(eligible)) z[eligible, , drop = FALSE]
                        else NULL
      )
      next
    }

    # Search for independent observed totals. This is an inventory,
    # NOT a declaration that any file is an authentic ground-truth source.
    low <- tolower(trimws(hdr))
    u_col <- which(low %in% c("unit", "region", "police_unit"))[1]
    d_col <- which(low %in% c("date", "forecast_date", "month_date"))[1]
    a_col <- which(low %in% c("actual", "total_cases", "observed"))[1]
    if (anyNA(c(u_col, d_col, a_col))) next
    z <- tryCatch(read_clean(file), error = function(e) NULL)
    if (is.null(z)) next
    dt <- suppressWarnings(as.Date(z[[d_col]]))
    val <- suppressWarnings(as.numeric(z[[a_col]]))
    valid <- !is.na(dt) & is.finite(val) & val >= 0
    units_found <- unique(trimws(as.character(z[[u_col]][valid])))
    if (!any(valid)) next
    after <- sum(valid & dt > max_old_target, na.rm = TRUE)
    if (after == 0L) next
    observation_candidates[[length(observation_candidates) + 1L]] <- list(
      file = file, rows_after_old_target = after,
      max_date = as.character(max(dt[valid])),
      expected_units_covered = sum(expected_units %in% units_found)
    )
  }

  cat("Files with exact Origin/Unit/Forecast_Date/Horizon/Model/Actual/Predicted schema:",
      length(forecast_candidates), "\n")
  if (length(forecast_candidates)) {
    for (f in forecast_candidates) {
      cat("\nFILE:", f$file, "\n")
      cat("Rows:", f$rows,
          "| latest origin:", f$max_origin,
          "| new eligible rows:", f$candidate_rows, "\n")
      cat("New eligible origin(s):", f$distinct_candidate_origins, "\n")
    }
  }

  # Structural certification requires complete NEW 17-unit x 3-horizon
  # predictions for every one of the three existing forecasting models.
  # Ex ante origin-level model provenance is a SEPARATE required check.
  complete_new <- list()
  for (f in forecast_candidates) {
    z <- f$eligible_data
    if (is.null(z) || !nrow(z)) next
    for (org in sort(unique(as.character(z$Origin)))) {
      s <- z[as.character(z$Origin) == org, , drop = FALSE]
      row_keys <- paste(s$Model, s$Unit, s$Horizon, sep = "|")
      total_expected <- length(expected_models) *
        length(expected_units) * 3L
      all_keys <- as.vector(outer(
        expected_models, expected_units,
        FUN = function(model, unit) paste(model, unit, sep = "|")
      ))
      full_keys <- unlist(lapply(all_keys, function(k) {
        paste(k, 1:3, sep = "|")
      }), use.names = FALSE)
      full_coverage <- nrow(s) == total_expected &&
        !anyDuplicated(row_keys) &&
        setequal(row_keys, full_keys)
      if (full_coverage) {
        # Validate all 153 target months / horizon assignments.
        od <- as.Date(s$Origin)
        fd <- as.Date(s$Forecast_Date)
        full_coverage <- all(!is.na(od)) && all(!is.na(fd)) &&
          all(mon(fd) - mon(od) == as.integer(s$Horizon)) &&
          all(fd > max_old_target)
      }
      if (full_coverage) {
        complete_new[[length(complete_new) + 1L]] <- list(
          file = f$file, origin = org, rows = nrow(s)
        )
      }
    }
  }
  cat("\nStructurally complete NEW model/origin panels:",
      length(complete_new), "\n")
  if (length(complete_new)) for (e in complete_new) {
    cat("POTENTIAL PANEL: ", e$origin,
        " | rows=", e$rows, " | file=", e$file, "\n", sep = "")
  }

  cat("\n===== R37.3 — OBSERVED TARGET COVERAGE CANDIDATES =====\n")
  cat("Files containing plausible Unit/Date/Actual after old target cutoff:",
      length(observation_candidates), "\n")
  if (length(observation_candidates)) {
    ranked <- order(vapply(observation_candidates,
                           function(f) f$expected_units_covered, integer(1)),
                    decreasing = TRUE)
    for (idx in head(ranked, 12L)) {
      f <- observation_candidates[[idx]]
      cat("FILE: ", f$file, "\n", sep = "")
      cat("  candidate rows after cutoff: ", f$rows_after_old_target,
          " | max target date: ", f$max_date,
          " | matched police-unit names: ", f$expected_units_covered,
          "/17\n", sep = "")
    }
  }
  cat("Reminder: Observations alone are NOT ex ante model forecasts.\n")

  cat("\n===== R37.4 — ARTIFACT PROVENANCE (FILE HASHES) =====\n")
  paths_to_hash <- c(
    file42, score_file, paired_file,
    file.path(root, "R32_phase5b_chronological_reconstruction_v2.R"),
    file.path(root, "R33_phase5b_unit_cluster_bootstrap_v1.R"),
    file.path(root, "R35_phase5b_horizon_cluster_sensitivity_v1.R"),
    file.path(root, "R36_phase5b_horizon_bias_calibration_readonly.R")
  )
  for (p in paths_to_hash) {
    cat(if (file.exists(p)) {
      paste(unname(tools::md5sum(p)), p, sep = "  ")
    } else {
      paste("NOT PRESENT:", p)
    }, "\n")
  }

  cat("\n=============================================================\n")
  cat("R37 FINAL TEST-READINESS GATE\n")
  cat("=============================================================\n")
  if (length(complete_new)) {
    cat("STRUCTURAL CANDIDATES FOUND. Not yet approved for evaluation.\n")
    cat("NEXT: Verify saved forecasts were created at each test origin,\n")
    cat("      before target outcomes were observed, with no leakage.\n")
  } else {
    cat("NO COMPLETE UNUSED OUT-OF-TIME FORECAST PANEL FOUND\n")
    cat("in the examined project CSV files.\n")
    cat("Next: obtain/create verifiably ex ante saved forecasts\n")
    cat("      for a later origin with actuals for all 3 horizons.\n")
    cat("Do NOT describe a recycled 2025 origin as independent validation.\n")
  }
  cat("Candidate horizon-aware policy (hypothesis only):\n")
  cat("  H1: historical unit+horizon shrinkage risk (k=2)\n")
  cat("  H2/H3: historical model+unit mean risk (Baseline)\n")
  cat("This policy was chosen AFTER examining 2025 results.\n")
  cat("No further tuning on 2025 test origins is permitted.\n")
  cat("R37 COMPLETE — NO FILES WRITTEN OR MODIFIED.\n")
  cat("=============================================================\n")
})
