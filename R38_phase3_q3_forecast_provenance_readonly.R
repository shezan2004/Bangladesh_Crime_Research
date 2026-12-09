# ============================================================================
# R38 — PHASE 3 Q3 FORECAST SCHEMA & PROVENANCE TRIAGE (READ ONLY)
#
# Purpose:
#   Inspect the saved July–September 2026 external forecasting artifacts,
#   distinguish fixed-origin from rolling-one-step forecasts, and identify
#   evidence necessary before a Phase 5C test can be declared eligible.
#
# This script DOES NOT:
#   - train / refit / predict any model;
#   - run bootstrap or calculate a new Phase 5C performance score;
#   - rewrite, create, or delete files;
#   - certify ex-ante provenance from a filename or file timestamp.
# ============================================================================

local({
  root <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
  repro <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest"
  phase3 <- file.path(root, "results", "phase3_external_2026Q3")
  external <- file.path(root, "external_data")
  working <- file.path(root, "working_data")

  files <- c(
    "Q3_FIXED_RECURSIVE" = file.path(
      phase3, "phase3_fixed_origin_recursive_predictions.csv"),
    "Q3_ROLLING_ONE_STEP" = file.path(
      phase3, "phase3_rolling_one_step_predictions.csv"),
    "Q3_FEATURES" = file.path(
      working, "external_2026Q3_features.csv"),
    "Q3_MODEL_COMPATIBLE" = file.path(
      external, "external_model_compatible_2026.csv"),
    "Q3_EXTENDED_RECOVERY" = file.path(
      external, "external_extended_recovery_2026.csv"),
    "HISTORICAL_PREDICTIONS" = file.path(
      root, "results", "phase4_2_historical_origin_robustness",
      "phase4_2_historical_origin_predictions.csv")
  )

  cat("\n============================================================\n")
  cat("R38 — JUL–SEP 2026 FORECAST ARTIFACT PROVENANCE TRIAGE\n")
  cat("============================================================\n")
  cat("READ-ONLY / NO MODEL FITTING / NO PERFORMANCE EVALUATION\n")
  cat("Previous Phase 5B target cutoff: 2026-03-01\n")
  cat("Candidate future targets: July, August, September 2026\n")
  cat("Do NOT infer ex-ante validity from Q3 forecast filenames alone.\n")

  if (!file.exists(files[["Q3_FIXED_RECURSIVE"]]) ||
      !file.exists(files[["Q3_ROLLING_ONE_STEP"]])) {
    stop("R38: one or both saved Q3 prediction files are missing")
  }
  safe_read <- function(path) {
    tryCatch(
      utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
      error = function(e) {
        cat("READ ERROR:", path, ":", conditionMessage(e), "\n")
        NULL
      }
    )
  }
  max_values <- function(x, max_n = 10L) {
    x <- sort(unique(as.character(x[!is.na(x)])))
    if (length(x) > max_n) {
      return(paste(
        paste(head(x, max_n), collapse = ", "),
        paste0("... [", length(x), " unique]"), sep = ", "
      ))
    }
    paste(x, collapse = ", ")
  }
  show_file <- function(label, path, max_preview = 3L) {
    cat("\n------------------------------------------------------------\n")
    cat("ARTIFACT:", label, "\n")
    cat("PATH:", path, "\n")
    if (!file.exists(path)) {
      cat("STATUS: NOT FOUND\n")
      return(NULL)
    }
    info <- file.info(path)
    cat("FILE SIZE (bytes):", info$size, "\n")
    cat("FILE MTIME (not proof of forecast creation):",
        format(info$mtime, "%Y-%m-%d %H:%M:%S %Z"), "\n")
    cat("FILE MD5:", unname(tools::md5sum(path)), "\n")
    d <- safe_read(path)
    if (is.null(d)) return(NULL)
    cat("DIMENSIONS:", nrow(d), "rows x", ncol(d), "columns\n")
    cat("ALL COLUMN NAMES:\n")
    print(names(d))

    if (nrow(d) > 0L) {
      cat("FIRST", min(max_preview, nrow(d)), "ROWS (ALL COLUMNS):\n")
      print(utils::head(d, max_preview), row.names = FALSE,
            width = getOption("width"))
    }
    special <- grep(
      "origin|date|horizon|month|model|unit|region|strategy|mode|fold|train",
      names(d), ignore.case = TRUE, value = TRUE
    )
    if (length(special)) {
      cat("SELECTED KEY/VERSION VALUES:\n")
      for (cn in special) {
        n_distinct <- length(unique(d[[cn]]))
        cat(" -", cn, ":", n_distinct, "distinct;",
            max_values(d[[cn]], 8L), "\n")
      }
    }
    cat("MODEL/FORECAST/OBSERVATION COLUMN CANDIDATES:\n")
    print(grep(
      "predict|forecast|actual|total_cases|sarima|xgb|random|^rf|error|lead",
      names(d), ignore.case = TRUE, value = TRUE
    ))

    # Detect exact schema if present; otherwise flag manual semantic mapping.
    canonical <- c("Origin", "Unit", "Forecast_Date", "Horizon",
                   "Model", "Actual", "Predicted")
    if (all(canonical %in% names(d))) {
      cat("R37 EXACT LONG FORMAT: YES\n")
    } else {
      cat("R37 EXACT LONG FORMAT: NO\n")
      cat("MISSING EXACT FIELDS:",
          paste(setdiff(canonical, names(d)), collapse = ", "), "\n")
      cat("NOTE: A wide-format file may still be convertible, but the\n")
      cat("      true origin and model chronology must be audited first.\n")
    }

    # Only use explicit, unambiguous column names for a diagnostic key audit.
    get_named <- function(options) {
      ix <- which(tolower(names(d)) %in% tolower(options))
      if (length(ix) == 1L) names(d)[ix] else NA_character_
    }
    unit_col <- get_named(c("Unit", "region", "police_unit"))
    target_col <- get_named(c("Forecast_Date", "target_date", "date"))
    horizon_col <- get_named(c("Horizon", "horizon_months", "lead"))
    if (!anyNA(c(unit_col, target_col))) {
      dates <- suppressWarnings(as.Date(as.character(d[[target_col]])))
      if (any(!is.na(dates))) {
        after <- !is.na(dates) & dates > as.Date("2026-03-01")
        unit_set <- unique(trimws(as.character(d[[unit_col]][after])))
        cat("OBSERVATION TARGET DATE COLUMN:", target_col, "\n")
        cat("ROWS AFTER PRIOR 2026-03-01 TARGET:", sum(after), "\n")
        cat("UNITS IN THOSE ROWS:", length(unit_set), "\n")
        cat("POST-CUTOFF DATE VALUES:", max_values(dates[after]), "\n")
        if (!is.na(horizon_col)) {
          cat("HORIZONS ON POST-CUTOFF ROWS:",
              max_values(d[[horizon_col]][after]), "\n")
        }
        target_key <- paste(d[[unit_col]], as.character(dates), sep = "|")
        cat("REPEATED UNIT/TARGET-DATE KEYS:",
            sum(duplicated(target_key[after])), "\n")
        cat("NOTE: Repeated target keys can be valid in LONG model format.\n")
      }
    }
    d
  }

  cat("\n===== R38.1 — TARGETED CSV SCHEMA / VALUES =====\n")
  observed <- list()
  for (label in names(files)) {
    observed[[label]] <- show_file(label, files[[label]])
  }

  cat("\n===== R38.2 — FIXED VS ROLLING FORMAT COMPARISON =====\n")
  fixed <- observed[["Q3_FIXED_RECURSIVE"]]
  rolling <- observed[["Q3_ROLLING_ONE_STEP"]]
  if (!is.null(fixed) && !is.null(rolling)) {
    cat("Fixed rows:", nrow(fixed), "| Rolling rows:", nrow(rolling), "\n")
    cat("Shared columns:\n")
    print(intersect(names(fixed), names(rolling)))
    cat("Fixed-only columns:\n")
    print(setdiff(names(fixed), names(rolling)))
    cat("Rolling-only columns:\n")
    print(setdiff(names(rolling), names(fixed)))
    cat("IMPORTANT: Rolling-one-step forecasts may use information updated\n")
    cat("at different forecast origins. They cannot be relabeled as one\n")
    cat("fixed ex-ante 3-month-origin panel without proof.\n")
  }

  cat("\n===== R38.3 — RELATED GENERATION SCRIPT INVENTORY =====\n")
  # Names only, targeted to Phase 3 and 2026 external work. This is not
  # a repeat of the broad R30 search across all historical source terms.
  roots <- c(root, repro)
  roots <- roots[dir.exists(roots)]
  paths <- unique(unlist(lapply(roots, function(p) {
    list.files(p, recursive = TRUE, full.names = TRUE,
               all.files = TRUE, include.dirs = FALSE)
  })))
  src_paths <- paths[
    grepl("\\.(R|Rmd|md|txt|log)$", paths, ignore.case = TRUE) &
    grepl(
      "phase3|external.*2026|2026.*external|fixed.*recursive|rolling.*one.step",
      paths, ignore.case = TRUE
    )
  ]
  cat("TARGETED SOURCE/DOCUMENT FILES:", length(src_paths), "\n")
  if (length(src_paths)) print(src_paths)

  search_pattern <- paste(c(
    "phase3_fixed_origin_recursive_predictions",
    "phase3_rolling_one_step_predictions",
    "external_2026Q3_features",
    "external_model_compatible_2026",
    "2026Q3", "2026-06-01", "2026-07-01",
    "predict\\(", "write\\.csv", "train.*2026",
    "origin.*2026", "forecast.*origin"
  ), collapse = "|")

  source_hit_count <- 0L
  for (path in src_paths) {
    bytes <- file.info(path)$size
    if (!is.finite(bytes) || bytes > 2 * 1024^2) next
    lines <- tryCatch(
      suppressWarnings(readLines(path, warn = FALSE)),
      error = function(e) character()
    )
    if (!length(lines)) next
    matched <- grep(search_pattern, lines, ignore.case = TRUE, perl = TRUE)
    if (!length(matched)) next
    source_hit_count <- source_hit_count + 1L
    cat("\nSOURCE:", path, "| matched lines:", length(matched), "\n")
    # Narrow excerpts to prevent many thousands of console lines.
    shown <- head(matched, 20L)
    excerpt <- unique(unlist(lapply(shown, function(i) {
      seq.int(max(1L, i - 2L), min(length(lines), i + 2L))
    })))
    for (i in excerpt) cat(sprintf("%05d | %s\n", i, lines[[i]]))
    if (length(matched) > length(shown)) {
      cat("... omitted", length(matched) - length(shown), "further matches\n")
    }
  }
  cat("\nTargeted source files with provenance clues:",
      source_hit_count, "\n")

  cat("\n===== R38.4 — EVIDENCE REQUIREMENTS =====\n")
  cat("1. Confirm fixed-origin Q3 prediction columns and 17 x 3 coverage.\n")
  cat("2. Identify actual test origin, not inferred from filename alone.\n")
  cat("3. Confirm 3 model predictions, actual targets, and matching units.\n")
  cat("4. Verify model/training history stops at the declared origin.\n")
  cat("5. Confirm rolling forecasts' own origin at EACH horizon.\n")
  cat("6. Inspect whether Q3 target outcomes or features were used in\n")
  cat("   model fitting, hyperparameter selection, or forecasting inputs.\n")
  cat("7. Record generator script, environment, version and hashes.\n")
  cat("8. File modification timestamps alone CANNOT prove ex-ante timing.\n")
  cat("9. Do not inspect Q3 MAE before eligibility/protocol is finalized.\n")
  cat("10. If generation used future data, label it retrospective and\n")
  cat("    DO NOT claim prospective independent validation.\n")

  cat("\n============================================================\n")
  cat("R38 COMPLETED — READ ONLY; NO FILES CREATED OR MODIFIED\n")
  cat("NO MODEL TRAINED, NO BOOTSTRAP, NO PHASE 5C PERFORMANCE RUN\n")
  cat("============================================================\n")
})
