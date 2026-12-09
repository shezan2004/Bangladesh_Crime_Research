# ================================================================
# R31 — PHASE 5 ROW-LEVEL EVIDENCE INVENTORY
# READ ONLY | NO MODEL TRAINING | NO BOOTSTRAP | NO FILE WRITES
#
# Decision objective:
#   Can saved row-level Phase 5 predictions or intermediate inputs
#   be located? Do not repeat the already completed source-code search.
# ================================================================

roots <- c(
  "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working",
  "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest"
)
roots <- roots[dir.exists(roots)]
if (!length(roots)) stop("Neither project directory is available.")

cat("\n====================================================\n")
cat("R31 — ROW-LEVEL EVIDENCE INVENTORY (READ ONLY)\n")
cat("====================================================\n")

required_prediction_columns <- c(
  "Fold", "Test_Origin", "Model", "Transform", "Unit",
  "Horizon", "Actual_Error", "Baseline_Predicted",
  "Extended_Predicted", "Baseline_Clipped",
  "Extended_Clipped"
)

# Clipping flags are useful but not essential for row-level evaluation.
core_prediction_columns <- setdiff(
  required_prediction_columns,
  c("Baseline_Clipped", "Extended_Clipped")
)

intermediate_columns <- c(
  "Origin", "Unit", "Horizon", "Actual",
  "SARIMA", "Random_Forest", "XGBoost", "Scale12",
  "Historical_CV", "LOO_SARIMA", "LOO_Random_Forest",
  "LOO_XGBoost"
)

check_frame <- function(x, label, print_preview = FALSE) {
  if (!is.data.frame(x)) return(invisible(FALSE))

  n <- nrow(x)
  cols <- names(x)
  pred_hits <- intersect(required_prediction_columns, cols)
  intermediate_hits <- intersect(intermediate_columns, cols)

  plausible <- (
    length(pred_hits) >= 3L ||
    length(intermediate_hits) >= 5L ||
    n %in% c(51L, 102L, 153L, 612L)
  )

  if (!plausible) return(invisible(FALSE))

  cat("\nCANDIDATE:", label, "\n")
  cat("DIMENSIONS:", n, "x", ncol(x), "\n")
  cat("PREDICTION COLUMNS:", length(pred_hits), "/",
      length(required_prediction_columns), "\n")
  cat("INTERMEDIATE COLUMNS:", length(intermediate_hits), "/",
      length(intermediate_columns), "\n")
  cat("MATCHED PREDICTION COLUMNS:\n")
  print(pred_hits)
  cat("MATCHED INTERMEDIATE COLUMNS:\n")
  print(intermediate_hits)

  if (all(core_prediction_columns %in% cols)) {
    cat("*** CORE STEP 11 PREDICTION SCHEMA PRESENT ***\n")
    cat("CLIPPING FLAGS PRESENT:",
        all(c("Baseline_Clipped", "Extended_Clipped") %in% cols), "\n")
    cat("FOLDS:\n")
    print(table(x$Fold, useNA = "ifany"))
    cat("MODELS:\n")
    print(table(x$Model, useNA = "ifany"))
  }

  if (all(c("Origin", "Unit", "Horizon") %in% cols)) {
    cat("ORIGINS:", length(unique(x$Origin)), "\n")
    cat("UNITS:", length(unique(x$Unit)), "\n")
    cat("HORIZONS:", length(unique(x$Horizon)), "\n")
  }

  if (print_preview) {
    cat("FIRST 2 ROWS:\n")
    print(utils::head(x, 2))
  }

  invisible(TRUE)
}

# ---------------------------------------------------------------
# 1. Inspect current RStudio workspace.
#    Only a small number of relevant objects are printed.
# ---------------------------------------------------------------

cat("\n===== R31.1 — ACTIVE WORKSPACE =====\n")

current_names <- ls(envir = .GlobalEnv, all.names = TRUE)
active_candidates <- character()

for (nm in current_names) {
  value <- tryCatch(
    get(nm, envir = .GlobalEnv, inherits = FALSE),
    error = function(e) NULL
  )

  if (!is.data.frame(value)) next

  if (check_frame(value, paste0("MEMORY::", nm))) {
    active_candidates <- c(active_candidates, nm)
  }
}

cat("\nActive candidate data frames:", length(active_candidates), "\n")

# ---------------------------------------------------------------
# 2. Inspect CSV headers in both project folders.
#    Do not inspect scripts again: R30 completed that search.
# ---------------------------------------------------------------

cat("\n===== R31.2 — SAVED CSV DISCOVERY =====\n")

csv_paths <- unique(unlist(lapply(roots, function(root) {
  list.files(
    root, pattern = "\\.csv$", recursive = TRUE,
    full.names = TRUE, ignore.case = TRUE
  )
})))

cat("CSV files found:", length(csv_paths), "\n")

csv_candidates <- list()

for (f in csv_paths) {
  file_size <- file.info(f)$size
  if (is.na(file_size) || file_size > 100 * 1024^2) next

  header <- tryCatch(
    names(utils::read.csv(
      f, nrows = 0, stringsAsFactors = FALSE,
      check.names = FALSE
    )),
    error = function(e) character()
  )

  if (!length(header)) next

  pred_hits <- intersect(required_prediction_columns, header)
  inter_hits <- intersect(intermediate_columns, header)

  likely <- (
    length(pred_hits) >= 3L ||
    length(inter_hits) >= 5L ||
    grepl("step11|phase5|meta.?pred|reliab|loo",
          basename(f), ignore.case = TRUE)
  )

  if (!likely) next

  csv_candidates[[length(csv_candidates) + 1L]] <- list(
    path = f,
    pred_hits = length(pred_hits),
    intermediate_hits = length(inter_hits),
    core_prediction_schema =
      all(core_prediction_columns %in% header)
  )
}

cat("\nPOTENTIALLY RELEVANT SAVED CSV FILES:",
    length(csv_candidates), "\n")

for (item in csv_candidates) {
  cat("\nCSV:", item$path, "\n")
  cat("PREDICTION SCHEMA HITS:", item$pred_hits, "/11\n")
  cat("INTERMEDIATE SCHEMA HITS:",
      item$intermediate_hits, "/12\n")
  cat("CORE PREDICTION SCHEMA:",
      item$core_prediction_schema, "\n")
}

# ---------------------------------------------------------------
# 3. Read only candidate CSVs to inspect row counts/schema.
#    Original files remain untouched.
# ---------------------------------------------------------------

cat("\n===== R31.3 — CANDIDATE ROW COUNTS =====\n")

core_schema_files <- character()

for (item in csv_candidates) {
  dat <- tryCatch(
    utils::read.csv(
      item$path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    error = function(e) {
      cat("READ ERROR:", item$path, conditionMessage(e), "\n")
      NULL
    }
  )

  if (is.null(dat)) next

  check_frame(dat, paste0("CSV::", item$path))

  if (all(core_prediction_columns %in% names(dat))) {
    core_schema_files <- c(core_schema_files, item$path)
  }
}

# ---------------------------------------------------------------
# 4. Locate other saved object artifacts by name; do not load
#    them again (R25 already inspected saved .RData contents).
# ---------------------------------------------------------------

cat("\n===== R31.4 — OTHER SAVED OBJECT FILE INVENTORY =====\n")

saved_objects <- unique(unlist(lapply(roots, function(root) {
  list.files(
    root,
    pattern = "\\.(rds|rda|rdata)$",
    recursive = TRUE,
    full.names = TRUE,
    all.files = TRUE,
    ignore.case = TRUE
  )
})))

cat("Saved R objects:", length(saved_objects), "\n")
if (length(saved_objects)) {
  print(data.frame(
    File = saved_objects,
    Size_Bytes = file.info(saved_objects)$size,
    row.names = NULL
  ))
}

# ---------------------------------------------------------------
# 5. ACTIONABLE DECISION, NOT A CLAIM OF MODEL REPRODUCIBILITY
# ---------------------------------------------------------------

active_full <- character()

for (nm in active_candidates) {
  x <- tryCatch(
    get(nm, envir = .GlobalEnv, inherits = FALSE),
    error = function(e) NULL
  )
  if (is.data.frame(x) &&
      all(core_prediction_columns %in% names(x))) {
    active_full <- c(active_full, nm)
  }
}

cat("\n====================================================\n")
cat("R31 FINAL DECISION GATE\n")
cat("====================================================\n")
cat("Core Step 11 prediction CSVs:", length(core_schema_files), "\n")
cat("Core Step 11 prediction objects in memory:",
    length(active_full), "\n")

if (length(core_schema_files)) {
  cat("\nRECOVERABLE PREDICTION-LEVEL DATA:\n")
  print(core_schema_files)
}

if (length(active_full)) {
  cat("\nRECOVERABLE MEMORY OBJECTS:\n")
  print(active_full)
}

if (length(core_schema_files) + length(active_full) > 0L) {
  cat("\nDECISION: ROW-LEVEL EVALUATION RECONSTRUCTION MAY BE POSSIBLE.\n")
  cat("CAUTION: This does NOT establish original LOO feature or model provenance.\n")
} else {
  cat("\nDECISION: CORE STEP 11 ROW-LEVEL PREDICTIONS NOT LOCATED.\n")
  cat("NEXT: Define and implement a separate, documented Phase 5 reconstruction.\n")
  cat("Do NOT claim that the old Phase 5 bootstrap was reproduced.\n")
}

cat("\nNO MODEL TRAINED; NO BOOTSTRAP RUN; NO FILE MODIFIED.\n")
cat("R31 COMPLETED.\n")
