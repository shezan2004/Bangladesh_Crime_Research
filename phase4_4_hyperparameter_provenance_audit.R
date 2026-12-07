# ============================================================
# PHASE 4.4 — HYPERPARAMETER PROVENANCE AUDIT
# Bangladesh Crime Forecasting | READ ONLY
#
# Purpose:
#   - Identify where saved RF/XGBoost hyperparameters originated.
#   - Find scripts that create, tune, save, or load those parameters.
#   - Inspect date cutoffs, train/validation/test logic, CV and seeds.
#   - Record saved RDS metadata and object contents.
#
# This script does NOT:
#   - Train or tune any model.
#   - Change original datasets, scripts, RDS files, or model results.
#   - Claim provenance is valid merely because an RDS file exists.
#
# All new audit outputs are written to a separate Phase 4.4 folder.
# ============================================================

cat("\nPHASE 4.4 — HYPERPARAMETER PROVENANCE AUDIT\n")

# 0. Project paths
project_dir <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"

out_dir <- file.path(
  project_dir,
  "results",
  "phase4_4_hyperparameter_provenance_audit"
)

dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (!dir.exists(project_dir)) {
  stop("Project directory not found: ", project_dir)
}

# 1. Find source-code files.
# Exclude backups, archives, generated results and this audit's outputs.
source_files <- list.files(
  project_dir,
  pattern = "\\.(R|Rmd|rmd|qmd|Rnw)$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

exclude_pattern <- paste(
  c(
    "script_backups",
    "archive",
    "phase4_4_hyperparameter_provenance_audit",
    "[/\\\\]results[/\\\\]"
  ),
  collapse = "|"
)

source_files <- source_files[
  !grepl(
    exclude_pattern,
    source_files,
    ignore.case = TRUE
  )
]

if (!length(source_files)) {
  stop("No eligible R/Rmd/Qmd source files found.")
}

cat("Source files found:", length(source_files), "\n")

# 2. Search patterns
search_patterns <- c(
  "rf_best_params",
  "xgb_best_params",
  "saveRDS",
  "write_rds",
  "readRDS",
  "tuneGrid",
  "tuneLength",
  "trainControl",
  "vfold_cv",
  "rolling_origin",
  "time_series_cv",
  "initial_time_split",
  "expand\\.grid",
  "expand_grid",
  "grid_regular",
  "grid_random",
  "cross.?validation",
  "validation",
  "test",
  "MAE",
  "RMSE",
  "ranger[[:space:]]*\\(",
  "xgb\\.train",
  "xgb\\.cv",
  "MASTER_SEED",
  "set\\.seed",
  "2024-12-01",
  "2025-01-01",
  "2025-06-01",
  "2025-12-01",
  "date[[:space:]]*[<>=]",
  "[<>=][[:space:]]*date"
)

pattern_regex <- paste(
  search_patterns,
  collapse = "|"
)

# 3. Scan source code and retain matching line context
inventory <- list()
inventory_i <- 1L
report_lines <- c(
  "PHASE 4.4 — HYPERPARAMETER PROVENANCE AUDIT",
  "",
  paste("Project:", project_dir),
  paste("Eligible source files:", length(source_files)),
  "",
  "SOURCE FILE INVENTORY:"
)

for (f in source_files) {

  lines <- tryCatch(
    readLines(f, warn = FALSE),
    error = function(e) {
      report_lines <<- c(
        report_lines,
        paste("READ ERROR:", f, conditionMessage(e))
      )
      character()
    }
  )

  if (!length(lines)) next

  hits <- grep(
    pattern_regex,
    lines,
    ignore.case = TRUE
  )

  if (!length(hits)) next

  report_lines <- c(
    report_lines,
    "",
    "============================================================",
    paste("FILE:", normalizePath(f, winslash = "/", mustWork = FALSE)),
    "============================================================"
  )

  selected <- sort(unique(unlist(
    lapply(
      hits,
      function(i) {
        seq(
          max(1L, i - 3L),
          min(length(lines), i + 3L)
        )
      }
    )
  )))

  for (i in selected) {
    report_lines <- c(
      report_lines,
      sprintf("%5d | %s", i, lines[i])
    )
  }

  for (i in hits) {

    line_text <- lines[i]

    categories <- character()

    if (grepl("rf_best_params|xgb_best_params|saveRDS|write_rds|readRDS",
              line_text, ignore.case = TRUE)) {
      categories <- c(categories, "PARAMETER_FILE_IO")
    }

    if (grepl("tune|grid|cross.?validation|vfold|rolling_origin|xgb\\.cv",
              line_text, ignore.case = TRUE)) {
      categories <- c(categories, "TUNING_OR_CV")
    }

    if (grepl("validation|test|2024-12-01|2025-01-01|2025-06-01|2025-12-01|date",
              line_text, ignore.case = TRUE)) {
      categories <- c(categories, "DATA_SPLIT_OR_DATE")
    }

    if (grepl("MAE|RMSE", line_text, ignore.case = TRUE)) {
      categories <- c(categories, "PERFORMANCE_METRIC")
    }

    if (grepl("ranger[[:space:]]*\\(|xgb\\.train", line_text, ignore.case = TRUE)) {
      categories <- c(categories, "MODEL_FITTING")
    }

    if (grepl("MASTER_SEED|set\\.seed", line_text, ignore.case = TRUE)) {
      categories <- c(categories, "RANDOM_SEED")
    }

    inventory[[inventory_i]] <- data.frame(
      File = normalizePath(f, winslash = "/", mustWork = FALSE),
      Line = i,
      Category = paste(unique(categories), collapse = ";"),
      Code = line_text,
      stringsAsFactors = FALSE
    )

    inventory_i <- inventory_i + 1L
  }
}

if (length(inventory)) {
  inventory_df <- do.call(rbind, inventory)
} else {
  inventory_df <- data.frame(
    File = character(),
    Line = integer(),
    Category = character(),
    Code = character()
  )
}

inventory_path <- file.path(
  out_dir,
  "phase4_4_source_code_match_inventory.csv"
)

write.csv(
  inventory_df,
  inventory_path,
  row.names = FALSE
)

# 4. Specifically identify files that mention parameter RDS names
parameter_reference_files <- unique(
  inventory_df$File[
    grepl(
      "rf_best_params|xgb_best_params",
      inventory_df$Code,
      ignore.case = TRUE
    )
  ]
)

report_lines <- c(
  report_lines,
  "",
  "============================================================",
  "FILES REFERENCING SAVED PARAMETER FILES",
  "============================================================"
)

if (length(parameter_reference_files)) {
  report_lines <- c(
    report_lines,
    parameter_reference_files
  )
} else {
  report_lines <- c(
    report_lines,
    "No source-code references to the parameter RDS filenames were found."
  )
}

# 5. Inspect saved parameter RDS files
rds_targets <- c(
  "rf_best_params.rds",
  "xgb_best_params.rds"
)

rds_inventory <- list()
rds_i <- 1L

report_lines <- c(
  report_lines,
  "",
  "============================================================",
  "SAVED PARAMETER RDS FILE INSPECTION",
  "============================================================"
)

for (target in rds_targets) {

  all_rds_paths <- list.files(
    project_dir,
    pattern = "\\.rds$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  matches <- all_rds_paths[
    tolower(basename(all_rds_paths)) == tolower(target)
  ]

  matches <- matches[
    !grepl(
      "script_backups|archive|phase4_4_hyperparameter_provenance_audit",
      matches,
      ignore.case = TRUE
    )
  ]

  report_lines <- c(
    report_lines,
    "",
    paste("TARGET:", target),
    paste("Matching files:", length(matches))
  )

  if (length(matches) != 1L) {
    report_lines <- c(
      report_lines,
      "Expected exactly one non-backup parameter file. Manual resolution required."
    )
    next
  }

  f <- matches[1]
  info <- file.info(f)
  object <- readRDS(f)

  md5 <- unname(tools::md5sum(f))

  report_lines <- c(
    report_lines,
    paste("Path:", normalizePath(f, winslash = "/", mustWork = FALSE)),
    paste("Size bytes:", info$size),
    paste("Modified time:", as.character(info$mtime)),
    paste("MD5:", md5),
    "Object structure:"
  )

  object_structure <- capture.output(str(object))
  report_lines <- c(report_lines, object_structure)

  if (is.data.frame(object)) {
    report_lines <- c(
      report_lines,
      "Object contents:",
      capture.output(print(object))
    )
  }

  rds_inventory[[rds_i]] <- data.frame(
    File = target,
    Path = normalizePath(f, winslash = "/", mustWork = FALSE),
    Size_Bytes = as.numeric(info$size),
    Modified_Time = as.character(info$mtime),
    MD5 = md5,
    Object_Class = paste(class(object), collapse = ";"),
    Rows = if (is.data.frame(object)) nrow(object) else NA_integer_,
    Columns = if (is.data.frame(object)) ncol(object) else NA_integer_,
    stringsAsFactors = FALSE
  )

  rds_i <- rds_i + 1L
}

if (length(rds_inventory)) {
  rds_df <- do.call(rbind, rds_inventory)
} else {
  rds_df <- data.frame(
    File = character(),
    Path = character(),
    Size_Bytes = numeric(),
    Modified_Time = character(),
    MD5 = character(),
    Object_Class = character(),
    Rows = integer(),
    Columns = integer()
  )
}

rds_path <- file.path(
  out_dir,
  "phase4_4_saved_parameter_file_inventory.csv"
)

write.csv(
  rds_df,
  rds_path,
  row.names = FALSE
)

# 6. Search specifically for the parameter files' write statements.
write_hits <- inventory_df[
  grepl(
    "saveRDS|write_rds",
    inventory_df$Code,
    ignore.case = TRUE
  ) &
    grepl(
      "rf_best_params|xgb_best_params",
      inventory_df$Code,
      ignore.case = TRUE
    ),
  ,
  drop = FALSE
]

report_lines <- c(
  report_lines,
  "",
  "============================================================",
  "DIRECT PARAMETER SAVE STATEMENTS",
  "============================================================"
)

if (nrow(write_hits)) {
  report_lines <- c(
    report_lines,
    capture.output(print(write_hits, row.names = FALSE))
  )
} else {
  report_lines <- c(
    report_lines,
    "No direct save statement containing the parameter filename was identified.",
    "The parameter files may have been saved through a variable path, another script,",
    "an interactive R session, or a file not included in the source scan."
  )
}

# 7. Explicit limitations and interpretation checklist
report_lines <- c(
  report_lines,
  "",
  "============================================================",
  "AUDIT LIMITATIONS AND MANUAL REVIEW CHECKLIST",
  "============================================================",
  "1. File modification time is not proof of when tuning occurred.",
  "2. An RDS object usually does not preserve its full tuning history.",
  "3. A source-code match is not proof that the script was executed.",
  "4. Confirm which observations were used to select RF/XGBoost parameters.",
  "5. Confirm that the original June 2026 held-out test period was not used",
  "   to select hyperparameters, choose models, or repeatedly revise settings.",
  "6. Confirm whether tuning used training-only data and an appropriate",
  "   time-aware validation design.",
  "7. If parameters were selected using the original held-out test window,",
  "   the test results are no longer a fully untouched final evaluation.",
  "8. This audit does not train models or modify original project files.",
  "",
  "PHASE 4.4 SOURCE AND PARAMETER INVENTORY COMPLETED.",
  "Human review of the identified source lines is required before declaring",
  "hyperparameter provenance verified."
)

report_path <- file.path(
  out_dir,
  "phase4_4_hyperparameter_provenance_report.txt"
)

writeLines(
  report_lines,
  report_path
)

# 8. Final console summary
cat("\n================ PHASE 4.4 SUMMARY ================\n")
cat("Source files scanned:", length(source_files), "\n")
cat("Matching source lines:", nrow(inventory_df), "\n")
cat("Files referencing parameter RDS names:",
    length(parameter_reference_files), "\n")
cat("Direct parameter save statements:",
    nrow(write_hits), "\n")
cat("Saved parameter files inspected:",
    nrow(rds_df), "\n")

cat("\nOUTPUT DIRECTORY:\n")
cat(normalizePath(out_dir, winslash = "/", mustWork = FALSE), "\n")

cat("\nOUTPUT FILES:\n")
cat(normalizePath(report_path, winslash = "/", mustWork = FALSE), "\n")
cat(normalizePath(inventory_path, winslash = "/", mustWork = FALSE), "\n")
cat(normalizePath(rds_path, winslash = "/", mustWork = FALSE), "\n")

cat("\nPHASE 4.4 INVENTORY COMPLETED.\n")
cat("No model training or tuning was performed.\n")
cat("No original data, scripts, or parameter files were modified.\n")
