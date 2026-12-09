# ============================================================
# R30 — PHASE 5 SOURCE-IMPLEMENTATION RECOVERY AUDIT
#
# PURPOSE:
#   A. Locate the exact source code that generated Phase 5 results.
#   B. Recover the Probability_Improvement calculation.
#   C. Recover the Risk_Ratio_Difference / bootstrap estimand.
#   D. Recover the cluster-resampling and CI implementation.
#   E. Recover the prediction clipping rule and clipping-count logic.
#   F. Inventory all Phase 5 output files, including possible
#      prediction-level files needed for a later audit.
#
# SAFETY:
#   - READ ONLY.
#   - Does not train or retrain models.
#   - Does not execute the Phase 5 analysis script.
#   - Does not regenerate bootstrap samples.
#   - Does not modify, overwrite, delete, or create project files.
#   - Prints findings to the R console only.
# ============================================================

cat("\n============================================================\n")
cat("R30 — PHASE 5 SOURCE-IMPLEMENTATION RECOVERY AUDIT\n")
cat("============================================================\n")

# ------------------------------------------------------------
# 0. PROJECT ROOTS
# ------------------------------------------------------------

roots <- c(
  "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working",
  "E:/Ten Semester/IDS/Bangladesh_Crime_Research_ReproTest"
)

roots <- roots[dir.exists(roots)]

if (length(roots) == 0L) {
  stop("R30 stopped: neither configured project root exists.")
}

cat("\nSEARCH ROOTS:\n")
for (root in roots) cat(" - ", root, "\n", sep = "")

project_dir <- roots[grepl(
  "Bangladesh_Crime_Research_Working$",
  roots,
  ignore.case = TRUE
)][1]

if (is.na(project_dir)) {
  project_dir <- roots[1]
}

phase5_dir <- file.path(
  project_dir,
  "results",
  "phase5_step12_reliability_audit"
)

if (!dir.exists(phase5_dir)) {
  stop(
    paste(
      "R30 stopped: Phase 5 output directory not found:",
      phase5_dir
    )
  )
}

cat("\nPHASE 5 OUTPUT DIRECTORY:\n", phase5_dir, "\n", sep = "")

# ------------------------------------------------------------
# 1. INVENTORY PHASE 5 OUTPUT FILES
# ------------------------------------------------------------

cat("\n===== R30.1 — PHASE 5 FILE INVENTORY =====\n")

phase5_files <- list.files(
  phase5_dir,
  recursive = TRUE,
  full.names = TRUE,
  all.files = TRUE,
  include.dirs = FALSE
)

if (length(phase5_files) == 0L) {
  cat("No files found in Phase 5 output directory.\n")
} else {
  info <- file.info(phase5_files)

  inventory <- data.frame(
    File = basename(phase5_files),
    Extension = tolower(tools::file_ext(phase5_files)),
    Size_Bytes = info$size,
    Modified = as.character(info$mtime),
    Full_Path = phase5_files,
    stringsAsFactors = FALSE
  )

  print(inventory, row.names = FALSE)

  cat("\nTotal Phase 5 files:", nrow(inventory), "\n")
}

# ------------------------------------------------------------
# 2. INSPECT CSV STRUCTURE IN PHASE 5 DIRECTORY
#    Headers and dimensions only; no model computation.
# ------------------------------------------------------------

cat("\n===== R30.2 — PHASE 5 CSV STRUCTURE =====\n")

phase5_csv <- phase5_files[
  grepl("\\.csv$", phase5_files, ignore.case = TRUE)
]

if (length(phase5_csv) == 0L) {
  cat("No CSV files found.\n")
} else {
  for (f in phase5_csv) {
    dat_info <- tryCatch(
      {
        header <- names(read.csv(
          f,
          nrows = 0,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ))

        dat <- read.csv(
          f,
          stringsAsFactors = FALSE,
          check.names = FALSE
        )

        list(
          rows = nrow(dat),
          columns = ncol(dat),
          names = header
        )
      },
      error = function(e) {
        list(error = conditionMessage(e))
      }
    )

    cat("\n--------------------------------------------\n")
    cat("CSV:", f, "\n")

    if (!is.null(dat_info$error)) {
      cat("READ ERROR:", dat_info$error, "\n")
    } else {
      cat("Dimensions:", dat_info$rows, "x", dat_info$columns, "\n")
      cat("Columns:\n")
      print(dat_info$names)
    }
  }
}

# ------------------------------------------------------------
# 3. DISCOVER SOURCE AND HISTORY FILES
# ------------------------------------------------------------

cat("\n===== R30.3 — SOURCE FILE DISCOVERY =====\n")

source_files <- unique(unlist(
  lapply(roots, function(root) {
    list.files(
      root,
      recursive = TRUE,
      full.names = TRUE,
      all.files = TRUE,
      pattern = "\\.(R|Rmd|Rnw|qmd|Rhistory|txt|log)$",
      ignore.case = TRUE
    )
  })
))

source_files <- source_files[file.exists(source_files)]

cat("Source/history/text files:", length(source_files), "\n")

if (length(source_files) == 0L) {
  stop("R30 stopped: no source/history/text files were discovered.")
}

# ------------------------------------------------------------
# 4. SAFE SOURCE READER
#    Convert display copies to ASCII so Windows/R encoding issues
#    do not interrupt console printing. Original files are untouched.
# ------------------------------------------------------------

read_ascii_lines <- function(path) {
  x <- tryCatch(
    suppressWarnings(readLines(
      path,
      warn = FALSE,
      encoding = "UTF-8"
    )),
    error = function(e) character()
  )

  if (length(x) == 0L) return(character())

  y <- suppressWarnings(iconv(
    x,
    from = "UTF-8",
    to = "ASCII//TRANSLIT",
    sub = "?"
  ))

  y[is.na(y)] <- "[LINE COULD NOT BE DECODED]"
  y
}

# ------------------------------------------------------------
# 5. SEARCH FOR THE EXACT IMPLEMENTATION
# ------------------------------------------------------------

cat("\n===== R30.4 — EXACT IMPLEMENTATION SEARCH =====\n")

search_terms <- c(
  "Probability_Improvement",
  "Risk_Ratio_Difference",
  "Risk_Ratio_Top_Bottom",
  "Top25_Error_Capture",
  "Error_Capture_Difference",
  "step12_fold2_cluster_bootstrap",
  "step12_reliability_results",
  "step12_paired_comparison",
  "step12_fold2_oot_results",
  "bootstrap_repetitions",
  "Bootstrap_N",
  "boot_means",
  "cluster_bootstrap",
  "sample\\(",
  "replace[[:space:]]*=[[:space:]]*TRUE",
  "quantile\\(",
  "CI_Lower",
  "CI_Upper",
  "clipp",
  "pmax\\(",
  "pmin\\(",
  "predictions?[[:space:]]*<[[:space:]]*0",
  "predictions?[[:space:]]*<-[[:space:]]*pmax",
  "Extended",
  "Baseline"
)

search_pattern <- paste(search_terms, collapse = "|")

source_hit_files <- list()
total_hits <- 0L

for (f in source_files) {
  lines <- read_ascii_lines(f)
  if (length(lines) == 0L) next

  hits <- grep(
    search_pattern,
    lines,
    ignore.case = TRUE,
    perl = TRUE
  )

  if (length(hits) == 0L) next

  source_hit_files[[f]] <- hits
  total_hits <- total_hits + length(hits)

  cat("\n============================================================\n")
  cat("SOURCE FILE:", f, "\n")
  cat("MATCHING LINES:", length(hits), "\n")
  cat("============================================================\n")

  # Print up to 120 matching lines per file, with surrounding context.
  displayed_hits <- head(hits, 120L)

  selected_lines <- sort(unique(unlist(
    lapply(displayed_hits, function(i) {
      seq(
        max(1L, i - 5L),
        min(length(lines), i + 7L)
      )
    })
  )))

  previous_line <- 0L

  for (i in selected_lines) {
    if (previous_line > 0L && i > previous_line + 1L) {
      cat("       | ...\n")
    }

    cat(sprintf("%05d | %s\n", i, lines[i]))
    previous_line <- i
  }

  if (length(hits) > length(displayed_hits)) {
    cat(
      "\nNOTE: Display capped at 120 matching lines for this file; ",
      length(hits) - length(displayed_hits),
      " additional matching lines were not printed.\n",
      sep = ""
    )
  }
}

cat("\n===== R30.4 SEARCH TOTALS =====\n")
cat("Files with matches:", length(source_hit_files), "\n")
cat("Total matching lines:", total_hits, "\n")

if (length(source_hit_files) == 0L) {
  cat("NO MATCHES FOUND IN DISCOVERED SOURCE FILES.\n")
}

# ------------------------------------------------------------
# 6. RANK LIKELY PHASE 5 SOURCE FILES
# ------------------------------------------------------------

cat("\n===== R30.5 — LIKELY PHASE 5 SOURCE FILES =====\n")

if (length(source_hit_files) > 0L) {
  candidate_names <- names(source_hit_files)

  candidate_score <- vapply(
    candidate_names,
    function(f) {
      lines <- read_ascii_lines(f)
      text_blob <- paste(lines, collapse = "\n")

      score <- 0L
      score <- score + 10L * grepl(
        "Probability_Improvement",
        text_blob,
        fixed = TRUE
      )
      score <- score + 10L * grepl(
        "Risk_Ratio_Difference",
        text_blob,
        fixed = TRUE
      )
      score <- score + 10L * grepl(
        "step12_fold2_cluster_bootstrap",
        text_blob,
        fixed = TRUE
      )
      score <- score + 5L * grepl(
        "step12_reliability_results",
        text_blob,
        fixed = TRUE
      )
      score <- score + 5L * grepl(
        "Top25_Error_Capture",
        text_blob,
        fixed = TRUE
      )
      score
    },
    integer(1)
  )

  ranking <- data.frame(
    Score = candidate_score,
    Source_File = candidate_names,
    Matching_Lines = vapply(
      source_hit_files,
      length,
      integer(1)
    ),
    stringsAsFactors = FALSE
  )

  ranking <- ranking[
    order(-ranking$Score, -ranking$Matching_Lines),
    ,
    drop = FALSE
  ]

  print(ranking, row.names = FALSE)
} else {
  cat("No candidate source files can be ranked.\n")
}

# ------------------------------------------------------------
# 7. TARGETED SEARCH: PROBABILITY DIRECTION
# ------------------------------------------------------------

cat("\n===== R30.6 — PROBABILITY IMPROVEMENT TARGET =====\n")

probability_pattern <- paste(
  c(
    "Probability_Improvement",
    "mean\\([^\\n]*(boot|improv|diff)",
    "sum\\([^\\n]*(boot|improv|diff)",
    "MAE_Difference",
    "RMSE_Difference",
    "Spearman_Difference",
    "Risk_Ratio_Difference",
    "Error_Capture_Difference"
  ),
  collapse = "|"
)

for (f in names(source_hit_files)) {
  lines <- read_ascii_lines(f)

  hits <- grep(
    probability_pattern,
    lines,
    ignore.case = TRUE,
    perl = TRUE
  )

  if (length(hits) == 0L) next

  cat("\nSOURCE:", f, "\n")

  selected <- sort(unique(unlist(
    lapply(hits, function(i) {
      seq(
        max(1L, i - 4L),
        min(length(lines), i + 6L)
      )
    })
  )))

  for (i in selected) {
    cat(sprintf("%05d | %s\n", i, lines[i]))
  }
}

# ------------------------------------------------------------
# 8. TARGETED SEARCH: RISK RATIO AGGREGATION
# ------------------------------------------------------------

cat("\n===== R30.7 — RISK RATIO ESTIMAND TARGET =====\n")

risk_pattern <- paste(
  c(
    "Risk_Ratio_Top_Bottom",
    "Risk_Ratio_Difference",
    "Top25_Mean_Actual_Error",
    "Bottom25_Mean_Actual_Error",
    "Top25_N",
    "quantile\\(",
    "aggregate\\(",
    "group_by\\(",
    "summarise\\(",
    "mean\\(",
    "sum\\("
  ),
  collapse = "|"
)

for (f in names(source_hit_files)) {
  lines <- read_ascii_lines(f)

  hits <- grep(
    risk_pattern,
    lines,
    ignore.case = TRUE,
    perl = TRUE
  )

  if (length(hits) == 0L) next

  cat("\nSOURCE:", f, "\n")

  selected <- sort(unique(unlist(
    lapply(hits, function(i) {
      seq(
        max(1L, i - 4L),
        min(length(lines), i + 6L)
      )
    })
  )))

  for (i in selected) {
    cat(sprintf("%05d | %s\n", i, lines[i]))
  }
}

# ------------------------------------------------------------
# 9. TARGETED SEARCH: CLIPPING IMPLEMENTATION
# ------------------------------------------------------------

cat("\n===== R30.8 — PREDICTION CLIPPING TARGET =====\n")

clip_pattern <- paste(
  c(
    "clipp",
    "pmax\\(",
    "pmin\\(",
    "predictions?[[:space:]]*<[[:space:]]*0",
    "sum\\([^\\n]*<[^\\n]*0",
    "Extended_Clipped",
    "Baseline_Clipped",
    "inverse",
    "expm1",
    "exp\\("
  ),
  collapse = "|"
)

for (f in names(source_hit_files)) {
  lines <- read_ascii_lines(f)

  hits <- grep(
    clip_pattern,
    lines,
    ignore.case = TRUE,
    perl = TRUE
  )

  if (length(hits) == 0L) next

  cat("\nSOURCE:", f, "\n")

  selected <- sort(unique(unlist(
    lapply(hits, function(i) {
      seq(
        max(1L, i - 5L),
        min(length(lines), i + 7L)
      )
    })
  )))

  for (i in selected) {
    cat(sprintf("%05d | %s\n", i, lines[i]))
  }
}

# ------------------------------------------------------------
# 10. FINAL STATUS
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("R30 COMPLETED\n")
cat("READ ONLY — NO MODEL TRAINING\n")
cat("NO BOOTSTRAP REGENERATION\n")
cat("NO SOURCE EXECUTION\n")
cat("NO CSV MODIFICATION\n")
cat("NO RESULT OVERWRITE\n")
cat("============================================================\n")

cat("\nNEXT REVIEW TARGETS:\n")
cat("1. Probability_Improvement formula and metric direction.\n")
cat("2. Risk-ratio point-estimate and bootstrap estimands.\n")
cat("3. Paired unit-cluster bootstrap sampling implementation.\n")
cat("4. Confidence-interval calculation.\n")
cat("5. XGBoost clipping rule and the six affected predictions.\n")
cat("6. Availability of prediction-level Phase 5 files.\n")

cat("\nSend the complete R30 console output for the next review.\n")
