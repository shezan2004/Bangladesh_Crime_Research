# ============================================================
# R29 — PHASE 5 READ-ONLY CONSISTENCY AUDIT
# Purpose:
#   1. Reconstruct Extended - Baseline differences from reliability results.
#   2. Verify the reconstructed differences against paired_comparison.csv.
#   3. Verify Fold 2 reliability rows against fold2_oot_results.csv.
#   4. Compare Fold 2 point differences with saved cluster-bootstrap means.
#   5. Check bootstrap confidence intervals and Probability_Improvement direction.
#   6. Summarize clipping counts.
#
# SAFETY:
#   - READ ONLY
#   - Does NOT train or retrain any model.
#   - Does NOT run or regenerate bootstrap samples.
#   - Does NOT modify, overwrite, delete, or create project result files.
#   - Prints diagnostics to the R console only.
# ============================================================

cat("\n============================================================\n")
cat("R29 — PHASE 5 READ-ONLY CONSISTENCY AUDIT\n")
cat("============================================================\n")

# ------------------------------------------------------------
# 0. PATHS AND SETTINGS
# ------------------------------------------------------------

project_dir <- paste0(
  "E:/Ten Semester/IDS/",
  "Bangladesh_Crime_Research_Working"
)

phase5_dir <- file.path(
  project_dir,
  "results",
  "phase5_step12_reliability_audit"
)

tolerance <- 1e-8

required_files <- c(
  "step12_clipping_audit.csv",
  "step12_fold2_cluster_bootstrap.csv",
  "step12_fold2_oot_results.csv",
  "step12_paired_comparison.csv",
  "step12_reliability_results.csv"
)

file_paths <- file.path(phase5_dir, required_files)
missing_files <- required_files[!file.exists(file_paths)]

cat("\nPROJECT DIRECTORY:\n", project_dir, "\n")
cat("PHASE 5 DIRECTORY:\n", phase5_dir, "\n")

if (length(missing_files) > 0L) {
  cat("\nMISSING REQUIRED FILES:\n")
  print(missing_files)
  stop("R29 stopped: required Phase 5 CSV file(s) are missing.")
}

cat("\nAll five required Phase 5 CSV files are present.\n")

# ------------------------------------------------------------
# 1. READ EXISTING CSV FILES — NO WRITING
# ------------------------------------------------------------

read_phase5_csv <- function(filename) {
  read.csv(
    file.path(phase5_dir, filename),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

clipping <- read_phase5_csv("step12_clipping_audit.csv")
bootstrap <- read_phase5_csv("step12_fold2_cluster_bootstrap.csv")
fold2_oot <- read_phase5_csv("step12_fold2_oot_results.csv")
paired <- read_phase5_csv("step12_paired_comparison.csv")
reliability <- read_phase5_csv("step12_reliability_results.csv")

cat("\n===== R29.1 — FILE DIMENSIONS =====\n")
cat("Clipping audit:       ", nrow(clipping), "x", ncol(clipping), "\n")
cat("Fold 2 bootstrap:     ", nrow(bootstrap), "x", ncol(bootstrap), "\n")
cat("Fold 2 OOT results:   ", nrow(fold2_oot), "x", ncol(fold2_oot), "\n")
cat("Paired comparison:   ", nrow(paired), "x", ncol(paired), "\n")
cat("Reliability results: ", nrow(reliability), "x", ncol(reliability), "\n")

# ------------------------------------------------------------
# 2. REQUIRED COLUMN CHECKS
# ------------------------------------------------------------

required_reliability <- c(
  "Fold", "Test_Origin", "Model", "Transform", "Estimator",
  "N", "MAE", "RMSE", "Spearman",
  "Risk_Ratio_Top_Bottom", "Top25_Error_Capture"
)

required_paired <- c(
  "Fold", "Model", "Transform",
  "MAE_Difference", "RMSE_Difference",
  "Spearman_Difference", "Risk_Ratio_Difference",
  "Error_Capture_Difference"
)

required_bootstrap <- c(
  "Model", "Transform", "Metric", "Bootstrap_N",
  "Mean_Difference", "CI_Lower", "CI_Upper",
  "Probability_Improvement"
)

required_clipping <- c(
  "Fold", "Model", "Transform",
  "Baseline_Clipped", "Extended_Clipped"
)

check_columns <- function(dat, required, label) {
  missing <- setdiff(required, names(dat))
  if (length(missing) > 0L) {
    cat("\nMISSING COLUMNS IN", label, ":\n")
    print(missing)
    stop(paste("R29 stopped: required columns missing in", label))
  }
  cat(label, ": required columns present — PASS\n")
}

cat("\n===== R29.2 — SCHEMA CHECK =====\n")
check_columns(reliability, required_reliability, "Reliability results")
check_columns(paired, required_paired, "Paired comparison")
check_columns(bootstrap, required_bootstrap, "Bootstrap results")
check_columns(clipping, required_clipping, "Clipping audit")

# ------------------------------------------------------------
# 3. HELPER FUNCTIONS
# ------------------------------------------------------------

make_key <- function(dat, columns) {
  pieces <- lapply(dat[columns], function(x) {
    ifelse(is.na(x), "<NA>", as.character(x))
  })
  do.call(paste, c(pieces, sep = "|"))
}

max_abs_difference <- function(a, b) {
  valid <- is.finite(a) & is.finite(b)
  if (!any(valid)) return(NA_real_)
  max(abs(a[valid] - b[valid]))
}

compare_numeric_columns <- function(reference, candidate, columns,
                                     key_columns, label,
                                     tol = tolerance) {
  ref_key <- make_key(reference, key_columns)
  cand_key <- make_key(candidate, key_columns)

  if (anyDuplicated(ref_key) || anyDuplicated(cand_key)) {
    cat("\n", label, ": duplicate comparison keys detected.\n")
    return(data.frame(
      Variable = columns,
      Max_Absolute_Difference = NA_real_,
      Result = "FAIL_DUPLICATE_KEYS",
      stringsAsFactors = FALSE
    ))
  }

  idx <- match(ref_key, cand_key)

  if (anyNA(idx)) {
    cat("\n", label, ": unmatched keys detected.\n")
    return(data.frame(
      Variable = columns,
      Max_Absolute_Difference = NA_real_,
      Result = "FAIL_UNMATCHED_KEYS",
      stringsAsFactors = FALSE
    ))
  }

  output <- lapply(columns, function(nm) {
    a <- as.numeric(reference[[nm]])
    b <- as.numeric(candidate[[nm]][idx])

    same_missingness <- is.na(a) == is.na(b)
    both_finite <- is.finite(a) & is.finite(b)

    pass <- all(
      same_missingness &
        (!both_finite | abs(a - b) <= tol)
    )

    data.frame(
      Variable = nm,
      Max_Absolute_Difference = max_abs_difference(a, b),
      Result = if (pass) "PASS" else "FAIL",
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, output)
}

# ------------------------------------------------------------
# 4. RECONSTRUCT EXTENDED - BASELINE DIFFERENCES
# ------------------------------------------------------------

cat("\n===== R29.3 — RECONSTRUCT PAIRED DIFFERENCES =====\n")

key_columns <- c("Fold", "Model", "Transform")

reliability$Estimator <- trimws(as.character(reliability$Estimator))
reliability$Fold <- trimws(as.character(reliability$Fold))
reliability$Model <- trimws(as.character(reliability$Model))
reliability$Transform <- trimws(as.character(reliability$Transform))

numeric_reliability_columns <- c(
  "MAE", "RMSE", "Spearman",
  "Risk_Ratio_Top_Bottom", "Top25_Error_Capture"
)

for (nm in numeric_reliability_columns) {
  reliability[[nm]] <- as.numeric(reliability[[nm]])
}

baseline <- reliability[
  reliability$Estimator == "Baseline",
  ,
  drop = FALSE
]

extended <- reliability[
  reliability$Estimator == "Extended",
  ,
  drop = FALSE
]

baseline_key <- make_key(baseline, key_columns)
extended_key <- make_key(extended, key_columns)

cat("Baseline rows:", nrow(baseline), "\n")
cat("Extended rows:", nrow(extended), "\n")
cat("Duplicate Baseline keys:", sum(duplicated(baseline_key)), "\n")
cat("Duplicate Extended keys:", sum(duplicated(extended_key)), "\n")

if (anyDuplicated(baseline_key) || anyDuplicated(extended_key)) {
  stop("R29 stopped: duplicate Fold/Model/Transform estimator keys.")
}

baseline_index <- match(extended_key, baseline_key)

if (anyNA(baseline_index)) {
  cat("\nExtended rows without matching Baseline rows:\n")
  print(extended[is.na(baseline_index), key_columns, drop = FALSE])
  stop("R29 stopped: Baseline/Extended pairing is incomplete.")
}

baseline_matched <- baseline[baseline_index, , drop = FALSE]

reconstructed <- data.frame(
  Fold = extended$Fold,
  Model = extended$Model,
  Transform = extended$Transform,
  MAE_Difference = extended$MAE - baseline_matched$MAE,
  RMSE_Difference = extended$RMSE - baseline_matched$RMSE,
  Spearman_Difference = extended$Spearman - baseline_matched$Spearman,
  Risk_Ratio_Difference =
    extended$Risk_Ratio_Top_Bottom -
    baseline_matched$Risk_Ratio_Top_Bottom,
  Error_Capture_Difference =
    extended$Top25_Error_Capture -
    baseline_matched$Top25_Error_Capture,
  stringsAsFactors = FALSE
)

cat("\nReconstructed rows:", nrow(reconstructed), "\n")
cat("Expected paired rows:", nrow(paired), "\n")

if (nrow(reconstructed) != nrow(paired)) {
  cat("WARNING: reconstructed and saved paired row counts differ.\n")
}

# ------------------------------------------------------------
# 5. VERIFY RECONSTRUCTED VALUES AGAINST PAIRED CSV
# ------------------------------------------------------------

cat("\n===== R29.4 — PAIRED COMPARISON VERIFICATION =====\n")

paired$Fold <- trimws(as.character(paired$Fold))
paired$Model <- trimws(as.character(paired$Model))
paired$Transform <- trimws(as.character(paired$Transform))

difference_columns <- c(
  "MAE_Difference",
  "RMSE_Difference",
  "Spearman_Difference",
  "Risk_Ratio_Difference",
  "Error_Capture_Difference"
)

for (nm in difference_columns) {
  paired[[nm]] <- as.numeric(paired[[nm]])
}

paired_check <- compare_numeric_columns(
  reference = paired,
  candidate = reconstructed,
  columns = difference_columns,
  key_columns = key_columns,
  label = "Paired comparison arithmetic",
  tol = tolerance
)

print(paired_check, row.names = FALSE)

paired_pass <- all(paired_check$Result == "PASS")
cat("\nPAIRED COMPARISON ARITHMETIC:",
    if (paired_pass) "PASS" else "FAIL", "\n")

# ------------------------------------------------------------
# 6. VERIFY FOLD 2 OOT FILE AGAINST RELIABILITY FILE
# ------------------------------------------------------------

cat("\n===== R29.5 — FOLD 2 OOT DUPLICATE CHECK =====\n")

oot_key_columns <- c("Fold", "Model", "Transform", "Estimator")

rel_fold2 <- reliability[
  reliability$Fold == "Fold_2",
  ,
  drop = FALSE
]

oot_fold2 <- fold2_oot[
  fold2_oot$Fold == "Fold_2",
  ,
  drop = FALSE
]

common_numeric_columns <- intersect(
  names(rel_fold2)[vapply(rel_fold2, is.numeric, logical(1))],
  names(oot_fold2)[vapply(oot_fold2, is.numeric, logical(1))]
)

cat("Fold 2 reliability rows:", nrow(rel_fold2), "\n")
cat("Fold 2 OOT rows:", nrow(oot_fold2), "\n")
cat("Shared numeric columns:", length(common_numeric_columns), "\n")

fold2_oot_check <- compare_numeric_columns(
  reference = rel_fold2,
  candidate = oot_fold2,
  columns = common_numeric_columns,
  key_columns = oot_key_columns,
  label = "Fold 2 OOT vs reliability",
  tol = tolerance
)

print(fold2_oot_check, row.names = FALSE)

fold2_oot_pass <- (
  nrow(rel_fold2) == nrow(oot_fold2) &&
    nrow(fold2_oot_check) > 0L &&
    all(fold2_oot_check$Result == "PASS")
)

cat("\nFOLD 2 OOT CONSISTENCY:",
    if (fold2_oot_pass) "PASS" else "FAIL", "\n")

# ------------------------------------------------------------
# 7. COMPARE FOLD 2 POINT DIFFERENCES WITH BOOTSTRAP MEANS
# ------------------------------------------------------------

cat("\n===== R29.6 — BOOTSTRAP VS FOLD 2 POINT ESTIMATES =====\n")

bootstrap$Model <- trimws(as.character(bootstrap$Model))
bootstrap$Transform <- trimws(as.character(bootstrap$Transform))
bootstrap$Metric <- trimws(as.character(bootstrap$Metric))

bootstrap_numeric_columns <- c(
  "Bootstrap_N", "Mean_Difference",
  "CI_Lower", "CI_Upper", "Probability_Improvement"
)

for (nm in bootstrap_numeric_columns) {
  bootstrap[[nm]] <- as.numeric(bootstrap[[nm]])
}

fold2_paired <- paired[
  paired$Fold == "Fold_2",
  ,
  drop = FALSE
]

fold2_key <- paste(
  fold2_paired$Model,
  fold2_paired$Transform,
  sep = "|"
)

bootstrap_key <- paste(
  bootstrap$Model,
  bootstrap$Transform,
  sep = "|"
)

if (anyDuplicated(fold2_key)) {
  stop("R29 stopped: duplicate Fold 2 paired keys.")
}

if (anyDuplicated(paste(bootstrap_key, bootstrap$Metric, sep = "|"))) {
  stop("R29 stopped: duplicate bootstrap Model/Transform/Metric keys.")
}

fold2_index <- match(bootstrap_key, fold2_key)

if (anyNA(fold2_index)) {
  cat("\nBootstrap rows without matching Fold 2 paired results:\n")
  print(bootstrap[is.na(fold2_index), ])
  stop("R29 stopped: bootstrap-to-paired matching is incomplete.")
}

valid_metrics <- c(
  "MAE_Difference",
  "RMSE_Difference",
  "Spearman_Difference",
  "Risk_Ratio_Difference",
  "Error_Capture_Difference"
)

invalid_metrics <- setdiff(unique(bootstrap$Metric), valid_metrics)

if (length(invalid_metrics) > 0L) {
  cat("\nUnexpected bootstrap metric labels:\n")
  print(invalid_metrics)
  stop("R29 stopped: unexpected bootstrap Metric label(s).")
}

point_estimate <- vapply(
  seq_len(nrow(bootstrap)),
  function(i) {
    as.numeric(
      fold2_paired[[bootstrap$Metric[i]]][fold2_index[i]]
    )
  },
  numeric(1)
)

direction <- ifelse(
  bootstrap$Metric %in% c("MAE_Difference", "RMSE_Difference"),
  "Lower is better",
  "Higher is better"
)

point_sign <- sign(point_estimate)
bootstrap_sign <- sign(bootstrap$Mean_Difference)

sign_mismatch <- (
  is.finite(point_estimate) &
    is.finite(bootstrap$Mean_Difference) &
    point_sign != 0 &
    bootstrap_sign != 0 &
    point_sign != bootstrap_sign
)

ci_includes_zero <- (
  bootstrap$CI_Lower <= 0 &
    bootstrap$CI_Upper >= 0
)

probability_valid <- (
  is.finite(bootstrap$Probability_Improvement) &
    bootstrap$Probability_Improvement >= 0 &
    bootstrap$Probability_Improvement <= 1
)

mean_favors_improvement <- ifelse(
  bootstrap$Metric %in% c("MAE_Difference", "RMSE_Difference"),
  bootstrap$Mean_Difference < 0,
  bootstrap$Mean_Difference > 0
)

probability_favors_improvement <- (
  bootstrap$Probability_Improvement > 0.5
)

direction_consistent <- (
  mean_favors_improvement == probability_favors_improvement
)

bootstrap_comparison <- data.frame(
  Model = bootstrap$Model,
  Transform = bootstrap$Transform,
  Metric = bootstrap$Metric,
  Direction = direction,
  Fold2_Paired_Difference = point_estimate,
  Bootstrap_Mean_Difference = bootstrap$Mean_Difference,
  Bootstrap_Minus_Point = bootstrap$Mean_Difference - point_estimate,
  Sign_Mismatch = sign_mismatch,
  CI_Lower = bootstrap$CI_Lower,
  CI_Upper = bootstrap$CI_Upper,
  CI_Includes_Zero = ci_includes_zero,
  Probability_Improvement = bootstrap$Probability_Improvement,
  Mean_Probability_Direction_Consistent = direction_consistent,
  Bootstrap_N = bootstrap$Bootstrap_N,
  stringsAsFactors = FALSE
)

print(bootstrap_comparison, row.names = FALSE, digits = 8)

cat("\nBootstrap rows:", nrow(bootstrap), "\n")
cat("CI intervals containing zero:",
    sum(ci_includes_zero, na.rm = TRUE), "\n")
cat("CI intervals excluding zero:",
    sum(!ci_includes_zero, na.rm = TRUE), "\n")
cat("Point-estimate/bootstrap-mean sign mismatches:",
    sum(sign_mismatch, na.rm = TRUE), "\n")
cat("Invalid Probability_Improvement values:",
    sum(!probability_valid), "\n")
cat("Mean/probability direction disagreements:",
    sum(!direction_consistent, na.rm = TRUE), "\n")

if (any(sign_mismatch, na.rm = TRUE)) {
  cat("\nWARNING — SIGN MISMATCH ROWS:\n")
  print(
    bootstrap_comparison[
      bootstrap_comparison$Sign_Mismatch,
      ,
      drop = FALSE
    ],
    row.names = FALSE,
    digits = 8
  )
} else {
  cat("\nNo point-estimate/bootstrap-mean sign mismatch detected.\n")
}

cat(
  "\nNOTE: A difference between the Fold 2 point estimate and the ",
  "bootstrap mean is not automatically an error. The two can differ ",
  "if the bootstrap uses a different cluster-level aggregation estimand.\n",
  sep = ""
)

# ------------------------------------------------------------
# 8. BOOTSTRAP STRUCTURE CHECKS
# ------------------------------------------------------------

cat("\n===== R29.7 — BOOTSTRAP STRUCTURE CHECK =====\n")

cat("Bootstrap_N values:\n")
print(table(bootstrap$Bootstrap_N, useNA = "ifany"))

cat("\nProbability_Improvement summary:\n")
print(summary(bootstrap$Probability_Improvement))

cat("\nCI width summary:\n")
print(summary(bootstrap$CI_Upper - bootstrap$CI_Lower))

bootstrap_structure_pass <- (
  all(is.finite(bootstrap$Mean_Difference)) &&
    all(is.finite(bootstrap$CI_Lower)) &&
    all(is.finite(bootstrap$CI_Upper)) &&
    all(bootstrap$CI_Lower <= bootstrap$CI_Upper) &&
    all(probability_valid) &&
    all(bootstrap$Bootstrap_N > 0)
)

cat(
  "\nBOOTSTRAP STRUCTURE:",
  if (bootstrap_structure_pass) "PASS" else "FAIL",
  "\n"
)

# ------------------------------------------------------------
# 9. CLIPPING AUDIT
# ------------------------------------------------------------

cat("\n===== R29.8 — CLIPPING AUDIT =====\n")

clipping$Baseline_Clipped <- as.numeric(clipping$Baseline_Clipped)
clipping$Extended_Clipped <- as.numeric(clipping$Extended_Clipped)

cat("\nOriginal fold-level clipping rows:\n")
print(clipping, row.names = FALSE)

clipping_summary <- aggregate(
  cbind(Baseline_Clipped, Extended_Clipped) ~ Model + Transform,
  data = clipping,
  FUN = sum
)

cat("\nClipping totals by Model and Transform:\n")
print(clipping_summary, row.names = FALSE)

nonzero_clipping <- clipping[
  clipping$Baseline_Clipped > 0 |
    clipping$Extended_Clipped > 0,
  ,
  drop = FALSE
]

cat("\nRows with nonzero clipping:\n")
if (nrow(nonzero_clipping) > 0L) {
  print(nonzero_clipping, row.names = FALSE)
} else {
  cat("None.\n")
}

cat(
  "\nTotal Baseline clipped predictions:",
  sum(clipping$Baseline_Clipped, na.rm = TRUE),
  "\n"
)

cat(
  "Total Extended clipped predictions:",
  sum(clipping$Extended_Clipped, na.rm = TRUE),
  "\n"
)

# ------------------------------------------------------------
# 10. FINAL AUDIT SUMMARY
# ------------------------------------------------------------

cat("\n============================================================\n")
cat("R29 — FINAL AUDIT SUMMARY\n")
cat("============================================================\n")

cat(
  "1. Required files present: PASS\n"
)

cat(
  "2. Paired comparison arithmetic:",
  if (paired_pass) "PASS" else "FAIL",
  "\n"
)

cat(
  "3. Fold 2 OOT consistency:",
  if (fold2_oot_pass) "PASS" else "FAIL",
  "\n"
)

cat(
  "4. Bootstrap structure:",
  if (bootstrap_structure_pass) "PASS" else "FAIL",
  "\n"
)

cat(
  "5. Point/bootstrap sign mismatches:",
  sum(sign_mismatch, na.rm = TRUE),
  "\n"
)

cat(
  "6. Confidence intervals containing zero:",
  sum(ci_includes_zero, na.rm = TRUE),
  "of",
  nrow(bootstrap),
  "\n"
)

cat(
  "7. Nonzero clipping rows:",
  nrow(nonzero_clipping),
  "\n"
)

cat("\nINTERPRETATION:\n")

if (!paired_pass) {
  cat("- Investigate the paired-comparison arithmetic before publication.\n")
} else {
  cat("- Saved paired differences match Extended minus Baseline calculations.\n")
}

if (!fold2_oot_pass) {
  cat("- Investigate differences between Fold 2 OOT and reliability CSV files.\n")
} else {
  cat("- Fold 2 OOT rows agree with the Fold 2 reliability rows.\n")
}

if (any(sign_mismatch, na.rm = TRUE)) {
  cat("- Investigate bootstrap/point-estimate sign mismatches and aggregation definitions.\n")
}

if (any(ci_includes_zero, na.rm = TRUE)) {
  cat("- Bootstrap intervals containing zero do not establish a directional difference at that interval level.\n")
}

if (nrow(nonzero_clipping) > 0L) {
  cat("- Review the nonzero clipping rows and document the clipping rule.\n")
}

cat("\n============================================================\n")
cat("R29 COMPLETED\n")
cat("READ ONLY — NO MODEL TRAINING\n")
cat("NO BOOTSTRAP REGENERATION\n")
cat("NO CSV MODIFICATION\n")
cat("NO RESULT OVERWRITE\n")
cat("============================================================\n")
