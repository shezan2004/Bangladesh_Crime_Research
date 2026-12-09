# ============================================================================
# R32 — PHASE 5B: CHRONOLOGICAL RELIABILITY RECONSTRUCTION, VERSION 2 (DATE FIX)
# A NEW, SEPARATE experiment — NOT a reproduction of legacy Phase 5 Step 12.
#
# Input:  Phase 4.2 saved, historical, out-of-origin forecasting predictions.
# Target: realized absolute forecasting error, in number of cases.
# Baseline: previous observed average error for the same model and police unit.
# Extended: previous observed unit+horizon error shrunk toward Baseline.
#           Shrinkage strength k=2 is FIXED beforehand, not tuned on test.
# Evaluation: last two forecast origins, chronological/prequential.
#
# STRICT LEAKAGE RULE:
#  A training label is available only when both its forecasting Origin and
#  its actual Forecast_Date are strictly BEFORE the new test Origin.
#
# CONSTRAINTS:
#  - Does not fit or retrain RF/SARIMA/XGBoost forecasting models.
#  - Does not execute or claim to reproduce original Phase 5 code.
#  - Does not run bootstrap or statistical significance tests.
#  - Never touches old results. Writes ONLY into a NEW output directory.
#  - Stops rather than overwriting if that output directory already exists.
# ============================================================================

project_dir <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
infile <- file.path(project_dir, "results",
                    "phase4_2_historical_origin_robustness",
                    "phase4_2_historical_origin_predictions.csv")
outdir <- file.path(project_dir, "results", "phase5b_reconstruction_v2")
models <- c("SARIMA", "Random_Forest", "XGBoost")
shrinkage_k <- 2.0                    # Fixed a priori; NOT fitted on test data

audit <- character()
note <- function(...) {
  s <- paste0(...)
  cat(s, "\n", sep = "")
  audit <<- c(audit, s)
}

note("========================================================")
note("R32 — PHASE 5B CHRONOLOGICAL RECONSTRUCTION — VERSION 2 (DATE FIX)")
note("========================================================")
note("NEW EXPERIMENT; NOT ORIGINAL PHASE 5 REPRODUCTION")
note("INPUT: ", infile)
note("OUTPUT: ", outdir)

if (!file.exists(infile)) stop("INPUT FILE NOT FOUND; no file written: ", infile)
if (file.exists(outdir) || dir.exists(outdir)) {
  stop("OUTPUT DIRECTORY ALREADY EXISTS; refusing to overwrite: ", outdir,
       "\nIf you need a fresh run, choose a new versioned folder name.")
}

raw <- read.csv(infile, stringsAsFactors = FALSE, check.names = FALSE)
needed <- c("Origin", "Unit", "Forecast_Date", "Horizon",
            "Model", "Actual", "Predicted")
if (!identical(names(raw), needed) &&
    length(setdiff(needed, names(raw))) > 0L) {
  stop("Input column mismatch: missing ",
       paste(setdiff(needed, names(raw)), collapse = ", "))
}

n_before <- nrow(raw)
raw$Origin <- as.Date(raw$Origin)
raw$Forecast_Date <- as.Date(raw$Forecast_Date)
raw$Horizon <- as.integer(raw$Horizon)
raw$Actual <- as.numeric(raw$Actual)
raw$Predicted <- as.numeric(raw$Predicted)
raw$Unit <- trimws(as.character(raw$Unit))
raw$Model <- trimws(as.character(raw$Model))

if (anyNA(raw[, needed])) stop("Missing values after input parsing")
if (any(!is.finite(raw$Actual)) || any(!is.finite(raw$Predicted))) {
  stop("Nonfinite actual/predicted values")
}
if (any(raw$Actual < 0)) stop("Negative case counts in Actual")
if (any(raw$Horizon < 1L)) stop("Invalid forecast horizons")
if (any(raw$Forecast_Date <= raw$Origin)) {
  stop("Forecast_Date must be strictly after forecasting Origin")
}
if (!all(models %in% unique(raw$Model))) {
  stop("Expected SARIMA, Random_Forest, XGBoost are not all present")
}

# Verify that each row's month matches its declared forecast horizon.
month_index <- function(date) {
  as.integer(format(date, "%Y")) * 12L + as.integer(format(date, "%m"))
}
month_gap <- month_index(raw$Forecast_Date) - month_index(raw$Origin)
if (any(month_gap != raw$Horizon)) {
  bad <- which(month_gap != raw$Horizon)
  print(head(raw[bad, needed, drop = FALSE], 10))
  stop("Horizon/Forecast_Date mismatch")
}

# A row is uniquely a (forecast origin, unit, horizon, forecast model).
key <- paste(raw$Origin, raw$Unit, raw$Horizon, raw$Model, sep = "|")
if (anyDuplicated(key)) stop("Duplicate row key in Phase 4.2 predictions")

# Same underlying observed target must agree across all forecast models.
observed_key <- paste(raw$Unit, raw$Forecast_Date, sep = "|")
actual_unique <- tapply(raw$Actual, observed_key,
                        function(x) length(unique(x)))
if (any(actual_unique != 1L)) {
  stop("Conflicting actual observed totals for same unit and date")
}

raw$Absolute_Error <- abs(raw$Predicted - raw$Actual)
origins <- sort(unique(raw$Origin))
if (length(origins) < 4L) {
  stop("Need at least four historical origins for last-two-origin evaluation")
}
test_origins <- tail(origins, 2L)
note("Input rows: ", n_before)
note("Origins: ", paste(origins, collapse = ", "))
note("Held-out origins: ", paste(test_origins, collapse = ", "))
note("Available model labels: ", paste(sort(unique(raw$Model)), collapse = ", "))
note("Unique police units: ", length(unique(raw$Unit)))
note("Shrinkage k: ", shrinkage_k)

# Defines the two risk estimators; all features come from *past, realized*
# forecasting errors only. No current or future Actual/Error is accessed.
get_risk_scores <- function(train, test, model, test_origin) {
  tr <- train[train$Model == model, , drop = FALSE]
  te <- test[test$Model == model, , drop = FALSE]

  if (!nrow(tr) || !nrow(te)) return(NULL)
  if (any(tr$Origin >= test_origin) ||
      any(tr$Forecast_Date >= test_origin)) {
    stop("LEAKAGE GUARD FAILED for ", model, " / ", test_origin)
  }

  global_mean <- mean(tr$Absolute_Error)
  unit_mean <- aggregate(Absolute_Error ~ Unit, tr, mean)
  unit_n <- aggregate(Absolute_Error ~ Unit, tr, length)
  unit_h_mean <- aggregate(Absolute_Error ~ Unit + Horizon, tr, mean)
  unit_h_n <- aggregate(Absolute_Error ~ Unit + Horizon, tr, length)

  unit_map <- match(te$Unit, unit_mean$Unit)
  unit_h_key <- paste(te$Unit, te$Horizon, sep = "|")
  hist_h_key <- paste(unit_h_mean$Unit, unit_h_mean$Horizon, sep = "|")
  unit_h_map <- match(unit_h_key, hist_h_key)

  # A general model-level fallback is used ONLY if a unit has no past label.
  baseline <- ifelse(is.na(unit_map), global_mean,
                     unit_mean$Absolute_Error[unit_map])
  n_unit <- ifelse(is.na(unit_map), 0L,
                   unit_n$Absolute_Error[unit_map])
  n_uh <- ifelse(is.na(unit_h_map), 0L,
                 unit_h_n$Absolute_Error[unit_h_map])
  observed_uh <- ifelse(is.na(unit_h_map), 0,
                         unit_h_mean$Absolute_Error[unit_h_map])

  # Fixed empirical-Bayes-style shrinkage; no hyperparameter selection.
  extended <- (n_uh * observed_uh + shrinkage_k * baseline) /
    (n_uh + shrinkage_k)

  if (any(!is.finite(baseline)) || any(!is.finite(extended))) {
    stop("Nonfinite risk scores")
  }
  if (any(baseline < 0) || any(extended < 0)) {
    stop("Negative risk scores")
  }

  data.frame(
    Test_Origin = rep(as.character(test_origin), nrow(te)),
    Model = te$Model,
    Unit = te$Unit,
    Horizon = te$Horizon,
    Forecast_Date = as.character(te$Forecast_Date),
    Actual_Error = te$Absolute_Error,
    Baseline_Risk = baseline,
    Extended_Risk = extended,
    Past_N_Global = rep(nrow(tr), nrow(te)),
    Past_N_Unit = n_unit,
    Past_N_Unit_Horizon = n_uh,
    Max_Training_Origin = rep(as.character(max(tr$Origin)), nrow(te)),
    Max_Training_Forecast_Date = rep(
      as.character(max(tr$Forecast_Date)), nrow(te)),
    stringsAsFactors = FALSE
  )
}

score_lists <- list()
origin_audit <- list()
for (origin_index in seq_along(test_origins)) {
  # Preserve class=Date: iterating a Date vector directly drops its class.
  origin <- test_origins[origin_index]
  stopifnot(inherits(origin, "Date"), !is.na(origin))
  # Strict timestamp discipline: only labels realized BEFORE test origin.
  train <- raw[raw$Origin < origin & raw$Forecast_Date < origin,
               , drop = FALSE]
  test <- raw[raw$Origin == origin & raw$Model %in% models,
              , drop = FALSE]

  note("\nTEST ORIGIN ", format(origin, "%Y-%m-%d"),
       " | Past completed rows: ", nrow(train),
       " | Test rows: ", nrow(test))
  if (!nrow(train) || !nrow(test)) {
    stop("Cannot evaluate origin: missing completed history or test predictions")
  }
  for (m in models) {
    z <- get_risk_scores(train, test, m, origin)
    if (is.null(z) || !nrow(z)) {
      stop("No risk predictions for ", m, " at ", origin)
    }
    if (any(as.Date(z$Max_Training_Forecast_Date) >= origin)) {
      stop("Temporal leakage detected after score generation")
    }
    score_lists[[length(score_lists) + 1L]] <- z
    note("  ", m, " | evaluated rows=", nrow(z),
         " | historical rows=", unique(z$Past_N_Global),
         " | unit-horizon label count range=",
         min(z$Past_N_Unit_Horizon), "..", max(z$Past_N_Unit_Horizon))
    origin_audit[[length(origin_audit) + 1L]] <- data.frame(
      Test_Origin = as.character(origin),
      Model = m,
      Test_N = nrow(z),
      Train_N = nrow(train[train$Model == m, ]),
      Latest_Training_Forecast_Date = unique(z$Max_Training_Forecast_Date),
      Strictly_Past = all(as.Date(z$Max_Training_Forecast_Date) < origin),
      stringsAsFactors = FALSE
    )
  }
}

scores <- do.call(rbind, score_lists)
audit_table <- do.call(rbind, origin_audit)
stopifnot(nrow(scores) > 0L,
          !anyNA(scores),
          all(audit_table$Strictly_Past))

# Catch the original R32 bug BEFORE evaluating or writing results.
expected_origins <- format(test_origins, "%Y-%m-%d")
expected_rows <- length(test_origins) * length(models) *
  length(unique(raw$Unit)) * length(unique(raw$Horizon))
if (nrow(scores) != expected_rows) {
  stop("Unexpected scored-row count: ", nrow(scores),
       " (expected ", expected_rows, ")")
}
if (!setequal(unique(scores$Test_Origin), expected_origins)) {
  stop("Date-key mismatch: score Test_Origin not equal to expected ISO dates")
}
score_counts <- table(scores$Test_Origin, scores$Model)
n_expected_group <- length(unique(raw$Unit)) * length(unique(raw$Horizon))
if (!all(score_counts == n_expected_group)) {
  print(score_counts)
  stop("Incomplete model-by-test-origin evaluation groups")
}
note("\n===== DATE-KEY AND SCORE COVERAGE AUDIT =====")
print(score_counts)
note("Date-key validation: PASS (ISO test-origin dates)")
note("Expected evaluated rows: ", expected_rows)

# Ranking tie break: Unit then Horizon, stable and deterministic.
# This is an explicit design choice; top-quartile metrics are descriptive.
metrics <- function(actual, risk, units, horizons) {
  n <- length(actual)
  if (n == 0L) stop("EMPTY EVALUATION GROUP: check Test_Origin Date keys")
  stopifnot(n == length(risk), n == length(units), n == length(horizons))
  if (anyNA(actual) || anyNA(risk) || any(!is.finite(actual)) ||
      any(!is.finite(risk))) {
    stop("Invalid actual/risk score in evaluation group")
  }
  k <- max(1L, ceiling(0.25 * n))
  ord <- order(-risk, units, horizons)
  top <- ord[seq_len(k)]
  bottom <- ord[(n-k+1L):n]

  r_bottom <- mean(actual[bottom])
  rr <- if (!is.finite(r_bottom) || r_bottom <= 0) NA_real_ else
    mean(actual[top]) / r_bottom
  total_error <- sum(actual)
  capture <- if (!is.finite(total_error) || total_error <= 0) NA_real_ else
    sum(actual[top]) / total_error

  safe_cor <- function(x, y, method) {
    if (sd(x) == 0 || sd(y) == 0) return(NA_real_)
    suppressWarnings(cor(x, y, method = method))
  }

  c(N = n,
    MAE = mean(abs(actual - risk)),
    RMSE = sqrt(mean((actual - risk)^2)),
    Spearman = safe_cor(risk, actual, "spearman"),
    Pearson = safe_cor(risk, actual, "pearson"),
    Top25_N = k,
    Top25_Error_Capture = capture,
    Risk_Ratio_Top_Bottom = rr)
}

metrics_list <- list()
paired_list <- list()
for (origin in as.character(test_origins)) {
  for (m in models) {
    z <- scores[scores$Test_Origin == origin & scores$Model == m,
                , drop = FALSE]
    if (nrow(z) != n_expected_group) {
      stop("Evaluation key mismatch for ", origin, " / ", m,
           ": got ", nrow(z), " rows, expected ", n_expected_group)
    }
    b <- metrics(z$Actual_Error, z$Baseline_Risk, z$Unit, z$Horizon)
    e <- metrics(z$Actual_Error, z$Extended_Risk, z$Unit, z$Horizon)
    for (est in c("Baseline", "Extended")) {
      a <- if (est == "Baseline") b else e
      metrics_list[[length(metrics_list) + 1L]] <- data.frame(
        Test_Origin = origin,
        Model = m,
        Estimator = est,
        as.list(a),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
    paired_list[[length(paired_list) + 1L]] <- data.frame(
      Test_Origin = origin,
      Model = m,
      MAE_Difference = e["MAE"] - b["MAE"],
      RMSE_Difference = e["RMSE"] - b["RMSE"],
      Spearman_Difference = e["Spearman"] - b["Spearman"],
      Risk_Ratio_Difference = e["Risk_Ratio_Top_Bottom"] -
                              b["Risk_Ratio_Top_Bottom"],
      Error_Capture_Difference = e["Top25_Error_Capture"] -
                                 b["Top25_Error_Capture"],
      stringsAsFactors = FALSE
    )
  }
}

result_metrics <- do.call(rbind, metrics_list)
result_paired <- do.call(rbind, paired_list)
rownames(result_metrics) <- NULL
rownames(result_paired) <- NULL

note("\n===== DESCRIPTIVE PAIRED RESULTS (Extended minus Baseline) =====")
print(result_paired, row.names = FALSE, digits = 7)
note("NOTE: MAE/RMSE lower is better; rank correlation and capture higher is better.")
note("These differences are DESCRIPTIVE, not statistical-significance claims.")

# Checks precede folder creation; new directory is never an overwrite.
if (dir.exists(outdir) || file.exists(outdir)) {
  stop("Versioned output directory appeared during execution; aborting writes")
}
if (!dir.create(outdir, recursive = TRUE, showWarnings = FALSE)) {
  stop("Cannot create the new output directory: ", outdir)
}

write.csv(scores, file.path(outdir, "phase5b_row_level_risk_scores.csv"),
          row.names = FALSE)
write.csv(result_metrics, file.path(outdir, "phase5b_fold_metrics.csv"),
          row.names = FALSE)
write.csv(result_paired, file.path(outdir, "phase5b_paired_differences.csv"),
          row.names = FALSE)
write.csv(audit_table, file.path(outdir, "phase5b_temporal_audit.csv"),
          row.names = FALSE)

readme <- c(
  "PHASE 5B — NEW RECONSTRUCTION, VERSION 2 (DATE FIX)",
  "Version 2 corrects Date-class loss when iterating over test origins.",
  "Version 2 validates ISO origin keys and nonempty evaluation groups.",
  "NOT original Phase 5; do NOT compare methods as if equivalent.",
  paste("Input:", infile),
  paste("Input MD5:", unname(tools::md5sum(infile))),
  paste("Created (system time):", as.character(Sys.time())),
  paste("R version:", R.version.string),
  paste("Origins:", paste(origins, collapse = ", ")),
  paste("Test origins:", paste(test_origins, collapse = ", ")),
  paste("Models:", paste(models, collapse = ", ")),
  paste("Rows scored:", nrow(scores)),
  paste("Shrinkage k (predeclared):", shrinkage_k),
  "TRAIN: earlier origins AND forecast targets strictly earlier than test origin.",
  "BASELINE: model+unit past observed mean ABSOLUTE forecast error.",
  "EXTENDED: (n_model_unit_horizon*historical_mean_error + 2*baseline)/(n+2).",
  "For unseen unit: baseline falls back to model-level historical mean error.",
  "Error targets are absolute case counts, not normalized by historical scale.",
  "Models are not re-fitted. No bootstrap or significance tests were performed.",
  "Top25_N: ceiling(0.25 * n) per model and test origin.",
  "Ranking ties: score descending, then Unit ascending, then Horizon ascending.",
  "Risk ratio: mean realized error in predicted top 25% / mean in bottom 25%.",
  "Error capture: sum realized errors in predicted top 25% / sum all realized errors.",
  "No LOO feature is used or claimed. This is a conservative historical-error benchmark.",
  "Outputs: row_level_risk_scores, fold_metrics, paired_differences, temporal_audit.",
  "WARNING: Only two out-of-time origins. The results do not establish broad superiority.",
  "WARNING: Original Phase5 source, bootstrap and 612-row Step11 predictions remain missing."
)
writeLines(readme, file.path(outdir, "README_methodology.txt"), useBytes = TRUE)
writeLines(audit, file.path(outdir, "run_log.txt"), useBytes = TRUE)

note("\n========================================================")
note("R32 FINISHED. NEW OUTPUTS CREATED ONLY IN:")
note(outdir)
note("Scored rows: ", nrow(scores))
note("Model-by-origin comparisons: ", nrow(result_paired))
note("Original Phase 4.2 and legacy Phase 5 files: NOT MODIFIED")
note("No forecasting model trained and no bootstrap run.")
note("========================================================")
