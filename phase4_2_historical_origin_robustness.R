# ============================================================
# PHASE 4.2 — HISTORICAL FIXED-ORIGIN ROBUSTNESS EXPERIMENT
# Bangladesh Crime Forecasting | 17 Police Units
#
# Five 3-month fixed-origin forecast windows:
# 2023-12 -> Jan-Mar 2024
# 2024-06 -> Jul-Sep 2024
# 2024-12 -> Jan-Mar 2025
# 2025-06 -> Jul-Sep 2025
# 2025-12 -> Jan-Mar 2026
#
# Uses only observations available on/before each origin for fitting.
# Future actuals are used only after forecasts are generated.
# Rebuilds lag/rolling features from raw history and verifies them
# against crime_ml_features.csv before fitting any models.
# Reuses saved RF/XGBoost hyperparameters and original configurations.
# Does not modify original data, scripts, or model parameter files.
# All outputs go to a new Phase 4.2 results directory.
# ============================================================

cat("\nPHASE 4.2 — HISTORICAL FIXED-ORIGIN ROBUSTNESS\n")

# 0. Paths and dependencies
project_dir <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
historical_path <- file.path(project_dir, "crime_data_cleaned.csv")
feature_path <- file.path(project_dir, "crime_ml_features.csv")
rf_path <- file.path(project_dir, "results", "rf_best_params.rds")
xgb_path <- file.path(project_dir, "results", "xgb_best_params.rds")
out_dir <- file.path(project_dir, "results", "phase4_2_historical_origin_robustness")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

pkgs <- c("forecast", "ranger", "xgboost")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) stop("Install packages: ", paste(missing_pkgs, collapse = ", "))
missing_files <- c(historical_path, feature_path, rf_path, xgb_path)
missing_files <- missing_files[!file.exists(missing_files)]
if (length(missing_files)) stop("Missing required files:\n", paste(missing_files, collapse = "\n"))

# Recover the exact original MASTER_SEED; do not invent one.
get_master_seed <- function(root) {
  if (exists("MASTER_SEED", envir = .GlobalEnv, inherits = FALSE)) {
    z <- get("MASTER_SEED", envir = .GlobalEnv)
    if (length(z) == 1L && is.finite(as.numeric(z))) return(as.integer(z))
  }
  fs <- list.files(root, pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
  fs <- fs[!grepl("script_backups|archive|phase4_2_historical_origin_robustness", fs, ignore.case = TRUE)]
  hits <- character()
  for (f in fs) {
    x <- tryCatch(readLines(f, warn = FALSE), error = function(e) character())
    hits <- c(hits, grep("MASTER_SEED\\s*<-\\s*[0-9]+L?", x, value = TRUE))
  }
  if (!length(hits)) stop("Original MASTER_SEED not found. Define MASTER_SEED from the original project, then rerun. Do not guess it.")
  vals <- vapply(hits, function(x) {
    m <- regmatches(x, regexec("MASTER_SEED\\s*<-\\s*([0-9]+)L?", x))[[1]]
    if (length(m) >= 2) as.integer(m[2]) else NA_integer_
  }, integer(1))
  vals <- unique(vals[!is.na(vals)])
  if (length(vals) != 1L) stop("Multiple/no distinct numeric MASTER_SEED assignments found. Resolve the original seed first.")
  vals[1]
}
MASTER_SEED_PHASE42 <- get_master_seed(project_dir)
cat("Original MASTER_SEED:", MASTER_SEED_PHASE42, "\n")

# 1. Load and validate historical data
hist <- read.csv(historical_path, stringsAsFactors = FALSE, check.names = FALSE)
need <- c("date", "unit", "total_cases")
if (!all(need %in% names(hist))) stop("Historical data lacks: ", paste(setdiff(need, names(hist)), collapse = ", "))
hist$date <- as.Date(as.character(hist$date))
hist$unit <- as.character(hist$unit)
hist$total_cases <- as.numeric(hist$total_cases)
if (anyNA(hist$date) || anyNA(hist$unit) || anyNA(hist$total_cases) || any(!is.finite(hist$total_cases))) stop("Missing/non-finite historical date, unit, or target.")
hist <- hist[order(hist$unit, hist$date), ]
rownames(hist) <- NULL
expected_dates <- seq(as.Date("2019-01-01"), as.Date("2026-06-01"), by = "month")
units <- sort(unique(hist$unit))
if (nrow(hist) != 1530L || length(units) != 17L) stop("Expected 1,530 rows and 17 units.")
if (!identical(sort(unique(hist$date)), expected_dates)) stop("Historical date range is not exactly Jan 2019-Jun 2026.")
if (!all(table(hist$unit) == 90L) || !all(table(hist$date) == 17L)) stop("Expected 90 months per unit and 17 units per month.")
key_hist <- paste(hist$unit, hist$date, sep = "|")
if (anyDuplicated(key_hist) || any(hist$total_cases < 0)) stop("Duplicate unit-date keys or negative targets detected.")
cat("HISTORICAL INPUT AUDIT PASSED: 1,530 rows; 17 units; 90 months.\n")

# 2. Rebuild features using past observations only
model_features <- c("unit", "year", "month_number", "lag_1", "lag_3", "lag_12", "rolling_mean_3", "rolling_mean_6")
value_features <- c("year", "month_number", "lag_1", "lag_3", "lag_12", "rolling_mean_3", "rolling_mean_6", "total_cases")

rebuild_features <- function(d, unit_names) {
  ans <- vector("list", length(unit_names))
  for (j in seq_along(unit_names)) {
    u <- unit_names[j]
    z <- d[d$unit == u, ]
    z <- z[order(z$date), ]
    y <- z$total_cases
    n <- length(y)
    f <- data.frame(
      date = z$date, unit = z$unit,
      year = as.integer(format(z$date, "%Y")),
      month_number = as.integer(format(z$date, "%m")),
      lag_1 = NA_real_, lag_3 = NA_real_, lag_12 = NA_real_,
      rolling_mean_3 = NA_real_, rolling_mean_6 = NA_real_,
      total_cases = y
    )
    if (n >= 2) f$lag_1[2:n] <- y[1:(n - 1)]
    if (n >= 4) for (i in 4:n) {
      f$lag_3[i] <- y[i - 3]
      f$rolling_mean_3[i] <- mean(y[(i - 3):(i - 1)])
    }
    if (n >= 7) for (i in 7:n) f$rolling_mean_6[i] <- mean(y[(i - 6):(i - 1)])
    if (n >= 13) f$lag_12[13:n] <- y[1:(n - 12)]
    f <- f[!is.na(f$lag_12), ]
    ans[[j]] <- f
  }
  out <- do.call(rbind, ans)
  out <- out[order(out$unit, out$date), ]
  rownames(out) <- NULL
  out
}

features <- rebuild_features(hist, units)
if (nrow(features) != 1326L) stop("Expected 1,326 reconstructed feature rows; got ", nrow(features), ".")

# 3. Correct independent feature verification against saved ML file
saved <- read.csv(feature_path, stringsAsFactors = FALSE, check.names = FALSE)
required_saved <- unique(c("date", model_features, "total_cases"))
if (!all(required_saved %in% names(saved))) stop("crime_ml_features.csv lacks required columns: ", paste(setdiff(required_saved, names(saved)), collapse = ", "))
saved$date <- as.Date(as.character(saved$date))
saved$unit <- as.character(saved$unit)
for (nm in value_features) saved[[nm]] <- as.numeric(saved[[nm]])
saved_key <- paste(saved$unit, saved$date, sep = "|")
feature_key <- paste(features$unit, features$date, sep = "|")
if (anyDuplicated(saved_key) || anyDuplicated(feature_key)) stop("Duplicate keys in saved or reconstructed feature data.")
if (nrow(saved) != nrow(features) || !setequal(saved_key, feature_key)) stop("Saved feature table coverage differs from independently reconstructed features. Stopped before training.")
ix <- match(feature_key, saved_key)
feature_audit <- do.call(rbind, lapply(value_features, function(nm) {
  a <- features[[nm]]
  b <- saved[[nm]][ix]
  same <- if (anyNA(a) || anyNA(b)) all(is.na(a) == is.na(b)) else all(abs(a - b) < 1e-8)
  md <- if (anyNA(a) || anyNA(b)) NA_real_ else max(abs(a - b))
  data.frame(Feature = nm, Identical = same, Max_Absolute_Difference = md, Compared_Rows = length(a))
}))
write.csv(feature_audit, file.path(out_dir, "phase4_2_independent_feature_verification.csv"), row.names = FALSE)
cat("\nINDEPENDENT FEATURE VERIFICATION:\n")
print(feature_audit, row.names = FALSE)
if (!all(feature_audit$Identical)) stop("Saved features differ from independent reconstruction. No models were trained; inspect phase4_2_independent_feature_verification.csv.")
cat("FEATURE VERIFICATION PASSED.\n")

# 4. Load the previously audited hyperparameters
rf_best <- readRDS(rf_path)
xgb_best <- readRDS(xgb_path)
if (nrow(rf_best) != 1L || !all(c("mtry", "min_node_size") %in% names(rf_best))) stop("Invalid saved RF parameter file.")
if (nrow(xgb_best) != 1L || !all(c("max_depth", "eta", "nrounds") %in% names(xgb_best))) stop("Invalid saved XGBoost parameter file.")
rf_mtry <- as.integer(rf_best$mtry[1]); rf_min_node <- as.integer(rf_best$min_node_size[1])
xgb_depth <- as.integer(xgb_best$max_depth[1]); xgb_eta <- as.numeric(xgb_best$eta[1]); xgb_rounds <- as.integer(xgb_best$nrounds[1])
if (rf_mtry != 3L || rf_min_node != 10L) stop("RF settings differ from previously audited mtry=3/min.node.size=10.")
if (xgb_depth != 2L || abs(xgb_eta - 0.03) > 1e-12 || xgb_rounds != 300L) stop("XGBoost settings differ from previously audited max_depth=2/eta=0.03/nrounds=300.")
cat("Original RF/XGBoost configurations verified and reused.\n")

# 5. Forecast origins and target windows
origins <- as.Date(c("2023-12-01", "2024-06-01", "2024-12-01", "2025-06-01", "2025-12-01"))
windows <- lapply(origins, function(o) seq(o, by = "month", length.out = 4)[2:4])
origin_audit <- do.call(rbind, lapply(seq_along(origins), function(i) data.frame(
  Origin = origins[i], Training_End = origins[i],
  Forecast_Start = min(windows[[i]]), Forecast_End = max(windows[[i]]),
  Forecast_Months = 3L
)))
if (!all(unlist(windows) %in% hist$date)) stop("One or more historical forecast target months are unavailable.")
write.csv(origin_audit, file.path(out_dir, "phase4_2_forecast_origin_audit.csv"), row.names = FALSE)

# 6. Helpers
make_next_row <- function(y, dt, u) {
  n <- length(y)
  if (n < 12L) stop("Need at least 12 observations for recursive features.")
  data.frame(
    unit = factor(u, levels = units),
    year = as.integer(format(dt, "%Y")),
    month_number = as.integer(format(dt, "%m")),
    lag_1 = y[n], lag_3 = y[n - 2L], lag_12 = y[n - 11L],
    rolling_mean_3 = mean(y[(n - 2L):n]),
    rolling_mean_6 = mean(y[(n - 5L):n])
  )
}

metric_fun <- function(actual, predicted) {
  ok <- is.finite(actual) & is.finite(predicted)
  a <- actual[ok]; p <- predicted[ok]
  if (!length(a)) return(data.frame(N = 0L, MAE = NA_real_, RMSE = NA_real_, WAPE = NA_real_, Signed_Bias_Percent = NA_real_))
  e <- p - a; den <- sum(abs(a))
  data.frame(
    N = length(a), MAE = mean(abs(e)), RMSE = sqrt(mean(e^2)),
    WAPE = if (den > 0) 100 * sum(abs(e)) / den else NA_real_,
    Signed_Bias_Percent = if (den > 0) 100 * sum(e) / den else NA_real_
  )
}

group_metrics <- function(d, groups) {
  group_factors <- lapply(d[, groups, drop = FALSE], as.factor)
  group_id <- do.call(interaction, c(group_factors, list(drop = TRUE, lex.order = TRUE)))
  sp <- split(d, group_id)
  out <- lapply(sp, function(z) cbind(z[1, groups, drop = FALSE], metric_fun(z$Actual, z$Predicted)))
  ans <- do.call(rbind, out); rownames(ans) <- NULL; ans
}

add_naive_skill <- function(m, key_columns) {
  b <- m[m$Model == "Seasonal_Naive", c(key_columns, "MAE"), drop = FALSE]
  names(b)[ncol(b)] <- "Seasonal_Naive_MAE"
  if (length(key_columns) == 0L) {
    m$Seasonal_Naive_MAE <- b$Seasonal_Naive_MAE[1]
    z <- m
  } else {
    z <- merge(m, b, by = key_columns, all.x = TRUE, sort = FALSE)
  }
  z$Skill_vs_Seasonal_Naive_MAE_Percent <- 100 * (1 - z$MAE / z$Seasonal_Naive_MAE)
  z
}

make_xgb_new_matrix <- function(new_row, ref_cols) {
  xx <- stats::model.matrix(~ . - 1, data = new_row[, model_features, drop = FALSE])
  if (!setequal(colnames(xx), ref_cols)) stop("XGBoost prediction matrix columns differ from training columns.")
  xx[, ref_cols, drop = FALSE]
}

# 7. Run five historical fixed-origin folds
pred_list <- list(); pred_i <- 1L
warning_list <- list(); warning_i <- 1L
fold_list <- list()

for (oi in seq_along(origins)) {
  origin <- origins[oi]
  fdates <- windows[[oi]]
  cat("\n---------------------------------------------\n")
  cat("Origin:", as.character(origin), "Forecast:", as.character(min(fdates)), "to", as.character(max(fdates)), "\n")

  train <- features[features$date <= origin, ]
  if (!nrow(train) || max(train$date) > origin) stop("Invalid training cutoff at ", origin)
  rf_train <- train[, c(model_features, "total_cases")]
  rf_train$unit <- factor(as.character(rf_train$unit), levels = units)
  if (anyNA(rf_train)) stop("Missing RF training values at origin ", origin)

  set.seed(MASTER_SEED_PHASE42)
  rf_model <- ranger::ranger(
    total_cases ~ ., data = rf_train, num.trees = 500,
    mtry = rf_mtry, min.node.size = rf_min_node,
    importance = "permutation", respect.unordered.factors = "order",
    seed = MASTER_SEED_PHASE42
  )

  xtrain_data <- train[, model_features, drop = FALSE]
  xtrain_data$unit <- factor(as.character(xtrain_data$unit), levels = units)
  xtrain <- stats::model.matrix(~ . - 1, data = xtrain_data)
  dtrain <- xgboost::xgb.DMatrix(data = xtrain, label = train$total_cases)
  xgb_params <- list(
    objective = "reg:squarederror", eval_metric = "rmse",
    max_depth = xgb_depth, eta = xgb_eta,
    subsample = 0.8, colsample_bytree = 0.8,
    seed = MASTER_SEED_PHASE42
  )
  set.seed(MASTER_SEED_PHASE42)
  xgb_model <- xgboost::xgb.train(params = xgb_params, data = dtrain, nrounds = xgb_rounds, verbose = 0)
  cat("RF/XGBoost trained on", nrow(train), "supervised rows.\n")

  for (u in units) {
    uh <- hist[hist$unit == u & hist$date <= origin, ]
    uh <- uh[order(uh$date), ]
    y0 <- uh$total_cases
    actual_rows <- hist[hist$unit == u & hist$date %in% fdates, ]
    actual_rows <- actual_rows[match(fdates, actual_rows$date), ]
    if (nrow(actual_rows) != 3L || anyNA(actual_rows$total_cases)) stop("Missing actual forecast targets for ", u, " at ", origin)
    actual_future <- actual_rows$total_cases

    # SARIMA: one model fitted at origin, then forecast h=3.
    sarima_pred <- tryCatch({
      ts_y <- stats::ts(
        y0,
        start = c(as.integer(format(min(uh$date), "%Y")), as.integer(format(min(uh$date), "%m"))),
        frequency = 12
      )
      sm <- forecast::auto.arima(ts_y, seasonal = TRUE, stepwise = FALSE, approximation = FALSE)
      as.numeric(forecast::forecast(sm, h = 3)$mean)
    }, error = function(e) {
      warning_list[[warning_i]] <<- data.frame(Origin = origin, Unit = u, Model = "SARIMA", Issue_Type = "ERROR", Message = conditionMessage(e))
      warning_i <<- warning_i + 1L
      rep(NA_real_, 3L)
    })

    # Recursive RF and XGBoost: predictions, not future actuals, are appended.
    rf_hist <- y0; xgb_hist <- y0
    rf_pred <- numeric(3); xgb_pred <- numeric(3)
    for (h in 1:3) {
      rf_row <- make_next_row(rf_hist, fdates[h], u)
      rf_pred[h] <- as.numeric(predict(rf_model, data = rf_row)$predictions)
      rf_hist <- c(rf_hist, rf_pred[h])

      xgb_row <- make_next_row(xgb_hist, fdates[h], u)
      xnew <- make_xgb_new_matrix(xgb_row, colnames(xtrain))
      xgb_pred[h] <- as.numeric(predict(xgb_model, newdata = xgboost::xgb.DMatrix(data = xnew)))
      xgb_hist <- c(xgb_hist, xgb_pred[h])
    }

    # Fixed-origin seasonal naive: actual value from the same month one year earlier.
    naive_pred <- vapply(1:3, function(h) y0[length(y0) - 12L + h], numeric(1))

    pred_map <- list(SARIMA = sarima_pred, Random_Forest = rf_pred, XGBoost = xgb_pred, Seasonal_Naive = naive_pred)
    for (model_name in names(pred_map)) {
      for (h in 1:3) {
        pred_list[[pred_i]] <- data.frame(
          Origin = origin, Unit = u, Forecast_Date = fdates[h], Horizon = h,
          Model = model_name, Actual = actual_future[h], Predicted = pred_map[[model_name]][h]
        )
        pred_i <- pred_i + 1L
      }
    }
    cat("Completed:", u, "\n")
  }

  fold_list[[oi]] <- data.frame(
    Origin = origin, Training_Rows = nrow(train),
    Training_Start = min(train$date), Training_End = max(train$date),
    Forecast_Start = min(fdates), Forecast_End = max(fdates),
    Units = length(units), Forecasts_Per_Model = length(units) * 3L
  )
}

# 8. Assemble predictions and audit row counts
pred <- do.call(rbind, pred_list)
rownames(pred) <- NULL
pred$Origin <- as.Date(pred$Origin)
pred$Forecast_Date <- as.Date(pred$Forecast_Date)
expected_n <- length(origins) * length(units) * 3L * 4L
if (nrow(pred) != expected_n) stop("Expected ", expected_n, " prediction rows; found ", nrow(pred))
key_pred <- paste(pred$Origin, pred$Unit, pred$Forecast_Date, pred$Model, sep = "|")
if (anyDuplicated(key_pred)) stop("Duplicate forecast records detected.")

# 9. Metrics by overall, origin, horizon, unit, and origin-unit
overall <- add_naive_skill(group_metrics(pred, "Model"), character(0))
by_origin <- add_naive_skill(group_metrics(pred, c("Origin", "Model")), "Origin")
by_horizon <- add_naive_skill(group_metrics(pred, c("Horizon", "Model")), "Horizon")
by_unit <- add_naive_skill(group_metrics(pred, c("Unit", "Model")), "Unit")
by_origin_horizon <- add_naive_skill(group_metrics(pred, c("Origin", "Horizon", "Model")), c("Origin", "Horizon"))
by_origin_unit <- add_naive_skill(group_metrics(pred, c("Origin", "Unit", "Model")), c("Origin", "Unit"))

# 10. Exploratory paired test: block = origin x unit; response = 3-month mean absolute error
valid <- pred[is.finite(pred$Actual) & is.finite(pred$Predicted), ]
valid$Abs_Error <- abs(valid$Predicted - valid$Actual)
block <- aggregate(Abs_Error ~ Origin + Unit + Model, data = valid, FUN = mean)
block$Block <- paste(block$Origin, block$Unit, sep = "|")
wide <- reshape(block[, c("Block", "Model", "Abs_Error")], idvar = "Block", timevar = "Model", direction = "wide")
model_cols <- paste0("Abs_Error.", c("SARIMA", "Random_Forest", "XGBoost", "Seasonal_Naive"))
wide <- wide[complete.cases(wide[, model_cols, drop = FALSE]), ]
friedman_text <- c(
  "Exploratory Friedman test; block = forecast origin x police unit.",
  "Outcome = mean absolute error across the three forecast horizons.",
  "Repeated police units across origins may induce dependence; interpret cautiously.",
  ""
)
pairwise <- data.frame()
if (nrow(wide) >= 2L) {
  ft <- tryCatch(stats::friedman.test(as.matrix(wide[, model_cols, drop = FALSE])), error = function(e) NULL)
  if (!is.null(ft)) friedman_text <- c(friedman_text, capture.output(print(ft)))
  pairs <- utils::combn(c("SARIMA", "Random_Forest", "XGBoost", "Seasonal_Naive"), 2, simplify = FALSE)
  pairwise <- do.call(rbind, lapply(pairs, function(p) {
    a <- wide[[paste0("Abs_Error.", p[1])]]
    b <- wide[[paste0("Abs_Error.", p[2])]]
    wt <- tryCatch(stats::wilcox.test(a, b, paired = TRUE, exact = FALSE), error = function(e) NULL)
    data.frame(Model_1 = p[1], Model_2 = p[2], N_Paired_Blocks = length(a), P_Value = if (is.null(wt)) NA_real_ else wt$p.value)
  }))
  pairwise$P_Value_Holm <- p.adjust(pairwise$P_Value, method = "holm")
} else {
  friedman_text <- c(friedman_text, "Insufficient complete paired blocks for Friedman test.")
}

# 11. Save outputs only in the new Phase 4.2 directory
files <- list(
  predictions = file.path(out_dir, "phase4_2_historical_origin_predictions.csv"),
  overall = file.path(out_dir, "phase4_2_overall_metrics.csv"),
  origin = file.path(out_dir, "phase4_2_origin_metrics.csv"),
  horizon = file.path(out_dir, "phase4_2_horizon_metrics.csv"),
  unit = file.path(out_dir, "phase4_2_unit_metrics.csv"),
  origin_horizon = file.path(out_dir, "phase4_2_origin_horizon_metrics.csv"),
  origin_unit = file.path(out_dir, "phase4_2_origin_unit_metrics.csv"),
  folds = file.path(out_dir, "phase4_2_training_fold_audit.csv"),
  warnings = file.path(out_dir, "phase4_2_model_fit_warnings.csv"),
  friedman = file.path(out_dir, "phase4_2_friedman_test.txt"),
  pairwise = file.path(out_dir, "phase4_2_pairwise_wilcoxon_holm.csv")
)
write.csv(pred, files$predictions, row.names = FALSE)
write.csv(overall, files$overall, row.names = FALSE)
write.csv(by_origin, files$origin, row.names = FALSE)
write.csv(by_horizon, files$horizon, row.names = FALSE)
write.csv(by_unit, files$unit, row.names = FALSE)
write.csv(by_origin_horizon, files$origin_horizon, row.names = FALSE)
write.csv(by_origin_unit, files$origin_unit, row.names = FALSE)
write.csv(do.call(rbind, fold_list), files$folds, row.names = FALSE)
if (length(warning_list)) {
  warnings_df <- do.call(rbind, warning_list)
} else {
  warnings_df <- data.frame(Origin = as.Date(character()), Unit = character(), Model = character(), Issue_Type = character(), Message = character())
}
write.csv(warnings_df, files$warnings, row.names = FALSE)
writeLines(friedman_text, files$friedman)
write.csv(pairwise, files$pairwise, row.names = FALSE)

# 12. Final console summary
cat("\n================ PHASE 4.2 RESULTS ================\n")
cat("Prediction rows:", nrow(pred), "(expected", expected_n, ")\n")
cat("Forecast origins:", length(origins), "\n")
cat("Police units:", length(units), "\n")
cat("\nOVERALL METRICS (sorted by MAE):\n")
print(overall[order(overall$MAE), ], row.names = FALSE)
cat("\nMETRICS BY HORIZON:\n")
print(by_horizon[order(by_horizon$Horizon, by_horizon$MAE), ], row.names = FALSE)
cat("\nMETRICS BY ORIGIN:\n")
print(by_origin[order(by_origin$Origin, by_origin$MAE), ], row.names = FALSE)
cat("\nSARIMA fit errors:", nrow(warnings_df), "\n")
cat("\nOUTPUT DIRECTORY:\n", normalizePath(out_dir), "\n", sep = "")
cat("\nOUTPUT FILES:\n")
for (f in unlist(files)) cat(normalizePath(f, winslash = "/", mustWork = FALSE), "\n")
cat("\nPHASE 4.2 COMPLETED. Original data, scripts, and saved parameters were not modified.\n")
