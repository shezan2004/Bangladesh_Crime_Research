# ============================================================
# PHASE 3 — BANGLADESH CRIME EXTERNAL FORECASTING
# July-September 2026 | Read-only original sources
# Track A: rolling one-step-ahead external evaluation
# Track B: fixed-origin recursive forecasting from June 2026
# New outputs only: results/phase3_external_2026Q3/
# ============================================================

project_dir <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working"
MASTER_SEED <- 123L
set.seed(MASTER_SEED)

out_dir <- file.path(project_dir, "results", "phase3_external_2026Q3")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

needed <- c("forecast", "ranger", "xgboost")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install required packages: ", paste(missing, collapse = ", "))

# 1. Load inputs
historical <- read.csv(file.path(project_dir, "crime_data_cleaned.csv"), stringsAsFactors = FALSE)
ml <- read.csv(file.path(project_dir, "crime_ml_features.csv"), stringsAsFactors = FALSE)
ext <- read.csv(file.path(project_dir, "working_data", "external_2026Q3_features.csv"), stringsAsFactors = FALSE)
ext_source <- read.csv(file.path(project_dir, "external_data", "July_September_2026_external_combined.csv"), stringsAsFactors = FALSE)

historical$date <- as.Date(historical$date)
ml$date <- as.Date(ml$date)
ext$date <- as.Date(ext$date)
ext_source$date <- as.Date(ext_source$month)
for (nm in c("total_cases")) {
  historical[[nm]] <- as.numeric(historical[[nm]])
  ml[[nm]] <- as.numeric(ml[[nm]])
  ext[[nm]] <- as.numeric(ext[[nm]])
  ext_source[[nm]] <- as.numeric(ext_source[[nm]])
}

features <- c("unit", "year", "month_number", "lag_1", "lag_3", "lag_12", "rolling_mean_3", "rolling_mean_6")
models <- c("SARIMA", "Random_Forest", "XGBoost", "Seasonal_Naive")
future_dates <- as.Date(c("2026-07-01", "2026-08-01", "2026-09-01"))
units <- sort(unique(historical$unit))

# 2. Strict integrity checks
stopifnot(
  nrow(historical) == 1530,
  nrow(ml) == 1326,
  nrow(ext) == 51,
  length(units) == 17,
  identical(units, sort(unique(ml$unit))),
  identical(units, sort(unique(ext$unit))),
  max(historical$date) == as.Date("2026-06-01"),
  min(ml$date) == as.Date("2020-01-01"),
  max(ml$date) == as.Date("2026-06-01"),
  identical(sort(unique(ext$date)), future_dates),
  all(table(ext$date) == 17),
  all(table(ext$unit) == 3),
  all(features %in% names(ml)),
  all(c("date", features, "total_cases") %in% names(ext)),
  sum(is.na(ext[, c(features, "total_cases")])) == 0
)

ext_key <- paste(ext$unit, ext$date, sep = "|")
src_key <- paste(ext_source$unit, ext_source$date, sep = "|")
src_match <- match(ext_key, src_key)
stopifnot(!anyNA(src_match), !anyDuplicated(ext_key), !anyDuplicated(src_key),
          all(ext$total_cases == ext_source$total_cases[src_match]))

cat("INPUT AUDIT PASSED: 1,530 historical; 1,326 ML; 51 external rows.\n")

# 3. Metric functions
metric_values <- function(actual, predicted) {
  actual <- as.numeric(actual); predicted <- as.numeric(predicted)
  ok <- is.finite(actual) & is.finite(predicted)
  actual <- actual[ok]; predicted <- predicted[ok]
  if (!length(actual)) return(c(N=0, MAE=NA, RMSE=NA, WAPE=NA, Mean_Signed_Error=NA))
  err <- predicted - actual
  den <- sum(abs(actual))
  c(N=length(actual), MAE=mean(abs(err)), RMSE=sqrt(mean(err^2)),
    WAPE=if (den == 0) NA_real_ else 100 * sum(abs(err))/den,
    Mean_Signed_Error=mean(err))
}

build_metrics <- function(dat, track) {
  out <- list(); k <- 1L
  add_scope <- function(z, scope, unit_label, horizon_label) {
    base_mae <- unname(metric_values(z$actual, z$Seasonal_Naive)["MAE"])
    for (model in models) {
      mv <- metric_values(z$actual, z[[model]])
      skill <- if (is.na(base_mae) || base_mae == 0) NA_real_ else 100 * (1 - unname(mv["MAE"])/base_mae)
      out[[k]] <<- data.frame(Track=track, Scope=scope, Unit=unit_label,
        Horizon=horizon_label, Model=model, N=as.integer(mv["N"]),
        MAE=unname(mv["MAE"]), RMSE=unname(mv["RMSE"]), WAPE=unname(mv["WAPE"]),
        Mean_Signed_Error=unname(mv["Mean_Signed_Error"]),
        Skill_vs_Seasonal_Naive_MAE_Percent=skill, stringsAsFactors=FALSE)
      k <<- k + 1L
    }
  }
  add_scope(dat, "Overall", "ALL", "ALL")
  for (u in sort(unique(dat$unit))) add_scope(dat[dat$unit == u, , drop=FALSE], "Unit", u, "ALL")
  for (d in sort(unique(dat$date))) add_scope(dat[dat$date == d, , drop=FALSE], "Horizon", "ALL", format(d, "%Y-%m"))
  do.call(rbind, out)
}

# 4. Original ML model training window: Jan 2020-Dec 2024
train_original <- ml[ml$date >= as.Date("2020-01-01") & ml$date <= as.Date("2024-12-01"), , drop=FALSE]
train_original <- train_original[order(train_original$date, train_original$unit), ]
stopifnot(nrow(train_original) == 1020)

# Random Forest — original selected parameters
rf_train <- train_original[, c(features, "total_cases"), drop=FALSE]
rf_train$unit <- factor(rf_train$unit)
rf_levels <- levels(rf_train$unit)
set.seed(MASTER_SEED)
rf_original <- ranger::ranger(
  total_cases ~ ., data=rf_train, num.trees=500, mtry=3,
  min.node.size=10, importance="permutation",
  respect.unordered.factors="order", seed=MASTER_SEED
)

# XGBoost — original selected parameters
xgb_train <- train_original[, features, drop=FALSE]
xgb_train$unit <- factor(xgb_train$unit)
xgb_train_matrix <- model.matrix(~ . - 1, data=xgb_train)
xgb_params <- list(objective="reg:squarederror", eval_metric="rmse",
  max_depth=2, eta=0.03, subsample=0.8, colsample_bytree=0.8,
  seed=MASTER_SEED)
set.seed(MASTER_SEED)
xgb_original <- xgboost::xgb.train(
  params=xgb_params,
  data=xgboost::xgb.DMatrix(data=xgb_train_matrix, label=train_original$total_cases),
  nrounds=300, verbose=0
)
cat("ORIGINAL-WINDOW RF AND XGBOOST TRAINING PASSED.\n")

# 5. Track A: rolling one-step RF/XGBoost using observed external lag features
ext_rf <- ext[, features, drop=FALSE]
ext_rf$unit <- factor(ext_rf$unit, levels=rf_levels)
stopifnot(!anyNA(ext_rf$unit))
rf_roll_pred <- predict(rf_original, data=ext_rf)$predictions

ext_xgb <- ext[, features, drop=FALSE]
ext_xgb$unit <- factor(ext_xgb$unit, levels=levels(xgb_train$unit))
ext_xgb_matrix <- model.matrix(~ . - 1, data=ext_xgb)
stopifnot(identical(colnames(ext_xgb_matrix), colnames(xgb_train_matrix)))
xgb_roll_pred <- predict(xgb_original, xgboost::xgb.DMatrix(data=ext_xgb_matrix))

# 6. Track A: rolling one-step SARIMA, matching original procedure
sarima_roll_rows <- list(); kk <- 1L
for (u in units) {
  cat("Rolling SARIMA:", u, "\n")
  hu <- historical[historical$unit == u, , drop=FALSE]
  hu <- hu[order(hu$date), ]
  tr <- hu[hu$date <= as.Date("2024-12-01"), , drop=FALSE]
  tr_ts <- ts(tr$total_cases, start=c(2019,1), frequency=12)
  selected <- forecast::auto.arima(tr_ts, seasonal=TRUE, stepwise=FALSE, approximation=FALSE)
  hist_values <- hu$total_cases  # observed history through June 2026
  eu <- ext[ext$unit == u, , drop=FALSE]
  eu <- eu[order(eu$date), ]
  pred <- numeric(nrow(eu))
  for (i in seq_len(nrow(eu))) {
    current_ts <- ts(hist_values, start=c(2019,1), frequency=12)
    updated <- forecast::Arima(current_ts, model=selected)
    pred[i] <- as.numeric(forecast::forecast(updated, h=1)$mean[1])
    hist_values <- c(hist_values, eu$total_cases[i]) # reveal actual after prediction
  }
  sarima_roll_rows[[kk]] <- data.frame(unit=u, date=eu$date, SARIMA=pred)
  kk <- kk + 1L
}
sarima_roll <- do.call(rbind, sarima_roll_rows)

rolling <- data.frame(date=ext$date, unit=ext$unit, actual=ext$total_cases,
  Random_Forest=as.numeric(rf_roll_pred), XGBoost=as.numeric(xgb_roll_pred),
  Seasonal_Naive=as.numeric(ext$lag_12), stringsAsFactors=FALSE)
key_roll <- paste(rolling$unit, rolling$date, sep="|")
key_sarima <- paste(sarima_roll$unit, sarima_roll$date, sep="|")
mi <- match(key_roll, key_sarima)
stopifnot(!anyNA(mi))
rolling$SARIMA <- sarima_roll$SARIMA[mi]
rolling <- rolling[, c("date", "unit", "actual", models)]
rolling <- rolling[order(rolling$date, rolling$unit), ]

# 7. Track B: refit RF/XGBoost through June 2026, same parameters
train_fixed <- ml[ml$date <= as.Date("2026-06-01"), , drop=FALSE]
train_fixed <- train_fixed[order(train_fixed$date, train_fixed$unit), ]
stopifnot(nrow(train_fixed) == 1326)

rf_train_fixed <- train_fixed[, c(features, "total_cases"), drop=FALSE]
rf_train_fixed$unit <- factor(rf_train_fixed$unit)
rf_fixed_levels <- levels(rf_train_fixed$unit)
set.seed(MASTER_SEED)
rf_fixed <- ranger::ranger(
  total_cases ~ ., data=rf_train_fixed, num.trees=500, mtry=3,
  min.node.size=10, importance="permutation",
  respect.unordered.factors="order", seed=MASTER_SEED
)

xgb_train_fixed <- train_fixed[, features, drop=FALSE]
xgb_train_fixed$unit <- factor(xgb_train_fixed$unit)
xgb_fixed_matrix <- model.matrix(~ . - 1, data=xgb_train_fixed)
set.seed(MASTER_SEED)
xgb_fixed <- xgboost::xgb.train(
  params=xgb_params,
  data=xgboost::xgb.DMatrix(data=xgb_fixed_matrix, label=train_fixed$total_cases),
  nrounds=300, verbose=0
)
cat("FIXED-ORIGIN RF AND XGBOOST TRAINING THROUGH JUNE 2026 PASSED.\n")

# Recursive feature builder. Only actuals through June 2026 and prior predictions enter.
make_row <- function(u, h, d) {
  m <- length(h)
  stopifnot(m >= 12)
  data.frame(
    unit=u,
    year=as.integer(format(d, "%Y")),
    month_number=as.integer(format(d, "%m")),
    lag_1=h[m], lag_3=h[m-2], lag_12=h[m-11],
    rolling_mean_3=mean(tail(h, 3)),
    rolling_mean_6=mean(tail(h, 6)),
    stringsAsFactors=FALSE
  )
}

# 8. Track B: recursive RF/XGBoost/seasonal naive
recursive_rows <- list(); kk <- 1L
for (u in units) {
  cat("Recursive ML forecast:", u, "\n")
  hu <- historical[historical$unit == u, , drop=FALSE]
  hu <- hu[order(hu$date), ]
  h_rf <- hu$total_cases
  h_xgb <- hu$total_cases
  h_naive <- hu$total_cases

  for (d in future_dates) {
    r_rf <- make_row(u, h_rf, d)
    r_rf$unit <- factor(r_rf$unit, levels=rf_fixed_levels)
    stopifnot(!anyNA(r_rf$unit))
    r_rf <- r_rf[, features, drop=FALSE]
    p_rf <- as.numeric(predict(rf_fixed, data=r_rf)$predictions)

    r_xgb <- make_row(u, h_xgb, d)
    r_xgb$unit <- factor(r_xgb$unit, levels=levels(xgb_train_fixed$unit))
    stopifnot(!anyNA(r_xgb$unit))
    r_xgb <- r_xgb[, features, drop=FALSE]
    mx <- model.matrix(~ . - 1, data=r_xgb)
    stopifnot(identical(colnames(mx), colnames(xgb_fixed_matrix)))
    p_xgb <- as.numeric(predict(xgb_fixed, xgboost::xgb.DMatrix(data=mx)))

    p_naive <- as.numeric(h_naive[length(h_naive)-11])

    recursive_rows[[kk]] <- data.frame(
      date=d, unit=u, Random_Forest=p_rf,
      XGBoost=p_xgb, Seasonal_Naive=p_naive
    )
    kk <- kk + 1L

    # Critical: append predictions, not future actual values.
    h_rf <- c(h_rf, p_rf)
    h_xgb <- c(h_xgb, p_xgb)
    h_naive <- c(h_naive, p_naive)
  }
}
recursive_ml <- do.call(rbind, recursive_rows)

# 9. Track B: fixed-origin SARIMA refit through June 2026, same auto.arima settings
sarima_fixed_rows <- list(); kk <- 1L
for (u in units) {
  cat("Fixed-origin SARIMA:", u, "\n")
  hu <- historical[historical$unit == u, , drop=FALSE]
  hu <- hu[order(hu$date), ]
  full_ts <- ts(hu$total_cases, start=c(2019,1), frequency=12)
  fitted <- forecast::auto.arima(full_ts, seasonal=TRUE, stepwise=FALSE, approximation=FALSE)
  fc <- forecast::forecast(fitted, h=3)
  sarima_fixed_rows[[kk]] <- data.frame(date=future_dates, unit=u, SARIMA=as.numeric(fc$mean))
  kk <- kk + 1L
}
sarima_fixed <- do.call(rbind, sarima_fixed_rows)

fixed <- merge(recursive_ml, sarima_fixed, by=c("date", "unit"), all=TRUE, sort=FALSE)
actual_key <- paste(ext$unit, ext$date, sep="|")
fixed_key <- paste(fixed$unit, fixed$date, sep="|")
actual_match <- match(fixed_key, actual_key)
stopifnot(!anyNA(actual_match))
fixed$actual <- ext$total_cases[actual_match]
fixed <- fixed[, c("date", "unit", "actual", models)]
fixed <- fixed[order(fixed$date, fixed$unit), ]

# 10. Metrics and saved outputs
rolling_metrics <- build_metrics(rolling, "Rolling_One_Step")
fixed_metrics <- build_metrics(fixed, "Fixed_Origin_Recursive")

write.csv(rolling, file.path(out_dir, "phase3_rolling_one_step_predictions.csv"), row.names=FALSE)
write.csv(fixed, file.path(out_dir, "phase3_fixed_origin_recursive_predictions.csv"), row.names=FALSE)
write.csv(rolling_metrics, file.path(out_dir, "phase3_rolling_one_step_metrics.csv"), row.names=FALSE)
write.csv(fixed_metrics, file.path(out_dir, "phase3_fixed_origin_recursive_metrics.csv"), row.names=FALSE)

# 11. Final assertions
stopifnot(
  nrow(rolling) == 51,
  nrow(fixed) == 51,
  sum(is.na(rolling)) == 0,
  sum(is.na(fixed)) == 0,
  all(is.finite(as.matrix(rolling[, models]))),
  all(is.finite(as.matrix(fixed[, models])))
)

cat("\n================ PHASE 3 RESULTS ================\n")
cat("Rolling predictions:", nrow(rolling), "\n")
cat("Fixed-origin predictions:", nrow(fixed), "\n")
cat("Units:", length(units), "\n")
cat("Forecast months:", length(future_dates), "\n")

cat("\nROLLING ONE-STEP OVERALL METRICS\n")
print(rolling_metrics[rolling_metrics$Scope == "Overall",
  c("Model", "N", "MAE", "RMSE", "WAPE", "Skill_vs_Seasonal_Naive_MAE_Percent")],
  row.names=FALSE)

cat("\nFIXED-ORIGIN RECURSIVE OVERALL METRICS\n")
print(fixed_metrics[fixed_metrics$Scope == "Overall",
  c("Model", "N", "MAE", "RMSE", "WAPE", "Skill_vs_Seasonal_Naive_MAE_Percent")],
  row.names=FALSE)

cat("\nNEW OUTPUT FILES\n")
print(list.files(out_dir, full.names=TRUE))
cat("\nPHASE 3 COMPLETED.\n")
cat("Original historical dataset unchanged.\n")
cat("Original external dataset unchanged.\n")
cat("Original June 2026 results unchanged.\n")
cat("Original R scripts unchanged.\n")
