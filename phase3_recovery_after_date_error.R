# ============================================================
# PHASE 3 RECOVERY — RESUME AFTER DATE-CLASS ERROR
#
# IMPORTANT:
# Run this in the SAME RStudio session where the original
# phase3_external_forecast.R stopped with the format()/trim error.
#
# It reuses the already-trained models and completed rolling
# SARIMA results. It does NOT repeat Track A or retrain models.
# ============================================================

required_objects <- c(
  "historical", "ext", "models", "future_dates", "units",
  "rf_fixed", "rf_fixed_levels", "xgb_fixed",
  "xgb_train_fixed", "xgb_fixed_matrix", "rolling", "out_dir"
)

missing_objects <- required_objects[
  !vapply(
    required_objects,
    exists,
    logical(1),
    envir = .GlobalEnv,
    inherits = FALSE
  )
]

if (length(missing_objects) > 0) {
  stop(
    "Required objects are missing from the current R session: ",
    paste(missing_objects, collapse = ", "),
    "\nDo not use this recovery script after restarting R. ",
    "Use the corrected full script instead."
  )
}

# Restore Date classes defensively.
historical$date <- as.Date(historical$date)
ext$date <- as.Date(ext$date)
rolling$date <- as.Date(rolling$date)
future_dates <- as.Date(future_dates)

# Corrected recursive feature builder.
# A for-loop scalar may lose its Date class; restore it explicitly.
make_row <- function(u, h, d) {
  d <- as.Date(d, origin = "1970-01-01")
  m <- length(h)
  stopifnot(m >= 12)

  data.frame(
    unit = u,
    year = as.integer(format(d, "%Y")),
    month_number = as.integer(format(d, "%m")),
    lag_1 = h[m],
    lag_3 = h[m - 2],
    lag_12 = h[m - 11],
    rolling_mean_3 = mean(tail(h, 3)),
    rolling_mean_6 = mean(tail(h, 6)),
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------
# 1. Resume Track B: recursive RF/XGBoost/Seasonal Naive
# ------------------------------------------------------------

recursive_rows <- list()
kk <- 1L

for (u in units) {
  cat("Recovering recursive ML forecast:", u, "\n")

  hu <- historical[historical$unit == u, , drop = FALSE]
  hu <- hu[order(hu$date), ]

  stopifnot(
    nrow(hu) == 90,
    max(hu$date) == as.Date("2026-06-01")
  )

  h_rf <- hu$total_cases
  h_xgb <- hu$total_cases
  h_naive <- hu$total_cases

  for (date_number in as.numeric(future_dates)) {
    d <- as.Date(date_number, origin = "1970-01-01")

    r_rf <- make_row(u, h_rf, d)
    r_rf$unit <- factor(r_rf$unit, levels = rf_fixed_levels)
    stopifnot(!anyNA(r_rf$unit))
    r_rf <- r_rf[, features, drop = FALSE]

    p_rf <- as.numeric(
      predict(rf_fixed, data = r_rf)$predictions
    )

    r_xgb <- make_row(u, h_xgb, d)
    r_xgb$unit <- factor(
      r_xgb$unit,
      levels = levels(xgb_train_fixed$unit)
    )
    stopifnot(!anyNA(r_xgb$unit))
    r_xgb <- r_xgb[, features, drop = FALSE]

    mx <- model.matrix(~ . - 1, data = r_xgb)
    stopifnot(identical(colnames(mx), colnames(xgb_fixed_matrix)))

    p_xgb <- as.numeric(
      predict(
        xgb_fixed,
        xgboost::xgb.DMatrix(data = mx)
      )
    )

    p_naive <- as.numeric(
      h_naive[length(h_naive) - 11]
    )

    recursive_rows[[kk]] <- data.frame(
      date = d,
      unit = u,
      Random_Forest = p_rf,
      XGBoost = p_xgb,
      Seasonal_Naive = p_naive,
      stringsAsFactors = FALSE
    )

    kk <- kk + 1L

    # Append predictions only; do not expose future actual values.
    h_rf <- c(h_rf, p_rf)
    h_xgb <- c(h_xgb, p_xgb)
    h_naive <- c(h_naive, p_naive)
  }
}

recursive_ml <- do.call(rbind, recursive_rows)
recursive_ml$date <- as.Date(recursive_ml$date)

stopifnot(
  nrow(recursive_ml) == 51,
  !anyNA(recursive_ml)
)

cat("RECURSIVE RF/XGBOOST/SEASONAL-NAIVE FORECASTS: PASSED\n")

# ------------------------------------------------------------
# 2. Track B: fixed-origin SARIMA through June 2026
# ------------------------------------------------------------

sarima_fixed_rows <- list()
kk <- 1L

for (u in units) {
  cat("Fixed-origin SARIMA:", u, "\n")

  hu <- historical[historical$unit == u, , drop = FALSE]
  hu <- hu[order(hu$date), ]

  full_ts <- ts(
    hu$total_cases,
    start = c(2019, 1),
    frequency = 12
  )

  fitted <- forecast::auto.arima(
    full_ts,
    seasonal = TRUE,
    stepwise = FALSE,
    approximation = FALSE
  )

  fc <- forecast::forecast(fitted, h = 3)

  sarima_fixed_rows[[kk]] <- data.frame(
    date = future_dates,
    unit = u,
    SARIMA = as.numeric(fc$mean),
    stringsAsFactors = FALSE
  )

  kk <- kk + 1L
}

sarima_fixed <- do.call(rbind, sarima_fixed_rows)
sarima_fixed$date <- as.Date(sarima_fixed$date)

stopifnot(nrow(sarima_fixed) == 51)

# ------------------------------------------------------------
# 3. Combine recursive predictions with SARIMA and actuals
# ------------------------------------------------------------

fixed <- merge(
  recursive_ml,
  sarima_fixed,
  by = c("date", "unit"),
  all = TRUE,
  sort = FALSE
)

actual_key <- paste(ext$unit, ext$date, sep = "|")
fixed_key <- paste(fixed$unit, fixed$date, sep = "|")
actual_match <- match(fixed_key, actual_key)

stopifnot(!anyNA(actual_match))

fixed$actual <- ext$total_cases[actual_match]
fixed <- fixed[, c("date", "unit", "actual", models)]
fixed <- fixed[order(fixed$date, fixed$unit), ]

# ------------------------------------------------------------
# 4. Corrected metric builder — fixes the second Date loop
# ------------------------------------------------------------

build_metrics <- function(dat, track) {
  out <- list()
  k <- 1L

  add_scope <- function(z, scope, unit_label, horizon_label) {
    base_mae <- unname(
      metric_values(z$actual, z$Seasonal_Naive)["MAE"]
    )

    for (model in models) {
      mv <- metric_values(z$actual, z[[model]])

      skill <- if (is.na(base_mae) || base_mae == 0) {
        NA_real_
      } else {
        100 * (1 - unname(mv["MAE"]) / base_mae)
      }

      out[[k]] <<- data.frame(
        Track = track,
        Scope = scope,
        Unit = unit_label,
        Horizon = horizon_label,
        Model = model,
        N = as.integer(mv["N"]),
        MAE = unname(mv["MAE"]),
        RMSE = unname(mv["RMSE"]),
        WAPE = unname(mv["WAPE"]),
        Mean_Signed_Error = unname(mv["Mean_Signed_Error"]),
        Skill_vs_Seasonal_Naive_MAE_Percent = skill,
        stringsAsFactors = FALSE
      )

      k <<- k + 1L
    }
  }

  add_scope(dat, "Overall", "ALL", "ALL")

  for (u in sort(unique(dat$unit))) {
    add_scope(
      dat[dat$unit == u, , drop = FALSE],
      "Unit",
      u,
      "ALL"
    )
  }

  # Do not iterate directly over Date scalars.
  date_values <- sort(unique(as.Date(dat$date)))

  for (date_number in as.numeric(date_values)) {
    d <- as.Date(date_number, origin = "1970-01-01")

    add_scope(
      dat[dat$date == d, , drop = FALSE],
      "Horizon",
      "ALL",
      format(d, "%Y-%m")
    )
  }

  do.call(rbind, out)
}

rolling_metrics <- build_metrics(
  rolling,
  "Rolling_One_Step"
)

fixed_metrics <- build_metrics(
  fixed,
  "Fixed_Origin_Recursive"
)

# ------------------------------------------------------------
# 5. Save outputs and verify
# ------------------------------------------------------------

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

write.csv(
  rolling,
  file.path(out_dir, "phase3_rolling_one_step_predictions.csv"),
  row.names = FALSE
)

write.csv(
  fixed,
  file.path(out_dir, "phase3_fixed_origin_recursive_predictions.csv"),
  row.names = FALSE
)

write.csv(
  rolling_metrics,
  file.path(out_dir, "phase3_rolling_one_step_metrics.csv"),
  row.names = FALSE
)

write.csv(
  fixed_metrics,
  file.path(out_dir, "phase3_fixed_origin_recursive_metrics.csv"),
  row.names = FALSE
)

stopifnot(
  nrow(rolling) == 51,
  nrow(fixed) == 51,
  sum(is.na(rolling)) == 0,
  sum(is.na(fixed)) == 0,
  all(is.finite(as.matrix(rolling[, models]))),
  all(is.finite(as.matrix(fixed[, models])))
)

cat("\n================ PHASE 3 RECOVERY RESULTS ================\n")

cat("\nROLLING ONE-STEP OVERALL METRICS\n")
print(
  rolling_metrics[rolling_metrics$Scope == "Overall",
    c("Model", "N", "MAE", "RMSE", "WAPE",
      "Skill_vs_Seasonal_Naive_MAE_Percent")],
  row.names = FALSE
)

cat("\nFIXED-ORIGIN RECURSIVE OVERALL METRICS\n")
print(
  fixed_metrics[fixed_metrics$Scope == "Overall",
    c("Model", "N", "MAE", "RMSE", "WAPE",
      "Skill_vs_Seasonal_Naive_MAE_Percent")],
  row.names = FALSE
)

cat("\nOUTPUT FILES\n")
print(list.files(out_dir, full.names = TRUE))

cat("\nPHASE 3 RECOVERY COMPLETED.\n")
cat("Track A and the trained ML models were reused from the existing R session.\n")
cat("Original source datasets and scripts were not modified.\n")
