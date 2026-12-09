# ============================================================================
# R36 — PHASE 5B HORIZON-SPECIFIC BIAS / CALIBRATION DIAGNOSTIC
# READ ONLY. No model fitting, resampling, bootstrap, file writing or overwriting.
#
# Research question: What accompanies the 1-month improvement and the
# 2-month deterioration? The script compares realized ABSOLUTE forecasting
# errors with the Baseline/Extended predicted errors across models, origins,
# horizons and police units.
#
# CAUTION: Descriptive checks only. Bias is NOT sufficient to establish
# calibration or a causal mechanism. There are only two test origins.
# The original legacy Phase 5 is NOT being reproduced.
# ============================================================================

local({
  root <- "E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working/results"
  score_file <- file.path(root, "phase5b_reconstruction_v2",
                          "phase5b_row_level_risk_scores.csv")
  r35_file <- file.path(root, "phase5b_horizon_sensitivity_v1",
                        "phase5b_horizon_mae_bootstrap.csv")
  if (!file.exists(score_file) || !file.exists(r35_file)) {
    stop("Missing Phase 5B score or R35 result CSV. Nothing changed.")
  }

  d <- read.csv(score_file, check.names = FALSE,
                stringsAsFactors = FALSE)
  r35 <- read.csv(r35_file, check.names = FALSE,
                  stringsAsFactors = FALSE)

  required <- c("Test_Origin", "Model", "Unit", "Horizon", "Forecast_Date",
                "Actual_Error", "Baseline_Risk", "Extended_Risk",
                "Max_Training_Origin", "Max_Training_Forecast_Date")
  if (length(setdiff(required, names(d))) > 0L) {
    stop("Missing required Phase 5B score columns: ",
         paste(setdiff(required, names(d)), collapse = ", "))
  }
  if (!all(c("Model", "Horizon", "Point_Difference") %in% names(r35))) {
    stop("Missing required R35 summary columns")
  }

  d$Test_Origin <- as.character(d$Test_Origin)
  d$Model <- as.character(d$Model)
  d$Unit <- as.character(d$Unit)
  d$Horizon <- as.integer(d$Horizon)
  for (nm in c("Actual_Error", "Baseline_Risk", "Extended_Risk")) {
    d[[nm]] <- as.numeric(d[[nm]])
  }

  origins <- c("2025-06-01", "2025-12-01")
  models <- c("SARIMA", "Random_Forest", "XGBoost")
  horizons <- 1:3
  units <- sort(unique(d$Unit))
  if (nrow(d) != 306L || length(units) != 17L ||
      !setequal(unique(d$Model), models) ||
      !setequal(unique(d$Test_Origin), origins) ||
      !identical(sort(unique(d$Horizon)), horizons)) {
    stop("Unexpected score dimensions, origins, models or horizons")
  }
  if (anyNA(d[, required]) ||
      any(!is.finite(as.matrix(d[, c("Actual_Error", "Baseline_Risk",
                                     "Extended_Risk")]))) ||
      any(d$Actual_Error < 0) || any(d$Baseline_Risk < 0) ||
      any(d$Extended_Risk < 0)) {
    stop("Missing, nonfinite or negative score data")
  }
  if (anyNA(as.Date(d$Test_Origin)) ||
      anyNA(as.Date(d$Forecast_Date)) ||
      anyNA(as.Date(d$Max_Training_Forecast_Date)) ||
      anyNA(as.Date(d$Max_Training_Origin)) ||
      any(as.Date(d$Max_Training_Origin) >= as.Date(d$Test_Origin)) ||
      any(as.Date(d$Max_Training_Forecast_Date) >= as.Date(d$Test_Origin))) {
    stop("Date parsing or chronological training validity check FAILED")
  }

  month_number <- function(x) {
    as.integer(format(as.Date(x), "%Y")) * 12L +
      as.integer(format(as.Date(x), "%m"))
  }
  if (any(month_number(d$Forecast_Date) -
          month_number(d$Test_Origin) != d$Horizon)) {
    stop("Forecast horizon / date mismatch")
  }
  if (anyDuplicated(d[c("Test_Origin", "Model", "Unit", "Horizon")])) {
    stop("Duplicate origin/model/unit/horizon keys")
  }
  if (any(table(d$Test_Origin, d$Model, d$Horizon) != 17L)) {
    stop("Each origin/model/horizon must have exactly 17 police units")
  }

  cat("\n======================================================\n")
  cat("R36 — HORIZON-SPECIFIC BIAS/CALIBRATION DIAGNOSTIC\n")
  cat("READ ONLY: existing Phase 5B v2 and R35 results\n")
  cat("======================================================\n")
  cat("INPUT VALIDATION: PASS; 306 rows; 17 units; 2 origins; 3 horizons\n")

  make_row <- function(z, origin, model, h) {
    actual <- z$Actual_Error
    b <- z$Baseline_Risk
    e <- z$Extended_Risk
    abs_b <- abs(actual - b)
    abs_e <- abs(actual - e)
    unit_gain <- abs_e - abs_b

    data.frame(
      Test_Origin = origin,
      Model = model,
      Horizon = h,
      N_Units = nrow(z),
      Mean_Realized_Abs_Forecast_Error = mean(actual),
      Mean_Baseline_Risk = mean(b),
      Mean_Extended_Risk = mean(e),
      Baseline_Mean_Prediction_Bias = mean(b - actual),
      Extended_Mean_Prediction_Bias = mean(e - actual),
      Baseline_MAE = mean(abs_b),
      Extended_MAE = mean(abs_e),
      MAE_Difference = mean(unit_gain),
      Baseline_RMSE = sqrt(mean((actual - b)^2)),
      Extended_RMSE = sqrt(mean((actual - e)^2)),
      RMSE_Difference = sqrt(mean((actual - e)^2)) -
        sqrt(mean((actual - b)^2)),
      Baseline_Underestimates_N = sum(b < actual),
      Extended_Underestimates_N = sum(e < actual),
      Units_Improved = sum(unit_gain < 0),
      Units_Worsened = sum(unit_gain > 0),
      Units_Tied = sum(unit_gain == 0),
      stringsAsFactors = FALSE
    )
  }

  records <- list()
  for (origin in origins) {
    for (model in models) {
      for (h in horizons) {
        z <- d[d$Test_Origin == origin &
                 d$Model == model & d$Horizon == h, , drop = FALSE]
        if (nrow(z) != 17L) stop("Empty or incomplete group")
        records[[length(records) + 1L]] <- make_row(z, origin, model, h)
      }
    }
  }
  tab <- do.call(rbind, records)
  rownames(tab) <- NULL

  cat("\n===== R36.1 — ERROR-RISK CALIBRATION AND BIAS BY ORIGIN/HORIZON =====\n")
  print(tab[, c(
    "Test_Origin", "Model", "Horizon",
    "Mean_Realized_Abs_Forecast_Error", "Mean_Baseline_Risk",
    "Mean_Extended_Risk", "Baseline_Mean_Prediction_Bias",
    "Extended_Mean_Prediction_Bias", "MAE_Difference",
    "Units_Improved", "Units_Worsened"
  )], row.names = FALSE, digits = 6)

  pooled_records <- list()
  for (model in models) {
    for (h in horizons) {
      z <- tab[tab$Model == model & tab$Horizon == h, , drop = FALSE]
      if (nrow(z) != 2L) stop("Missing pooled origins")
      pooled_records[[length(pooled_records) + 1L]] <- data.frame(
        Model = model,
        Horizon = h,
        Mean_Realized_Error = mean(z$Mean_Realized_Abs_Forecast_Error),
        Mean_Baseline_Risk = mean(z$Mean_Baseline_Risk),
        Mean_Extended_Risk = mean(z$Mean_Extended_Risk),
        Mean_Baseline_Bias = mean(z$Baseline_Mean_Prediction_Bias),
        Mean_Extended_Bias = mean(z$Extended_Mean_Prediction_Bias),
        MAE_Difference = mean(z$MAE_Difference),
        Units_Improved_Of_34 = sum(z$Units_Improved),
        Units_Worsened_Of_34 = sum(z$Units_Worsened),
        stringsAsFactors = FALSE
      )
    }
  }
  pooled <- do.call(rbind, pooled_records)
  rownames(pooled) <- NULL

  cat("\n===== R36.2 — TWO-ORIGIN MEAN BIAS / HORIZON EFFECT =====\n")
  print(pooled, row.names = FALSE, digits = 6)

  cat("\n===== R36.3 — RECONCILIATION WITH SAVED R35 HORIZON MAE =====\n")
  errors <- numeric(nrow(pooled))
  for (i in seq_len(nrow(pooled))) {
    index <- which(r35$Model == pooled$Model[i] &
                     as.integer(r35$Horizon) == pooled$Horizon[i])
    if (length(index) != 1L) stop("No unique R35 match")
    errors[i] <- abs(as.numeric(r35$Point_Difference[index]) -
                       pooled$MAE_Difference[i])
  }
  cat("Max absolute discrepancy: ",
      format(max(errors), digits = 12), "\n", sep = "")
  if (any(errors > 1e-8)) stop("R35 MAE reconciliation FAILED")
  cat("R35 HORIZON MAE RECONCILIATION: PASS\n")

  cat("\n===== R36.4 — HORIZON 2: UNDER/OVER-PREDICTION DIAGNOSTIC =====\n")
  h2 <- tab[tab$Horizon == 2L, c(
    "Test_Origin", "Model", "Baseline_Mean_Prediction_Bias",
    "Extended_Mean_Prediction_Bias", "Baseline_Underestimates_N",
    "Extended_Underestimates_N", "MAE_Difference"
  ), drop = FALSE]
  print(h2, row.names = FALSE, digits = 6)

  cat("\nINTERPRETATION:\n")
  cat("- Prediction bias = mean(predicted absolute error - realized absolute error).\n")
  cat("- Positive bias means average OVER-estimation of forecasting error.\n")
  cat("- Negative bias means average UNDER-estimation of forecasting error.\n")
  cat("- MAE_Difference < 0 favors Extended; > 0 favors Baseline.\n")
  cat("- Smaller bias alone does NOT guarantee smaller MAE or calibration.\n")
  cat("- Unit counts describe 17 police units per origin and horizon.\n")
  cat("- These are exploratory diagnostics, not statistical or causal tests.\n")
  cat("- Only two origins; no future-generalization claims.\n")
  cat("\nR36 COMPLETE. NO MODEL TRAINING, BOOTSTRAP, OR FILE WRITING.\n")
})
