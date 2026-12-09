PHASE 5C -- R41 CLEAN-ROOM Q3 2026 FIXED-ORIGIN REGENERATION
THIS IS RETROSPECTIVE. NOT VALIDATED AS A PROSPECTIVE FORECAST.
R generation system timestamp: 2026-12-09 14:12:56.841793
Information cutoff MONTH LABEL: June 2026 (2026-06-01).
This label is not a proof of when June totals were publicly released.
No July, August, or September actuals or external feature files are read.
Only crime_data_cleaned.csv, crime_ml_features.csv and primary source
are read; the primary source is PARSED FOR SAFE STATIC CONFIG ONLY, NEVER RUN.
Original source/data hashes must match R39/R40 values.
Config AST permits only literal values and the verified MASTER_SEED binding.
RF and XGBoost are fit from scratch with fixed June 2026 cutoff.
SARIMA models are fit from scratch for the 17 units.
August and September RF/XGBoost inputs recursively use previous
predictions from the SAME model and not observed Q3 totals.
Forecasts are generated prior to any join with observed Q3 outcomes.
No evaluation statistics or model selection is performed here.
MASTER_SEED: 123
XGBoost params: objective=reg:squarederror; eval_metric=rmse; max_depth=2; eta=0.03; subsample=0.8; colsample_bytree=0.8; seed=123
Model hyperparameters were taken from existing generator source,
not tuned against July-September 2026 performance in this step.
This does NOT establish that the original hyperparameters were
selected without examining later results in the broader project.
Existing Phase 3 fixed-origin CSVs may be compared in a LATER
prediction-only audit; they were never consulted during fitting.
R41 does not modify any pre-existing file or result folder.
