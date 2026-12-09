R42 Q3 2026 PREDICTION-ONLY REPRODUCIBILITY AUDIT
Created at: 2026-12-09 14:31:48.783473
This comparison is retrospective, not proof of prospective forecasts.
Archived Phase 3 fixed-origin CSV had an 'actual' column, but R's
read.csv(colClasses=...,'NULL',...) SKIPPED THE ACTUAL COLUMN.
Q3 realized outcome values were not imported or used by R42.
Only predictor/model forecast values were compared, 17 units x 3 months.
Four models include Seasonal_Naive as an optional provenance control.
R41 training source and data MD5s were rechecked before comparison.
Original fixed CSV MD5 must match frozen R38/R39/R40 hash.
Row pairing uses (Forecast_Date,Unit,Model) and exact horizon checks.
Pointwise differences are regenerated forecast minus saved forecast.
Strict diagnostic equivalence threshold is absolute difference <= 1e-8.
0.01-case threshold is an additional descriptive diagnostic only.
Model versions and stochastic computation may cause differences.
An exact numeric match does not certify model hyperparameter-selection
chronology or genuine forecast issuance before outcomes were known.
An inequality does not make the new R41 rebuild invalid by itself.
No Q3 actuals, reliability scores, MAE, RMSE or bootstrap used.
No model trained. No old file or folder modified.
All 204 predictions within 1e-8: TRUE
