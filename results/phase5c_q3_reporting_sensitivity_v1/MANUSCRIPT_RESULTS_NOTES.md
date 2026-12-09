# Phase 5C — Q3 2026 Retrospective Reliability Policy Evaluation

## Evidence classification
- One fixed-origin retrospective external window (June-end 2026 information; July–September outcomes).
- 17 police units, three horizons and three forecasting models (153 model-specific risk predictions).
- Underlying forecasts were reproduced exactly in R41/R42 (204 including Seasonal Naive).
- Historical reliability labels complete through March 2026; Q3 outcomes joined after risk scores locked in R43.
- This is **not prospective, originally pre-outcome issued, or multi-origin independent validation**.
- Q3 performance was already examined in an earlier Phase 3 workflow; the Q3 window is not globally untouched.

## Method
- Baseline: past model+police-unit mean absolute forecasting error.
- Always-Extended: unit+horizon historical error shrunk toward baseline, fixed k=2.
- Frozen Horizon-Aware: Extended at H1; Baseline at H2/H3.
- Outcome: realized absolute crime-count forecasting error. MAE/RMSE in the report evaluate prediction of this **error magnitude**, not the accuracy of the original crime forecasts.
- Negative paired MAE/RMSE difference favors the first-named policy.

## Descriptive results
- See `table_policy_mae_rmse_bias.csv`, `table_policy_paired_differences.csv`, and `table_horizon_effects.csv`.
- H2/H3 Frozen-vs-Baseline differences are exactly zero by policy definition, not newly demonstrated performance gains.
- Conditional 17-unit-cluster sensitivity: `table_exploratory_unit_cluster_ci.csv`.
- Percentile intervals are exploratory; there are only 17 units, possibly spatially dependent, and exactly one test origin.
- No across-origin variance can be assessed; no claim of formal statistical significance or temporal generalization.
- Policy was created after reviewing 2025 horizon effects. No additional parameter tuning on Q3 was done.
- Earlier historical forecasting prediction provenance and June official data release timing are not documented as contemporaneous issuance.

## Audit
- R43 metric reproduction maximum discrepancy: 5.96855898038e-13
- R43 leave-one-unit-out reproduction maximum discrepancy: 7.46069872548e-14
- Police-unit bootstrap iterations: 5000; shared resamples across models/policies; seed 20261209.
- All original R43 and earlier project files were read-only.
- R version: R version 4.6.1 (2026-06-24 ucrt)

