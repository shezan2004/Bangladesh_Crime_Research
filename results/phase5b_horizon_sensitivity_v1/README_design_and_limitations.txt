PHASE 5B R35 V1 — HORIZON-STRATIFIED CLUSTER SENSITIVITY
NEW exploratory post-hoc analysis. NOT legacy Phase 5 reproduction.
Data: Phase 5B v2 risk scores, 306 rows, two fixed 2025 origins.
There are 17 police units x 3 horizons x 3 models x 2 origins.
Outcome: predicting the absolute error of each forecasting model
in units of crime cases, NOT direct crime-count forecasting error.
Bootstrap repetitions: 5000; seed: 20261209
Cluster: police unit, sampled with replacement.
Each 17-unit sample is shared across all origins/models/horizons.
Extended minus Baseline; negative error-score MAE/RMSE is favorable.
Pooled effect = mean of the two fixed origin-specific effects.
H1-minus-H2 MAE contrast compares estimator benefits by horizon.
95% interval = bootstrap percentile with quantile(type=7).
Exploratory MAE multiplicity family: 9 horizon MAE effects + 
3 H1-H2 MAE contrasts = 12 post-hoc comparisons.
Bonferroni per-comparison confidence level: 99.5833333%
Bonferroni CIs here do not correct for earlier exploratory
analyses or non-prespecified choice of these comparisons.
RMSE Bonferroni columns for display only, NOT part of MAE family.
Fraction negative = fraction of bootstrap replicates favoring
Extended for MAE/RMSE; NOT a p-value or posterior probability.
Unit-cluster bootstrap conditions on the two observed origins.
It does not estimate uncertainty over future time origins;
17 police regions may have spatial dependence; only two OOT origins.
No model retraining. Legacy Phase 5 and Phase 5B v2 unchanged.
Input score md5: 5bb3786c5b3239cb88b9f97987e8237b
R version: R version 4.6.1 (2026-06-24 ucrt)
