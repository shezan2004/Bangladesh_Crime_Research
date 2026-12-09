PHASE 5B — NEW PAIRED POLICE-UNIT-CLUSTER BOOTSTRAP SENSITIVITY (R33 v1)
THIS IS NOT THE LEGACY PHASE 5 BOOTSTRAP AND CANNOT REPRODUCE IT.
Input folder: E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working/results/phase5b_reconstruction_v2
Source R version: R version 4.6.1 (2026-06-24 ucrt)
Created system time: 2026-12-09 11:08:36.270325
Input CSV md5: 5bb3786c5b3239cb88b9f97987e8237b
Bootstrap seed: 20261209
Bootstrap replicates: 5000
Cluster = police unit; 17 units are sampled with replacement.
All three horizons for a sampled unit are retained together.
Within each replicate, the same unit draw is applied to all models and
both test origins. Baseline and Extended remain row-wise paired.
Every test-origin/model group contains 51 rows per replicate.
The two-origin summary averages the two origin-specific differences.
This average is exploratory because there are just two OOT origins.
Metrics EXACTLY reproduce R32 v2 point formulas before resampling.
Metrics: MAE, RMSE, Spearman, Top25/Bottom25 error ratio,
and Top25 error capture. Higher Spearman, ratio, capture is better;
lower MAE and RMSE is better.
Top25 size = ceiling(0.25*n); stable tie break = Unit then Horizon.
95% percentile CI uses quantile(type=7, probs=c(0.025,0.975)).
Probability_Improvement = empirical fraction of valid bootstrap
effects strictly in the favorable direction (ties count as no improvement).
It is neither a statistical p-value nor a posterior probability.
Nonfinite metric replicates are counted; more than 5% triggers an abort.
Forecasting model provenance and legacy Phase 5/LOO generation are
NOT verified by this secondary analysis.
Only 17 possibly dependent police-unit clusters are available.
No multiple-comparison correction: avoid strong significance claims.
This is an exploratory cluster-based sensitivity analysis.
Old Phase 4.2, old Phase 5 and Phase 5B v2 files remain untouched.
No forecasting models were trained in R33.
