PHASE 5B — NEW RECONSTRUCTION, VERSION 2 (DATE FIX)
Version 2 corrects Date-class loss when iterating over test origins.
Version 2 validates ISO origin keys and nonempty evaluation groups.
NOT original Phase 5; do NOT compare methods as if equivalent.
Input: E:/Ten Semester/IDS/Bangladesh_Crime_Research_Working/results/phase4_2_historical_origin_robustness/phase4_2_historical_origin_predictions.csv
Input MD5: 8b1a48ece1de646cd16dd2a71225c293
Created (system time): 2026-12-09 11:05:01.017474
R version: R version 4.6.1 (2026-06-24 ucrt)
Origins: 2023-12-01, 2024-06-01, 2024-12-01, 2025-06-01, 2025-12-01
Test origins: 2025-06-01, 2025-12-01
Models: SARIMA, Random_Forest, XGBoost
Rows scored: 306
Shrinkage k (predeclared): 2
TRAIN: earlier origins AND forecast targets strictly earlier than test origin.
BASELINE: model+unit past observed mean ABSOLUTE forecast error.
EXTENDED: (n_model_unit_horizon*historical_mean_error + 2*baseline)/(n+2).
For unseen unit: baseline falls back to model-level historical mean error.
Error targets are absolute case counts, not normalized by historical scale.
Models are not re-fitted. No bootstrap or significance tests were performed.
Top25_N: ceiling(0.25 * n) per model and test origin.
Ranking ties: score descending, then Unit ascending, then Horizon ascending.
Risk ratio: mean realized error in predicted top 25% / mean in bottom 25%.
Error capture: sum realized errors in predicted top 25% / sum all realized errors.
No LOO feature is used or claimed. This is a conservative historical-error benchmark.
Outputs: row_level_risk_scores, fold_metrics, paired_differences, temporal_audit.
WARNING: Only two out-of-time origins. The results do not establish broad superiority.
WARNING: Original Phase5 source, bootstrap and 612-row Step11 predictions remain missing.
