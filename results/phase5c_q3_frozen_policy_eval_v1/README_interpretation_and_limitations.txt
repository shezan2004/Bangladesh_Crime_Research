PHASE 5C R43 V1 -- RETROSPECTIVE Q3 2026 ERROR-RISK POLICY EVALUATION
NOT an original pre-outcome issued forecast; NOT prospective validation.
Source models: new clean-session R41 v3 fitted using input labels <= June 2026.
Numerical reproduction vs archived Phase 3 forecast panel: R42 204/204.
Frozen horizon gate: H1 Extended; H2/H3 Baseline, shrinkage k=2.
The horizon policy was devised after seeing earlier 2025 results.
July-September 2026 is ONE target window, not 3 independent origins.
Q3 target outcomes entered only AFTER all Q3 risk estimates were computed.
Risk training: Phase 4.2 historical error labels, completed by March 2026.
Base=historical model+unit mean absolute forecast error; fallback model mean.
Extended=(n_uh*mean_uh+2*Baseline)/(n_uh+2).
Outcome=absolute error of the fixed crime-count forecast, in crime cases.
MAE/RMSE are losses predicting error magnitudes, NOT crime-count forecast MAE/RMSE.
Primary comparison=Frozen minus Baseline in overall 51 rows per model.
Secondary=Always Extended, horizon-wise and ranking/capture diagnostics.
Top25 selection within each reported scope; n=51=>13, n=17=>5.
Ranking tie break: descending risk, then Unit ascending, then Horizon ascending.
For H2/H3 the frozen and Baseline policies are identical by definition.
No parameter tuning on Q3; no inferential or bootstrap significance claims.
Earlier Phase 3 work may have inspected Q3 performance; this is not a
fully untouched performance dataset across the entire research project.
Only one origin, potentially dependent police units, no spatial correction.
Phase 4.2 historical forecast provenance and June data release timing
have not been independently proven contemporaneous with forecast issuance.
Preexisting original Phase 3/4/5/5B/5C files are never overwritten.
Run time: 2026-12-09 14:36:02.842062
R version: R version 4.6.1 (2026-06-24 ucrt)
