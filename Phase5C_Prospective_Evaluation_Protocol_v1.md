# Phase 5C — Frozen Prospectively Evaluated Horizon-Aware Reliability Policy (v1)

**Project:** A Reliability-Aware Framework for Regional Crime Forecasting in Bangladesh  
**Protocol creation:** December 9, 2026  
**Status:** Frozen *after* exploration of the June/December 2025 outcomes; **not a preregistration of the historical analysis**. These outcomes cannot serve as independent confirmatory tests of this policy.

## 1. Research question and estimand

Evaluate whether a fixed, horizon-aware historical-error-risk policy improves **prediction of the absolute forecast error**, measured in crime-case units, relative to the Phase 5B historical-error Baseline on genuinely unused future forecast origins. This is *not* evaluation of how much the underlying SARIMA, Random Forest, or XGBoost crime-count forecasts improve. The underlying forecasts remain fixed.

Primary unit of analysis: a forecasting-model × forecast-origin × police-unit × horizon record. Models: SARIMA, Random Forest and XGBoost. Police units: 17. Horizons: 1, 2 and 3 months.

## 2. Fixed candidate estimators

At test origin **t**, use **only** archived forecasting predictions for earlier origins **o < t** for which their target month **Forecast_Date < t**, so their realized errors were already observable before t. For each forecasting model **m**, define historical realized absolute error:

`error_i = abs(predicted_crime_cases_i - observed_crime_cases_i)`

- **Baseline** `B(m,u,t)` = mean past observed absolute error for that model **m** and unit **u**; if a unit has no available past labels, use the global model-level historical mean.
- **Always-Extended** `E(m,u,h,t)` = `(n_uh * mean_error_uh + 2 * B(m,u,t)) / (n_uh + 2)`, with fixed shrinkage **k = 2**; if no unit–horizon history, it falls back to Baseline.
- **Horizon-Aware policy (the prospective candidate)**: use Always-Extended for **horizon 1**, and Baseline for **horizons 2 and 3**.

The H1-only gate was chosen based on already-inspected R32–R36 results. It is a hypothesis-generating rule; **do not tune its gate, k, or model-specific exceptions against the 2025 test outcomes.**

## 3. Test independence and prospective chronology

The historical analysis used held-out forecast origins **2025-06-01** and **2025-12-01**, with evaluated forecast target months extending through **2026-03-01**. To maximize independence, a new test panel must have:

1. Forecast **origin later than 2025-12-01**.
2. **Every** evaluated forecast target month strictly later than **2026-03-01**, so target outcomes are not reused from the previous test (this stringent design is intentional).
3. Complete archived ex ante forecast predictions **and observed actuals** for three models × 17 units × 3 horizons at each accepted origin, with stable unique keys and aligned observed targets.
4. Evidence that each forecast was generated using data available no later than its stated forecast origin. A CSV carrying an origin column alone **does not prove** this.
5. Zero access to outcomes for the new test origin when deciding candidate estimator parameters or feature-selection rules.

No eligible new panel has yet been confirmed; run **R37** to inventory stored data. If no eligible panel exists, **stop before making independent-validation claims**. Future dated actuals without archived ex ante forecasts are insufficient.

## 4. Outcomes and comparisons

**Primary:** MAE between *predicted absolute forecasting error* and *realized absolute forecasting error*: compare Horizon-Aware vs Baseline, within model and test origin. Report signed difference `MAE(Horizon-Aware) − MAE(Baseline)` (negative is favorable).

**Secondary:** corresponding RMSE difference, Spearman risk-ranking correlation, and Top-25%-of-predicted-risk realized-error capture. Top-25% uses `ceiling(0.25*n)` with deterministic tie break (unit then horizon); state whether evaluated within one horizon or across all horizons. Risk ratios are exploratory because bottom-quartile means can approach zero.

**Ablation, using the exact same untouched panel:** Baseline vs Always-Extended vs Horizon-Aware. The test selection does not depend on performance. Also report each horizon separately and each forecast origin separately; do not suppress unfavorable origins.

## 5. Uncertainty and decision logic

- Preserve the *paired* rows when computing estimator differences.
- If more than one future origin becomes available, show each origin separately and calculate the fixed unweighted across-origin mean, with no cherry-picking.
- A 17-police-unit cluster bootstrap (resampling the entire unit with its horizons, using a shared draw across methods) can be used as exploratory sensitivity **conditional on observed origins**, not as proof of generalization across unseen periods.
- Spatial dependence, only 17 clusters, small time-origin counts and multiple comparisons must be disclosed. No blanket “statistically significant” or “generalizes to Bangladesh” claims based only on existing 2025 origins.
- A negative aggregate MAE difference is not adequate alone: record horizon-specific direction, unit-level improvement counts, and leave-one-unit-out sensitivity.

## 6. Immutable evidence boundaries

Original legacy Phase 5 Step 12 bootstrap source and 612-row Step 11 predictions were not recovered. Phase 5B is a **separate reconstruction using Phase 4.2 saved model predictions**. Do not infer legacy Phase 5 code/methods from Phase 5B outputs.

The following must remain unmodified: `results/phase4_2_historical_origin_robustness/`, `results/phase5_step12_reliability_audit/`, `results/phase5b_reconstruction_v2/`, `results/phase5b_uncertainty_v1/`, `results/phase5b_horizon_sensitivity_v1/`. Put new future evaluation artifacts in a *fresh versioned directory* and record hashes of all source predictions and scripts.

## 7. Current decision gate

**R37 checks data readiness; it does not train forecasting models or run evaluation.** If it reports no complete unused test panel, the next task is to acquire trustworthy ex ante predictions and observed target values for a later origin. If it locates candidates, first verify forecast-generation timestamps and no-lookahead provenance before proceeding to evaluation.
