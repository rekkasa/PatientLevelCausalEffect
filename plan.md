# Meta-Learner Fit Module Plan

## Recommended Approach

Implement `$fit()` as a complete vertical slice for both learner types, but
defer `$predict()`.

1. Derive one outcome-specific training population from `CateData`.
   - Validate with `validateCateData(data, "training", outcomeId)`.
   - Apply the existing study settings at fit time: selected outcome,
     prior-outcome removal, risk window, censoring at `followUpEndDate`,
`requireTimeAtRisk`, `minTimeAtRisk`, and `includeAllOutcomes`.
   - Produce PLP labels: `rowId`, binary `outcomeCount`, and `survivalTime`.
   - Require retained data to contain both outcome classes; T-learners require
     this within each treatment arm.

2. Add an internal `PlpOutcomeModel` adapter in a new `R/PlpOutcomeModel.R`.
   - Build a temporary `FeatureExtraction::CovariateData` limited to retained
     training rows.
   - Construct PLP-compatible `trainData` with covariates, labels, and
     deterministic folds.
   - Call `PatientLevelPrediction::fitPlp()` using the pinned PLP 6.7.0
     contract.
   - When tuning is `NULL`, omit `hyperparameterSettings` from the call so PLP
     applies its default.
   - Create a private temporary `analysisPath`, and prove through an
     integration test whether it can be removed after fitting.

3. Wire the adapter into the existing R6 hierarchy in `R/LearnerBoundary.R`.
   - `SLearner$fit(data)`: add a synthetic treatment covariate, optionally add
     only selected treatment-by-covariate interaction features, fit one factual
outcome model.
   - `TLearner$fit(data)`: split retained factual rows by treatment, then fit
     independent comparator and target models.
   - Commit fitted models and the raw feature schema only after all fitting
     succeeds, preserving prior fitted state if a refit fails.
   - Change `MetaLearner$isFitted()` from its current hard-coded `FALSE` to
     fitted state.

4. Preserve the raw prediction-schema contract.
   - Store the schema from the original `covariateRef`, not the S-learner's
     synthetic treatment/interaction columns.
   - This lets a later prediction implementation validate user covariates
     before it recreates the same synthetic columns.

5. Test in two layers.
   - Mocked unit tests for outcome labeling, arm selection, PLP arguments,
     interaction expansion, lifecycle logging, state changes, and atomic
failures.
   - One real PLP integration test using `setLassoLogisticRegression()` and a
     non-degenerate fixture. This is important because PLP's `fitPlp()`
requires an internal `trainData` layout, folds, and an analysis path.

## Why This Shape

Do not route through `PatientLevelPrediction::createStudyPopulation()`. Its
canonical input expects fields not retained by `CateData`, including `ageYear`
and `gender`, and it would reimplement extraction eligibility. `CateData`
already retains enough information to reproduce its relevant binary-outcome
semantics directly.

The existing code is ready for this seam: learner classes are currently shells
in `R/LearnerBoundary.R`, validation and schema helpers are in
`R/ValidationLogging.R`, and the full outcome history needed for fit-time
derivation is retained in `CateData`.

## Prerequisites

- Fix `createSLearnerSettings()` so an explicitly supplied
  `interactionCovariateIds = NULL` is accepted. It currently errors despite the
stated public contract (`R/LearnerSettings.R:37-48`).
- Update existing factory tests that currently assert `$fit()` is absent
  (`tests/testthat/test-learner-boundary.R:41-42`).
- Keep prediction separate for now: the current `CateData` structural contract
  still requires treatment fields even though the objectives say prediction
data need not contain observed treatment or outcomes.

## Decision

For initial S-learner support, allow interaction features only for PLP's
Cyclops regression adapter (`fitFunction = "fitCyclopsModel"`) and fail clearly
when interactions are requested for another model type. This avoids silently
giving machine-learning models extra engineered features while preserving the
regression-only interaction requirement.
