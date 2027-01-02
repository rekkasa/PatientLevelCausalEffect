# Objectives

## Problem Statement

`XLearner$fit()` and `fitMetaModel()` currently accept only `LinearRegressionMetaModelSettings` (`CyclopsLinearMetaModel`) and abort when given `RandomForestMetaModelSettings`, even though `createRandomForestMetaModelSettings()` is already exported and validated. This restricts X-learner Stage 2 CATE estimation ($\hat{\tau}_0(x)$ and $\hat{\tau}_1(x)$) to strictly additive linear functions of baseline covariates—preventing capture of nonlinearities and higher-order treatment-effect-modifier interactions—and leaves tail predictions prone to unbounded linear extrapolation outside $[-1, 1]$.

## Solution

Add a `ranger`-backed continuous regression meta-model adapter (`RangerRandomForestMetaModel`) and wire it into `fitMetaModel()` and `XLearner$fit()`, enabling random-forest meta-models on either or both X-learner arms (including mixed linear and random-forest arms).

Key design decisions:

- **Optional dependency (`Suggests`):** Declare `ranger (>= 0.16.0)` (required for `min.bucket` support) under `Suggests` in `DESCRIPTION` rather than `Imports`, so users who only use linear meta-models do not need to install `ranger`. Guard fit/predict calls with `rlang::check_installed("ranger", version = "0.16.0")`; settings construction and validation remain usable without `ranger` installed.
- **PLP-style OOB hyperparameter tuning:** Extend `createRandomForestMetaModelSettings()` so key structural and regularization hyperparameters accept candidate vectors evaluated as a Cartesian grid: `numberOfTrees`, `numberOfVariablesToTry`, `minimumNodeSize`, `minimumTerminalNodeSize`, `maximumDepth`, `sampleFraction`, and `regularizationFactor`. Scalar defaults continue to match `ranger`'s regression defaults when unset.
  - Tuning uses **out-of-bag (OOB) MSE** (`prediction.error`) exclusively—chosen over $K$-fold CV for speed ($1\times$ vs. $K\times$ fits per grid point) and to avoid small-fold failures on sparse treatment arms.
  - A grid of size 1 fits a single forest directly with no tuning overhead. A grid of size > 1 requires computable OOB error (`calculateOutOfBagError = TRUE`, and forbids `sampleWithReplacement = FALSE` combined with any `sampleFraction == 1`), failing at settings validation otherwise.
  - `numberOfVariablesToTry` accepts `NULL` (`ranger` default `floor(sqrt(p))`) or positive integers only (no symbolic presets or proportions).
  - `maximumDepth` keeps `NULL` as its scalar default and accepts `0L` inside numeric vectors to represent unlimited depth alongside positive finite depths.
  - When `importance != "none"` and grid size > 1, candidate evaluation runs with `importance = "none"` (and `local.importance = FALSE`), and only the winning configuration is refitted once with the requested importance settings. Ties break deterministically by first grid position.
- **User-controlled threading:** Add `numberOfThreads = 1L` to `createRandomForestMetaModelSettings()` (positive integer, or `NULL` to allow `ranger` auto-detection), passed to both `ranger::ranger()` and `predict()`. Defaulting to `1L` keeps execution polite on shared servers and predictable in tests while letting users opt into multithreading on large OMOP cohorts.
- **Covariate-ID parameter semantics:** Expand `splitSelectionWeights` across all fitted matrix columns by assigning weight `1` to unlisted covariates, and map `alwaysSplitCovariateIds` onto fitted column names. Abort if any referenced `covariateId` is absent from `data$covariateRef` rather than silently dropping typos.
- **Strict fail-fast edge cases:** Abort on 0-covariate datasets (`ncol(x) == 0`), `numberOfVariablesToTry > ncol(x)`, or invalid `mtry` + `alwaysSplitCovariateIds` combinations, rather than silently clamping or falling back to a constant intercept-only mean model.
- **Sparse matrix, alignment, & persistence contract:** Convert covariates via `toSparseMatrix()` (`Matrix::dgCMatrix`, avoiding densification of wide OMOP feature matrices) with `colnames` set to `as.character(fittedIds)`, and align prediction inputs via `getPredictionFeatureAlignment()` and `alignSparsePredictionMatrix()`. Persist `model.rds` under `target-meta/` and `comparator-meta/` containing `model`, `outcomeType = "continuous"`, `featureSchema`, `settings`, and `tuningResults` (candidate grid, OOB MSE, selected configuration). Return the raw winning `ranger` object from `$fit()` and `learner$getModel()`, keeping `XLearner$predict()`'s existing `[-1, 1]` bounds safeguard intact.

## Out of Scope

- $K$-fold cross-validation tuning for random-forest meta-models (OOB MSE only in this iteration).
- Symbolic or proportional `mtry` specifications (e.g., `"sqrt"`, `"third"`, `"log2"`, or fractions in `(0, 1]`).
- Other nonlinear Stage 2 meta-models (`xgboost`, `lightgbm`, GAMs/splines, BART, neural networks).
- Reloading complete fitted `XLearner` objects or saved `RangerRandomForestMetaModel` artifacts from disk.
- Uncertainty quantification or variance estimation (e.g., `ranger` infinitesimal jackknife / standard errors).
- Changes to `SLearner`, `TLearner`, `PlpOutcomeModel`, `CyclopsLinearMetaModel`, Stage 1 outcome models, or `fitWeightsModel()`.
- Rewriting `README.md` (currently lags behind recent Cyclops/X-learner changes and is tracked separately).

## Further Notes

- **Local dev environment:** `ranger` is not currently installed in the project's `renv` library. Installing `ranger (>= 0.16.0)` into the development environment will be required to run adapter and integration tests; runtime tests invoking `ranger` should use `testthat::skip_if_not_installed("ranger")` while settings-validation tests remain unconditional.
- **Parameter translation:** `RandomForestMetaModelSettings` uses camelCase names and enum values that must be mapped accurately to `ranger::ranger()` arguments (e.g., `importance = "impurityCorrected"` -> `"impurity_corrected"`, `splitRule = "extraTrees"` -> `"extratrees"`, `splitRule = "maxStat"` -> `"maxstat"`, `minimumTerminalNodeSize` -> `min.bucket`, `numberOfThreads` -> `num.threads`).
- **`ranger` sparse-matrix behavior to verify during planning/implementation:** Confirm exact `ranger (>= 0.16.0)` behavior when `x` is a `Matrix::dgCMatrix` across all supported options (`splitrule = "maxstat"` and `"extratrees"`, `regularization.factor`, `split.select.weights`, `always.split.variables`, `local.importance`), as well as `ranger`'s exact validation rule when `mtry` is combined with `always.split.variables`.
- **Existing tests to update:** Negative tests in `tests/testthat/test-meta-model.R` and `tests/testthat/test-x-learner.R` currently assert that `RandomForestMetaModelSettings` fails at fit time and must be updated to reflect supported fitting.
- **Docs hygiene:** Per `AGENTS.md`, updating an exported constructor signature (`createRandomForestMetaModelSettings`) and enabling random-forest fitting in `XLearner` warrants regenerating `man/` docs and updating `.project/ARCHITECTURE.md` and `.project/DECISIONS.md` once implemented.

## Modules

### `DESCRIPTION` — Modify

**What it does**: Declares package metadata and optional/required R package dependencies.

**Key changes**:
- Add `ranger (>= 0.16.0)` under `Suggests`.

**Dependencies**: none.

### `R/LearnerSettings.R` — Modify

**What it does**: Constructs and validates public S3 learner and meta-model settings objects.

**Key changes**:
- Add `numberOfThreads = 1L` to `createRandomForestMetaModelSettings()` (positive integer scalar, or `NULL` for auto-detect) and include it in `validateMetaModelSettings()`'s exact field schema.
- Update `validateMetaModelSettings()` so `numberOfTrees`, `numberOfVariablesToTry`, `minimumNodeSize`, `minimumTerminalNodeSize`, `maximumDepth`, `sampleFraction`, and `regularizationFactor` accept non-empty candidate vectors of valid values (positive integers for `numberOfVariablesToTry`; nonnegative integers with `0L` = unlimited for `maximumDepth` vectors alongside `NULL` default).
- Enforce OOB tuning feasibility in `validateMetaModelSettings()`: when the Cartesian grid has more than 1 candidate, abort if `calculateOutOfBagError` is `FALSE` or if `sampleWithReplacement` is `FALSE` and any `sampleFraction == 1`.
- Preserve backward-compatible single-value defaults matching `ranger`'s regression defaults.

**Dependencies**: `R/ValidationLogging.R`.

### `R/RangerRandomForestMetaModel.R` — Build

**What it does**: Implements the internal R6 adapter `RangerRandomForestMetaModel` (and `createRandomForestMetaModel()` factory) for fitting, OOB-tuning, persisting, and scoring sparse continuous `ranger` regression forests.

**Key changes**:
- Check `rlang::check_installed("ranger", version = "0.16.0")` at fit and predict entry points.
- Extract training features via `toSparseMatrix()` (setting `colnames` to `as.character(fittedIds)`), abort on 0-covariate matrices, validate `splitSelectionWeights` and `alwaysSplitCovariateIds` against `data$covariateRef` (aborting on unknown IDs; filling unlisted weights with `1`), and validate `mtry` / `alwaysSplitCovariateIds` bounds against `ncol(x)`.
- Expand tunable settings into a deterministic Cartesian grid, evaluate candidates using OOB MSE (`prediction.error`, aborting if non-finite), skip `importance` during multi-candidate search and refit only the winning candidate when `importance != "none"`.
- Persist `model.rds` containing `model`, `outcomeType = "continuous"`, `featureSchema`, `settings`, and `tuningResults`, and expose `$fit()`, `$predict()`, `$isFitted()`, `$getSettings()`, and `$getTuningResults()`.
- Align prediction matrices via `captureOutcomeFeatures()`, `getPredictionFeatureAlignment()`, and `alignSparsePredictionMatrix()`, score with `stats::predict(..., num.threads = ...)`, and validate finite numeric predictions in requested `population$rowId` order.
- Emit allowlisted `outcome_model.*` operational log events matching `CyclopsLinearMetaModel`.

**Dependencies**: `R/LearnerSettings.R`, `R/SparseMatrix.R`, `R/FeatureAlignment.R`, `R/OutcomeModelUtilities.R`, `R/ValidationLogging.R`, `ranger` (suggested).

### `R/MetaModel.R` — Modify

**What it does**: Validates continuous pseudo-outcome inputs and dispatches Stage 2 meta-model fitting to the appropriate meta-model adapter.

**Key changes**:
- Accept both `LinearRegressionMetaModelSettings` and `RandomForestMetaModelSettings` in `fitMetaModel()`.
- Dispatch `LinearRegressionMetaModelSettings` to `createLinearMetaModel()` and `RandomForestMetaModelSettings` to `createRandomForestMetaModel()`.

**Dependencies**: `R/LearnerSettings.R`, `R/CyclopsLinearMetaModel.R`, `R/RangerRandomForestMetaModel.R`, `R/OutcomeModelUtilities.R`.

### `R/LearnerBoundary.R` — Modify

**What it does**: Implements `SLearner`, `TLearner`, and `XLearner` R6 classes and the `createPlceLearner()` entry point.

**Key changes**:
- Update `XLearner$fit()` to accept both `LinearRegressionMetaModelSettings` and `RandomForestMetaModelSettings` for `targetMetaModelSettings` and `comparatorMetaModelSettings` (including mixed configurations across arms).
- Update roxygen documentation on `createPlceLearner()` to reflect supported random-forest meta-models.

**Dependencies**: `R/LearnerSettings.R`, `R/MetaModel.R`, `R/WeightsModel.R`, `R/PseudoPopulation.R`, `R/ValidationLogging.R`.

### `tests/testthat/` — Modify & Build

**What it does**: Verifies settings validation, adapter behavior, feature alignment, OOB tuning, and end-to-end X-learner fitting/prediction contracts.

**Key changes**:
- Build `tests/testthat/test-ranger-random-forest-meta-model.R` covering single-fit execution, OOB grid tuning (including tie-breaking and importance refit), `splitSelectionWeights` and `alwaysSplitCovariateIds` mapping and unknown-ID aborts, 0-covariate and invalid-`mtry` aborts, `numberOfThreads`, prediction feature alignment, `model.rds` persistence, and missing-`ranger` error behavior.
- Update `tests/testthat/test-learner-settings.R` for vector-grid validation, `numberOfThreads`, `maximumDepth` with `0L`, and OOB feasibility aborts.
- Update `tests/testthat/test-meta-model.R` and `tests/testthat/test-x-learner.R` to replace the old random-forest rejection assertions with random-forest and mixed-arm X-learner integration tests.

**Dependencies**: All modified/built `R/` modules.

### Documentation (`man/`, `.project/ARCHITECTURE.md`, `.project/DECISIONS.md`) — Modify

**What it does**: Keeps user-facing Rd reference files and agent-facing architecture/decision docs accurate after API and capability changes.

**Key changes**:
- Regenerate `man/createRandomForestMetaModelSettings.Rd` and `man/createPlceLearner.Rd`.
- Update `.project/ARCHITECTURE.md` and `.project/DECISIONS.md` to record `RangerRandomForestMetaModel`, `Suggests: ranger (>= 0.16.0)`, and the OOB grid-tuning design decision.

**Dependencies**: `R/LearnerSettings.R`, `R/RangerRandomForestMetaModel.R`, `R/LearnerBoundary.R`.
