# Execution Plan: `ranger` Random-Forest Meta-Model for X-Learner

## 1. Summary & Key Decisions

This plan adds a `ranger (>= 0.16.0)`-backed continuous regression meta-model adapter (`RangerRandomForestMetaModel`) with OOB MSE hyperparameter grid tuning, and wires it into `fitMetaModel()` and `XLearner$fit()` (supporting random-forest on either or both arms, including mixed linear + random-forest configurations).

### Adopted from Plan A (Pragmatic Baseline)
- **Minimal surface area & reuse:** Single new R6 class `RangerRandomForestMetaModel` in `R/RangerRandomForestMetaModel.R` with no shared meta-model superclass; direct reuse of `toSparseMatrix()`, `captureOutcomeFeatures()`, `getPredictionFeatureAlignment()`, `alignSparsePredictionMatrix()`, `OutcomeModelUtilities.R`, and `logOutcomeModelEvent()`.
- **Simple grid search loop:** Direct `expand.grid()` + `for` loop with deterministic first-position tie-breaking and single importance refit for the winner when `importance != "none"` and `nrow(grid) > 1L`.
- **Omit unset optional `ranger` arguments:** Omit `NULL`/`NA` optional arguments (`mtry`, `max.depth`, `sample.fraction`, `split.select.weights`, `always.split.variables`, `num.threads`) from `do.call(ranger::ranger, args)` rather than passing `NULL`—critical because `ranger::ranger()` defaults `sample.fraction = ifelse(replace, 1, 0.632)` and errors if explicitly passed `sample.fraction = NULL`.
- **Uniform `maximumDepth` validation:** Allow `0L` (unlimited depth) in both length-1 and multi-element `maximumDepth` vectors alongside `NULL` default, matching `ranger`'s native semantics without special-casing vector length.

### Selectively Adopted from Plan B (Real-Risk Safeguards)
- **Upfront `checkRangerInstalled()` in `XLearner$fit()`:** Guard `XLearner$fit()` before `validateOutcomeModelOutputDirectory()` and Stage 1 PLP fits when either meta-model arm uses `RandomForestMetaModelSettings`, preventing wasted Stage 1 runtime and partial directories on disk when `ranger (>= 0.16.0)` is missing.
- **Reject duplicate candidate values in tunable vectors (`!anyDuplicated()`):** Prevents inputs like `numberOfTrees = c(100L, 100L)` from inflating `gridSize > 1`, falsely triggering OOB feasibility errors, and running duplicate fits. Also enforce `!is.object()` on numeric vector/scalar validators so classed numerics (e.g., `integer64`) cannot slip through.
- **Numeric `covariateId` matching before column-name indexing:** Match `as.numeric(names(splitSelectionWeights))` and `alwaysSplitCovariateIds` numerically against `fittedFeatures$schema$covariateIds`, then index `colnames(x)` (asserting `!anyDuplicated(colnames(x))`), eliminating `scipen` scientific-notation mismatches on large OMOP covariate IDs (e.g., `"100000"` vs. `"1e+05"`).
- **Full importance override during OOB grid search:** When `nrow(grid) > 1L` and `importance != "none"`, override `importance = "none"`, `scale.permutation.importance = FALSE`, AND `local.importance = FALSE` during candidate search so `ranger` does not error on permutation-dependent flags, then restore all three on the winning refit.
- **Streaming best-model retention & explicit regression guard:** Keep only the winning forest in memory during grid search (none during search when importance refit is needed), pass `classification = FALSE` and `write.forest = TRUE`, and validate `inherits(fit, "ranger") && identical(fit$treetype, "Regression") && !is.null(fit$forest)`.
- **Strict single-fit vs. multi-candidate OOB error contract:** Allow unavailable/non-finite `prediction.error` on single-candidate fits (recorded as `NA_real_`), while aborting immediately on any non-finite `prediction.error` when `nrow(grid) > 1L`.
- **Small testable internal helpers:** Isolate pure functions (`checkRangerInstalled`, `expandRandomForestGrid`, `resolveRangerCovariateParameters`, `validateRangerFeatureBounds`, `buildRangerFitArguments`, `validateFittedRangerModel`, `extractRangerOobMse`) so boundary logic and missing-`ranger` behavior are unit-tested unconditionally even without `ranger` installed.

### Explicitly Rejected & Audit Corrections
- **Rejected redundant `tuned` boolean in `tuningResults` (Plan B):** `nrow(tuningResults$grid) > 1L` already encodes whether multi-candidate tuning occurred; keep `tuningResults` minimal (`grid`, `selectedIndex`, `selectedConfig`, `bestOobMse`).
- **Audit correction — backward-compatible argument placement for `numberOfThreads`:** Append `numberOfThreads = 1L` at the end of `createRandomForestMetaModelSettings()` (after `seed = 1L`), not before `seed`, preserving positional backward compatibility (matching `normalize = "max"` in `createLinearRegressionMetaModelSettings()`).
- **Audit correction — zero-weight `splitSelectionWeights` vs. `mtry` bound:** `validateRangerFeatureBounds()` must check `mtry` against non-always-split covariates with strictly positive weight (not only `ncol(x) - alwaysSplitCount`), catching `ranger`'s `"Too many zeros in split select weights"` failure before directory creation.
- **Audit correction — `mockXLearnerDependencies` in `tests/testthat/test-x-learner.R`:** Mocked `XLearner` unit tests using `RandomForestMetaModelSettings` must explicitly mock `checkRangerInstalled` (or test it directly) so mocked tests do not spuriously fail on machines without `ranger`.
- **Out of scope (not implemented):** $K$-fold CV tuning, symbolic/proportional `mtry`, other nonlinear meta-models, reloading fitted learners/adapters from disk, variance/uncertainty estimation, changes to `SLearner`/`TLearner`/`PlpOutcomeModel`/`CyclopsLinearMetaModel`/`XLearner$predict()`, `README.md` edits, and `renv.lock` edits (handled once by the execution orchestrator during Stage 2 integration).

---

## 2. Locked Interface Contracts

Executors MUST NOT alter these signatures, field names, types, or error contracts.

### 2.1 Public Constructor & Settings Schema (`R/LearnerSettings.R`)

```r
createRandomForestMetaModelSettings <- function(
	numberOfTrees = 500L,
	numberOfVariablesToTry = NULL,
	importance = "none",
	minimumNodeSize = 5L,
	minimumTerminalNodeSize = 1L,
	maximumDepth = NULL,
	sampleWithReplacement = TRUE,
	sampleFraction = NULL,
	splitRule = "variance",
	numberOfRandomSplits = 1L,
	maximumStatisticAlpha = 0.5,
	minimumStatisticProportion = 0.1,
	splitSelectionWeights = NULL,
	alwaysSplitCovariateIds = NULL,
	scalePermutationImportance = FALSE,
	calculateLocalImportance = FALSE,
	regularizationFactor = 1,
	regularizationUsesDepth = FALSE,
	calculateOutOfBagError = TRUE,
	seed = 1L,
	numberOfThreads = 1L
)
```

- **Exact 22 required fields** on `c("RandomForestMetaModelSettings", "MetaModelSettings")`:
  `"method"`, `"numberOfTrees"`, `"numberOfVariablesToTry"`, `"importance"`, `"minimumNodeSize"`, `"minimumTerminalNodeSize"`, `"maximumDepth"`, `"sampleWithReplacement"`, `"sampleFraction"`, `"splitRule"`, `"numberOfRandomSplits"`, `"maximumStatisticAlpha"`, `"minimumStatisticProportion"`, `"splitSelectionWeights"`, `"alwaysSplitCovariateIds"`, `"scalePermutationImportance"`, `"calculateLocalImportance"`, `"regularizationFactor"`, `"regularizationUsesDepth"`, `"calculateOutOfBagError"`, `"seed"`, `"numberOfThreads"`.
- **Tunable candidate vector rules** (non-empty, `is.numeric`, `!is.complex`, `!is.object`, `is.null(dim(.))`, `!anyNA`, all `is.finite`, `!anyDuplicated`):
  - `numberOfTrees`: whole numbers in `[1, .Machine$integer.max]` -> coerced via `as.integer()`.
  - `numberOfVariablesToTry`: `NULL`, or whole numbers in `[1, .Machine$integer.max]` -> coerced via `as.integer()`.
  - `minimumNodeSize`: whole numbers in `[1, .Machine$integer.max]` -> coerced via `as.integer()`.
  - `minimumTerminalNodeSize`: whole numbers in `[1, .Machine$integer.max]` -> coerced via `as.integer()`.
  - `maximumDepth`: `NULL`, or whole numbers in `[0, .Machine$integer.max]` (`0L` = unlimited) -> coerced via `as.integer()`.
  - `sampleFraction`: `NULL`, or finite numerics in `(0, 1]` -> coerced via `as.numeric()`.
  - `regularizationFactor`: finite numerics in `(0, 1]` -> coerced via `as.numeric()`.
- **Threading scalar rule:**
  - `numberOfThreads`: `NULL` (auto-detect), or single finite whole number (`!is.object`, `is.null(dim(.))`) in `[1, .Machine$integer.max]` -> coerced via `as.integer()`.
- **OOB feasibility rule in `validateMetaModelSettings()`:**
  - Let `gridSize <- prod(as.numeric(vapply(tunableFields, function(f) max(1L, length(settings[[f]])), integer(1L))))`.
  - If `gridSize > 1`:
    - Abort if `!isTRUE(settings[["calculateOutOfBagError"]])`.
    - Abort if `!isTRUE(settings[["sampleWithReplacement"]]) && !is.null(settings[["sampleFraction"]]) && any(settings[["sampleFraction"]] == 1)`.
- **Existing compatibility rules preserved:** `numberOfRandomSplits != 1L` requires `splitRule == "extraTrees"`; nondefault `maximumStatisticAlpha` / `minimumStatisticProportion` require `splitRule == "maxStat"`; `scalePermutationImportance` and `calculateLocalImportance` require `importance == "permutation"`; `splitSelectionWeights` and `alwaysSplitCovariateIds` must not overlap.

### 2.2 Internal Adapter & Helper Contracts (`R/RangerRandomForestMetaModel.R`)

- **Factory & guard:**
  - `checkRangerInstalled()`: calls `rlang::check_installed(pkg = "ranger", version = "0.16.0")`.
  - `createRandomForestMetaModel(metaModelSettings)`: returns `RangerRandomForestMetaModel$new(metaModelSettings = metaModelSettings)`.
- **Internal pure helpers:**
  - `expandRandomForestGrid(settings)` -> `data.frame` with columns `numberOfTrees`, `numberOfVariablesToTry`, `minimumNodeSize`, `minimumTerminalNodeSize`, `maximumDepth`, `sampleFraction`, `regularizationFactor` (`NA_integer_`/`NA_real_` represent `NULL`), `rownames = NULL`, Cartesian order via `expand.grid(..., KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)`.
  - `resolveRangerCovariateParameters(settings, fittedIds, columnNames)` -> `list(splitSelectWeights, alwaysSplitVariables, alwaysSplitPositions)`.
  - `validateRangerFeatureBounds(grid, columnCount, splitSelectWeights, alwaysSplitPositions)` -> `invisible(TRUE)` or aborts.
  - `buildRangerFitArguments(x, y, settings, candidate, splitSelectWeights, alwaysSplitVariables, overrideImportanceNone = FALSE)` -> named argument `list` for `do.call(ranger::ranger, ...)`.
  - `validateFittedRangerModel(fittedModel)` -> `invisible(fittedModel)` or aborts.
  - `extractRangerOobMse(fittedModel, requireFinite)` -> `numeric(1L)` (or `NA_real_` when `!requireFinite` and OOB error unavailable; aborts when `requireFinite` and non-finite).
- **R6 class `RangerRandomForestMetaModel` public methods:**
  - `initialize(metaModelSettings)`: validates `RandomForestMetaModelSettings` (does NOT require `ranger` installed).
  - `fit(data, population, outputDirectory, response)` -> returns raw winning `ranger` object; persists `file.path(outputDirectory, "model.rds")`; commits private state only after `saveRDS()` succeeds; emits allowlisted `outcome_model.fit.{started,completed,failed}` events.
  - `predict(data, population)` -> returns unnamed finite numeric vector of length `nrow(population)` in `population$rowId` order; emits allowlisted `outcome_model.predict.{started,completed,failed}` events.
  - `isFitted()` -> logical scalar (`TRUE` iff `rangerModel`, `featureSchema`, `fittedFeatures`, and `tuningResults` are all non-`NULL`).
  - `getSettings()` -> stored `RandomForestMetaModelSettings`.
  - `getTuningResults()` -> aborts via `validateFittedState(self$isFitted())` if unfitted; returns `tuningResults` list.
- **Parameter & enum translations to `ranger::ranger()`:**
  - `importance`: `"none" -> "none"`, `"impurity" -> "impurity"`, `"impurityCorrected" -> "impurity_corrected"`, `"permutation" -> "permutation"`.
  - `splitRule`: `"variance" -> "variance"`, `"extraTrees" -> "extratrees"`, `"maxStat" -> "maxstat"`.
  - `minimumNodeSize -> min.node.size`, `minimumTerminalNodeSize -> min.bucket`, `numberOfTrees -> num.trees`, `numberOfVariablesToTry -> mtry` (omit if `NA`), `maximumDepth -> max.depth` (omit if `NA` or `0L`), `sampleWithReplacement -> replace`, `sampleFraction -> sample.fraction` (omit if `NA`), `numberOfRandomSplits -> num.random.splits`, `maximumStatisticAlpha -> alpha`, `minimumStatisticProportion -> minprop`, `splitSelectionWeights -> split.select.weights` (omit if `NULL`), `alwaysSplitCovariateIds -> always.split.variables` (omit if `NULL`), `scalePermutationImportance -> scale.permutation.importance`, `calculateLocalImportance -> local.importance`, `regularizationFactor -> regularization.factor`, `regularizationUsesDepth -> regularization.usedepth`, `calculateOutOfBagError -> oob.error`, `numberOfThreads -> num.threads` (omit if `NULL`), `seed -> seed`, plus fixed `write.forest = TRUE`, `classification = FALSE`, `verbose = FALSE`.
- **Persisted `model.rds` schema:**
  ```r
  list(
  	model = bestModel,                  # raw `ranger` object
  	outcomeType = "continuous",
  	featureSchema = fittedFeatures$schema, # `PlceFeatureSchema`
  	settings = settings,                # `RandomForestMetaModelSettings`
  	tuningResults = list(
  		grid = gridResult,              # data.frame: 7 tunable cols + oobMse (numeric) + selected (logical)
  		selectedIndex = integer(1L),    # 1-based winning row in `grid`
  		selectedConfig = selectedConfig,# 1-row data.frame of 7 tunable cols (rownames = NULL)
  		bestOobMse = numeric(1L)        # finite numeric when tuned; numeric or NA_real_ on single-fit
  	)
  )
  ```

### 2.3 Dispatcher & Learner Contracts (`R/MetaModel.R`, `R/LearnerBoundary.R`)

- `fitMetaModel(data, settings, population, outputDirectory)`: accepts `LinearRegressionMetaModelSettings` (dispatches to `createLinearMetaModel()`) and `RandomForestMetaModelSettings` (dispatches to `createRandomForestMetaModel()`), returning `list(metaModel = metaModel, fittedModel = fittedModel)`.
- `XLearner$fit(data, outputDirectory)`: accepts either `LinearRegressionMetaModelSettings` or `RandomForestMetaModelSettings` independently for `targetMetaModelSettings` and `comparatorMetaModelSettings`; calls `checkRangerInstalled()` upfront (before `validatePlceData()`, `validateOutcomeModelOutputDirectory()`, and Stage 1 fitting) whenever either arm uses `RandomForestMetaModelSettings`. `XLearner$predict()` is unchanged.

---

## 3. Execution Phases & Tasks

> **Note on dependency ordering & disjoint ownership:** Every task below owns a strictly disjoint set of files across the entire plan, and `renv.lock` is never assigned to any task (the execution orchestrator installs `ranger (>= 0.16.0)` into the dev environment and snapshots `renv.lock` once during integration). Because `R/MetaModel.R` depends on `R/RangerRandomForestMetaModel.R` and `R/LearnerBoundary.R` integration tests depend on `R/MetaModel.R`, phases are ordered so every task's verification commands pass deterministically in isolation without stubbing unmerged code.

### Phase 1: Shared Settings Contract

#### Task 1.1 — Extend `RandomForestMetaModelSettings` & Validation
- **Owned Files:**
  - `R/LearnerSettings.R`
  - `tests/testthat/test-learner-settings.R`
- **Read-Only Reference Files:**
  - `R/ValidationLogging.R`
  - `.project/DISCUSSIONS/018-ranger-random-forest-meta-model.md`
- **Requirements & Edge Cases:**
  1. Add `numberOfThreads = 1L` as the final parameter of `createRandomForestMetaModelSettings()`, update its roxygen `@param` / `@details` docs (including candidate-vector tuning semantics, `0L` unlimited `maximumDepth`, OOB tuning requirements, and `numberOfThreads`), store `numberOfThreads` in the S3 list, and coerce non-`NULL` values via `as.integer()`.
  2. Update `validateMetaModelSettings()` to include `"numberOfThreads"` in the exact 22-field schema for `RandomForestMetaModelSettings`.
  3. Add strict vector validators (`!is.object()`, `is.null(dim(.))`, `length >= 1L`, `!anyNA()`, all `is.finite()`, `!anyDuplicated()`) for the 7 tunable fields per Section 2.1, allowing `0L` in `maximumDepth` (alongside `NULL` default) and whole numbers `>= 1` for `numberOfTrees`, `numberOfVariablesToTry`, `minimumNodeSize`, `minimumTerminalNodeSize`, and numerics in `(0, 1]` for `sampleFraction` and `regularizationFactor`.
  4. Validate `numberOfThreads` as `NULL` or a single whole number (`!is.object()`, `is.null(dim(.))`) in `[1, .Machine$integer.max]`.
  5. Enforce OOB feasibility when `gridSize > 1` (computed with `prod(as.numeric(...))`): abort if `!isTRUE(calculateOutOfBagError)` or if `!isTRUE(sampleWithReplacement) && !is.null(sampleFraction) && any(sampleFraction == 1)`. Confirm `sampleWithReplacement = FALSE` with `sampleFraction = NULL` and `gridSize > 1` is accepted (since `ranger` defaults to `0.632`), and single-candidate fits with `calculateOutOfBagError = FALSE` or `sampleWithReplacement = FALSE, sampleFraction = 1` remain accepted.
  6. Update `tests/testthat/test-learner-settings.R`:
     - Update the default snapshot expectation to include `numberOfThreads = 1L`.
     - Update the `maximumDepth` invalid-value test (replace `0` with `-1`) and add positive assertions for `maximumDepth = 0L`, `maximumDepth = c(0L, 5L)`, `numberOfThreads = NULL`, `numberOfThreads = 4`, and vector inputs on all 7 tunable fields.
     - Add negative tests for empty vectors, `NA`/`Inf`/out-of-range/duplicate candidate values, classed numeric objects (e.g., `structure(1, class = "custom")`), invalid `numberOfThreads` (`0`, `-1`, `1.5`, `Inf`, `c(1L, 2L)`, `"1"`), missing `numberOfThreads` on mutated settings, and both OOB feasibility abort conditions.
  7. Keep all tests in `test-learner-settings.R` unconditional (must pass without `ranger` installed).
- **Verification Commands:**
  ```bash
  Rscript -e 'testthat::test_local(filter = "learner-settings")'
  ```

---

### Phase 2: Core Adapter Module

#### Task 2.1 — Implement `RangerRandomForestMetaModel` Adapter & Test Suite
- **Owned Files:**
  - `R/RangerRandomForestMetaModel.R` (create)
  - `tests/testthat/test-ranger-random-forest-meta-model.R` (create)
- **Read-Only Reference Files:**
  - `R/LearnerSettings.R`
  - `R/CyclopsLinearMetaModel.R`
  - `R/SparseMatrix.R`
  - `R/FeatureAlignment.R`
  - `R/OutcomeModelUtilities.R`
  - `R/ValidationLogging.R`
  - `tests/testthat/test-cyclops-linear-meta-model.R`
- **Requirements & Edge Cases:**
  1. Implement all locked helpers and the `RangerRandomForestMetaModel` R6 class + `createRandomForestMetaModel()` factory in `R/RangerRandomForestMetaModel.R` strictly per Section 2.2 (matching package HADES-like R style: tabs, camelCase, explicit named arguments, `rlang::abort()`).
  2. In `$fit()`:
     - Run `checkRangerInstalled()`, `validatePlceData(purpose = "prediction")`, `validateOutcomeModelPredictionPopulation()`, `validateContinuousModelResponse()`, `captureOutcomeFeatures()`, `toSparseMatrix()`, 0-covariate check, `colnames(x) <- as.character(fittedIds)` + `!anyDuplicated(colnames(x))`, `resolveRangerCovariateParameters()`, `expandRandomForestGrid()`, and `validateRangerFeatureBounds()` ALL BEFORE `validateOutcomeModelOutputDirectory()` so invalid calls never create directories.
     - During multi-candidate OOB search (`nrow(grid) > 1L`):
       - Stream candidates without retaining losing `ranger` objects in RAM.
       - When `settings$importance != "none"`, pass `overrideImportanceNone = TRUE` (`importance = "none"`, `scale.permutation.importance = FALSE`, `local.importance = FALSE`) during candidate evaluation and refit only the winning row once with `overrideImportanceNone = FALSE`.
       - Break ties deterministically by first grid position (`candidateOobMse < bestOobMse`).
       - Abort if any candidate yields non-finite `prediction.error`, leaving the adapter unfitted (`$isFitted() == FALSE`).
     - Persist `model.rds` per Section 2.2 schema and commit private state atomically only after `saveRDS()` succeeds.
     - Emit `outcome_model.fit.{started,completed,failed}` via `logOutcomeModelEvent()` using a local row-count helper (do not call `getCyclopsPopulationRowCount()`).
  3. In `$predict()`:
     - Check `validateFittedState(self$isFitted())` and `checkRangerInstalled()`, validate `data` and `population`, align via `captureOutcomeFeatures()` -> `getPredictionFeatureAlignment()` -> `toSparseMatrix()` -> `alignSparsePredictionMatrix()`.
     - Call `stats::predict()` with `data = alignedMatrix`, `verbose = FALSE`, and `num.threads = as.integer(private$settings$numberOfThreads)` when non-`NULL`.
     - Validate predictions are an unnamed finite numeric vector of length `nrow(population)` via `validateOutcomeModelPredictions(..., outcomeType = "continuous")`.
     - Emit `outcome_model.predict.{started,completed,failed}` via `logOutcomeModelEvent()`.
  4. **Empirical `ranger (>= 0.16.0)` sparse-matrix verification:** When `ranger (>= 0.16.0)` is installed, test and verify `dgCMatrix` execution across:
     - `splitRule = "variance"`, `"extraTrees"` (with `numberOfRandomSplits = 2L`), and `"maxStat"` (with custom `maximumStatisticAlpha`/`minimumStatisticProportion`).
     - `importance = "impurity"`, `"impurityCorrected"`, and `"permutation"` (including `scalePermutationImportance = TRUE` and `calculateLocalImportance = TRUE`).
     - `regularizationFactor = 0.5` with `regularizationUsesDepth = TRUE`.
     - `splitSelectionWeights` (including zero weight on a subset of covariates) and `alwaysSplitCovariateIds` (alone and combined with `splitSelectionWeights`, including large OMOP-style IDs like `100000101`).
     - `mtry` + `alwaysSplitCovariateIds` boundary (confirming `validateRangerFeatureBounds()` matches `ranger (>= 0.16.0)`'s exact rule without false positives or false negatives; if `ranger` rejects any `dgCMatrix` + option combination upstream, surface a clear validation/error test rather than silently densifying).
     - 1-row prediction, all-zero prediction rows, absent fitted covariates (`missingMeansZero = "Y"` zero-padded vs. `"N"` abort), extra prediction-only covariates ignored, conflicting metadata abort, and caller `PlceData` immutability.
  5. Structure `tests/testthat/test-ranger-random-forest-meta-model.R` into:
     - **Unconditional tests** (no `ranger` required): constructor validation (`$initialize`, `$isFitted`, `$getSettings`, unfitted `$predict`/`$getTuningResults` aborts, rejects `LinearRegressionMetaModelSettings`), pure helpers (`expandRandomForestGrid`, `resolveRangerCovariateParameters` including large IDs & unknown-ID aborts, `validateRangerFeatureBounds` including 0-covariate, `mtry > p`, `mtry + alwaysSplit > p`, too many zero weights, `buildRangerFitArguments` enum/arg mapping & `sample.fraction` omission & importance override, `validateFittedRangerModel`, `extractRangerOobMse`), mocked missing-`ranger` aborts before directory creation in `$fit()` and in `$predict()`, mocked OOB tie-breaking, mocked importance refit call count/args, mocked non-finite OOB abort leaving unfitted state, and mocked `num.threads` forwarding to `ranger::ranger()` and `stats::predict()`.
     - **Live `ranger` tests** (guarded with `testthat::skip_if_not_installed("ranger", minimum_version = "0.16.0")`): single-fit regression + `model.rds` schema + `$getTuningResults()`, single-fit with `calculateOutOfBagError = FALSE` and with `sampleWithReplacement = FALSE, sampleFraction = 1` (`bestOobMse` is `NA_real_`), multi-candidate OOB grid tuning (including `maximumDepth = c(0L, 2L)` and `importance = "permutation"` refit), binary-valued pseudo-outcomes staying regression (`treetype == "Regression"`), all sparse-matrix option checks listed in item 4, feature alignment, logging events, and caller `PlceData` immutability.
- **Verification Commands:**
  ```bash
  Rscript -e 'testthat::test_local(filter = "ranger-random-forest-meta-model")'
  Rscript -e 'testthat::test_local(filter = "cyclops-linear-meta-model")'
  ```

---

### Phase 3: Integration, Wiring & Documentation (Sequential Glue)

#### Task 3.1 — Wire `fitMetaModel()` Dispatch for Random Forest
- **Owned Files:**
  - `R/MetaModel.R`
  - `tests/testthat/test-meta-model.R`
- **Read-Only Reference Files:**
  - `R/LearnerSettings.R`
  - `R/CyclopsLinearMetaModel.R`
  - `R/RangerRandomForestMetaModel.R`
- **Requirements & Edge Cases:**
  1. Update `fitMetaModel()` in `R/MetaModel.R` and its roxygen comment to accept both `LinearRegressionMetaModelSettings` (dispatching to `createLinearMetaModel()`) and `RandomForestMetaModelSettings` (dispatching to `createRandomForestMetaModel()`), retaining all existing `PlceData`, `population`, `pseudoOutcome`, and `isFitted()` checks.
  2. Update `tests/testthat/test-meta-model.R`:
     - Remove `randomForestSettings` from the `invalidSettings` negative-test loop (keep `list()` and malformed settings rejection tests intact).
     - Add an unconditional mocked dispatch test verifying `fitMetaModel()` routes `RandomForestMetaModelSettings` to `createRandomForestMetaModel()` and enforces `isFitted()`.
     - Add a live test (behind `testthat::skip_if_not_installed("ranger", minimum_version = "0.16.0")`) fitting `fitMetaModel()` with `RandomForestMetaModelSettings` (including a small 2-candidate OOB grid), verifying `result$metaModel` is `RangerRandomForestMetaModel`, `result$fittedModel` is `ranger`, `model.rds` contains `model`, `outcomeType = "continuous"`, `featureSchema`, `settings`, and `tuningResults`, predictions match `population$rowId` order, and caller inputs/data are not mutated.
- **Verification Commands:**
  ```bash
  Rscript -e 'testthat::test_local(filter = "meta-model")'
  ```

#### Task 3.2 — Wire `XLearner$fit()` Random-Forest & Mixed-Arm Support
- **Owned Files:**
  - `R/LearnerBoundary.R`
  - `tests/testthat/test-x-learner.R`
- **Read-Only Reference Files:**
  - `R/LearnerSettings.R`
  - `R/MetaModel.R`
  - `R/RangerRandomForestMetaModel.R`
- **Requirements & Edge Cases:**
  1. In `XLearner$fit()` (`R/LearnerBoundary.R`):
     - Replace the `LinearRegressionMetaModelSettings`-only check with support for both `LinearRegressionMetaModelSettings` and `RandomForestMetaModelSettings` on `targetMetaModelSettings` and `comparatorMetaModelSettings`.
     - Immediately after settings validation (and BEFORE `validatePlceData()`, `validateOutcomeModelOutputDirectory()`, and Stage 1 fitting), check if either meta-model setting inherits from `RandomForestMetaModelSettings`; if so, call `checkRangerInstalled()`.
  2. Update `createPlceLearner()` roxygen `@details` to remove "(random-forest meta-model fitting is not yet supported)" and document support for both Cyclops linear-regression and `ranger` random-forest meta-models (including mixed arms).
  3. Do NOT modify `XLearner$predict()`, `SLearner`, or `TLearner`.
  4. Update `tests/testthat/test-x-learner.R`:
     - Replace the old test asserting `XLearner$fit()` rejects `RandomForestMetaModelSettings` with:
       - An unconditional mocked test verifying `XLearner$fit()` with `RandomForestMetaModelSettings` fails fast via `checkRangerInstalled()` BEFORE creating `outputDirectory` or Stage 1 adapters when `ranger` is missing.
       - An unconditional mocked test (mocking `checkRangerInstalled` alongside `mockXLearnerDependencies`) verifying `XLearner$fit()` accepts RF-on-both-arms and mixed linear+RF settings and passes each arm's settings to `fitMetaModel()`.
       - Live integration tests (behind `testthat::skip_if_not_installed("ranger", minimum_version = "0.16.0")`) covering: (a) both arms `RandomForestMetaModelSettings` (with a small OOB grid), and (b) mixed arms (`LinearRegressionMetaModelSettings` on target + `RandomForestMetaModelSettings` on comparator, and vice versa), asserting `getModel()` returns `ranger`/`cyclopsFit` objects in `targetMeta`/`comparatorMeta`, `target-meta/model.rds` and `comparator-meta/model.rds` exist with `tuningResults` on RF arms, `predict()` returns finite `rowId`/`tau_0`/`tau_1`/`weight`/`plce` with `plce = weight * tau_0 + (1 - weight) * tau_1` in `[-1, 1]`, and feature alignment works across prediction cohorts.
- **Verification Commands:**
  ```bash
  Rscript -e 'testthat::test_local(filter = "x-learner")'
  ```

#### Task 3.3 — Package Metadata, Regenerated Rd Docs & `.project/` Updates
- **Owned Files:**
  - `DESCRIPTION`
  - `man/createRandomForestMetaModelSettings.Rd`
  - `man/createPlceLearner.Rd`
  - `.project/ARCHITECTURE.md`
  - `.project/DECISIONS.md`
- **Read-Only Reference Files:**
  - `NAMESPACE`
  - `R/LearnerSettings.R`
  - `R/RangerRandomForestMetaModel.R`
  - `R/MetaModel.R`
  - `R/LearnerBoundary.R`
- **Requirements & Edge Cases:**
  1. Add `ranger (>= 0.16.0)` in alphabetical order under `Suggests` in `DESCRIPTION`. Do NOT touch `renv.lock`.
  2. Run `roxygen2::roxygenise()` to regenerate `man/createRandomForestMetaModelSettings.Rd` and `man/createPlceLearner.Rd`; verify `NAMESPACE` has no unintended diff (no new exports or imports).
  3. Update `.project/ARCHITECTURE.md`:
     - Remove "random-forest meta-model fitting (settings constructor validates only)" from non-goals.
     - Add `R/RangerRandomForestMetaModel.R` under "Model adapters & feature alignment", describe X-learner Stage 2 dispatch to `CyclopsLinearMetaModel` or `RangerRandomForestMetaModel` (including sparse `dgCMatrix` alignment and OOB tuning), and note optional `Suggests: ranger (>= 0.16.0)`.
  4. Update `.project/DECISIONS.md`:
     - Add a concise design decision and dated change-log entry documenting `RangerRandomForestMetaModel`, `Suggests: ranger (>= 0.16.0)`, `numberOfThreads = 1L`, OOB MSE grid tuning (including single importance refit and first-position tie-breaking), numeric `covariateId` mapping, and strict fail-fast edge cases.
- **Verification Commands:**
  ```bash
  Rscript -e 'roxygen2::roxygenise()'
  git diff --exit-code NAMESPACE
  Rscript -e 'testthat::test_local()'
  ```

---

## 4. Final Integration Checks

Before signing off on the completed feature, the execution orchestrator MUST run and verify all of the following (after installing `ranger (>= 0.16.0)` into the dev `renv` library and snapshotting `renv.lock` once during Stage 2 integration):

1. **Full test suite (with `ranger >= 0.16.0` installed — zero skips on RF tests):**
   ```bash
   Rscript -e 'devtools::test()'
   ```
   Confirm all tests pass and the new tests in `test-ranger-random-forest-meta-model.R`, `test-meta-model.R`, and `test-x-learner.R` actually execute (not skipped).
2. **Documentation & `NAMESPACE` hygiene:**
   ```bash
   Rscript -e 'devtools::document()'
   git status --short
   ```
   Confirm `NAMESPACE` is unchanged and only expected `man/*.Rd` files changed.
3. **Full `R CMD check` (zero errors, zero warnings, clean `Suggests` usage):**
   ```bash
   Rscript -e 'rcmdcheck::rcmdcheck(args = c("--no-manual"), error_on = "warning")'
   ```
   (or `Rscript -e 'devtools::check(document = FALSE, error_on = "warning")'`).
4. **Negative-case & optional-dependency verification:**
   - Confirm settings validation (`test-learner-settings.R`) and pure-helper/mocked tests (`test-ranger-random-forest-meta-model.R`, `test-meta-model.R`, `test-x-learner.R`) pass even when `ranger` is mocked as unavailable (`rlang::check_installed` errors).
   - Confirm `XLearner$fit()` with `RandomForestMetaModelSettings` and unavailable `ranger` aborts cleanly without creating `outputDirectory` or running Stage 1 models.
   - Confirm `CyclopsLinearMetaModel$new()` still rejects `RandomForestMetaModelSettings`, and `SLearner`/`TLearner`/`CyclopsLinearMetaModel` regression tests remain green.
