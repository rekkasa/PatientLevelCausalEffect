# Code Implementation Plan

## Overview

Drop the `glmnet` dependency entirely from `PatientLevelCausalEffect`, make binary outcome and propensity-weights models `PatientLevelPrediction`-only, and replace the X-learner's continuous linear-regression meta-model backend with `Cyclops` (`modelType = "ls"` from `OHDSI/Cyclops@develop`, version `>= 4.0.2`). Publicly, `createGlmnetOutcomeModelSettings()` is removed and `createLinearRegressionMetaModelSettings()` adopts the HADES-idiomatic `prior` and `control` interface (`Cyclops::createPrior()` and `Cyclops::createControl()`), backed internally by a new R6 `CyclopsLinearMetaModel` adapter wired into `fitMetaModel()`. This is an OHDSI HADES-style R 4.3+ package using R6 adapters, S3 settings objects, Andromeda-backed S4 `PlceData`, `rlang::abort()` error signaling, and `testthat` edition 3 tests.

## Assumptions

- **Intercept-only prediction guard for Cyclops**: `Cyclops:::predict.cyclopsFit()` slices `coefficients[2:length(coefficients)]`, which evaluates `2:1` when a fitted `"ls"` model has only an intercept (0 covariates). `CyclopsLinearMetaModel$predict()` explicitly short-circuits when `length(stats::coef(fit)) == 1L` and returns `rep.int(intercept, nrow(population))` so 0-covariate designs predict cleanly.
- **Strict convergence enforcement**: `Cyclops::fitCyclopsModel()` may return a `cyclopsFit` with `return_flag != "SUCCESS"` without throwing an R error. `CyclopsLinearMetaModel$fit()` aborts unless `identical(fittedModel$return_flag, "SUCCESS")` and all coefficients from `stats::coef(fittedModel)` are finite numeric values.
- **Row-level CV folding**: `CyclopsLinearMetaModel$fit()` passes only `rowId` and `y` (not `subjectId`) to `Cyclops::convertToCyclopsData()`, so Cyclops cross-validation folds by row (`byRow`), preserving the documented invariant that tuning does not group repeated episodes by subject.
- **No internal covariate standardization**: `Cyclops::convertToCyclopsData()` is called with `normalize = NULL` (consistent with `PatientLevelPrediction` and `CohortMethod`), because `Cyclops:::predict.cyclopsFit()` uses unrescaled coefficients (`coef(object, rescale = FALSE)`).
- **Default `minCVData`**: `createLinearRegressionMetaModelSettings()` keeps `Cyclops::createControl()`'s `minCVData = 100` default; unit tests with small synthetic cohorts pass an explicit smaller `minCVData` in `control`.
- **Retain `alignSparsePredictionMatrix()`**: `R/FeatureAlignment.R` keeps `alignSparsePredictionMatrix()` alongside `captureOutcomeFeatures()` and `getPredictionFeatureAlignment()`. It depends only on `Matrix` (still imported for exported `toSparseMatrix()`), remains unit-tested, and is reusable for future sparse-matrix meta-model backends (e.g., random forest).
- **Duplicate triplet aggregation for Cyclops inputs**: Before calling `Cyclops::convertToCyclopsData()` or `stats::predict()`, `CyclopsLinearMetaModel` sums any duplicate `(rowId, covariateId)` observations and drops zero entries, matching `toSparseMatrix()` COO semantics without mutating the caller-owned Andromeda store.
- **Local `renv` lockfile hygiene**: Per `AGENTS.md`, `OHDSI/Cyclops@develop` is installed into the active `renv` library for local development and testing without editing `renv.lock` unless explicitly requested.

## Language and Stack

- **Language**: R (>= 4.3.0)
- **Key packages**: `Cyclops (>= 4.0.2)` (`Remotes: OHDSI/Cyclops@develop`), `PatientLevelPrediction`, `FeatureExtraction`, `Andromeda`, `Matrix`, `R6`, `dplyr`, `rlang`, `ParallelLogger`, `stringr`, `withr`, `testthat (>= 3.0.0)`, `roxygen2`
- **Style conventions**: OHDSI HADES-aligned R — `camelCase` functions/arguments/variables, `PascalCase` R6/S4 classes and `R/*.R` filenames, tab indentation, explicit `pkg::fn()` qualification, `rlang::abort()` for errors, roxygen2 markdown docs, 1-to-1 `tests/testthat/test-<module>.R` layout

## File Layout

```
PatientLevelCausalEffect/
├── DESCRIPTION                                        (modify)
├── NAMESPACE                                          (modify — regenerated via devtools::document())
├── man/                                               (modify — regenerated via devtools::document())
├── R/
│   ├── CyclopsLinearMetaModel.R                       (new)
│   ├── GlmnetOutcomeModel.R                           (delete)
│   ├── LearnerBoundary.R                              (modify)
│   ├── LearnerSettings.R                              (modify)
│   ├── MetaModel.R                                    (modify)
│   ├── OutcomeModelFactory.R                          (modify)
│   └── PseudoPopulation.R                             (modify)
├── extras/
│   └── evaluateGlmnetCvSelection.R                    (delete)
├── tests/
│   └── testthat/
│       ├── test-cyclops-linear-meta-model.R           (new)
│       ├── test-glmnet-outcome-model.R                (delete)
│       ├── test-learner-boundary.R                    (modify)
│       ├── test-learner-settings.R                    (modify)
│       ├── test-meta-model.R                          (modify)
│       ├── test-outcome-model-factory.R               (modify)
│       ├── test-pseudo-population.R                   (modify)
│       ├── test-s-learner.R                           (modify)
│       ├── test-weights-model.R                       (modify)
│       └── test-x-learner.R                           (modify)
└── .project/
    └── overview.qmd                                   (modify)
```

## Module Specs

### `DESCRIPTION` — Modify

**Responsibility**: Declare package dependencies with `Cyclops (>= 4.0.2)` replacing `glmnet`.

**Changes**:
- Remove `glmnet` from `Imports`.
- Add `Cyclops (>= 4.0.2)` to `Imports` (alphabetical order, between `Andromeda` and `DatabaseConnector`).
- Add `Remotes:` section pointing to `OHDSI/Cyclops@develop`.

**New packages**: `Cyclops (>= 4.0.2)` (`Remotes: OHDSI/Cyclops@develop`).

---

### `R/CyclopsLinearMetaModel.R` — New

**Responsibility**: Internal R6 adapter that fits, persists, and scores continuous least-squares (`modelType = "ls"`) Cyclops models on `PlceData` for X-learner pseudo-outcome meta-models without mutating caller-owned stores.

**Exported functions**: none (internal module).

**Internal R6 class**:

#### `CyclopsLinearMetaModel` (`R6::R6Class`)

- **Private fields**:
  - `settings` (`LinearRegressionMetaModelSettings` or `NULL`)
  - `cyclopsModel` (`cyclopsFit` or `NULL`)
  - `featureSchema` (`PlceFeatureSchema` or `NULL`)
  - `fittedFeatures` (`list` from `captureOutcomeFeatures()`, or `NULL`)

- **Public methods**:

  1. `initialize(metaModelSettings)`
     - **Purpose**: Construct an unfitted adapter with validated Cyclops linear-regression settings.
     - **Args**:
       - `metaModelSettings` (`LinearRegressionMetaModelSettings`): Settings created by `createLinearRegressionMetaModelSettings()`.
     - **Returns**: Invisible `CyclopsLinearMetaModel` instance.
     - **Errors**: Aborts via `validateMetaModelSettings()` or if `!inherits(metaModelSettings, "LinearRegressionMetaModelSettings")`.

  2. `fit(data, population, outputDirectory, response)`
     - **Purpose**: Fit a least-squares Cyclops model on `response` aligned to `population$rowId`, persist `model.rds`, commit fitted state atomically, and return the raw `cyclopsFit`.
     - **Args**:
       - `data` (`PlceData`): Open, valid learner-prepared `PlceData`.
       - `population` (`data.frame`): Ordered data frame with unique `rowId` values present in `data@population`.
       - `outputDirectory` (`character`): Path to a new or empty directory where `model.rds` is saved.
       - `response` (`data.frame`): Data frame with exact columns `rowId` (`numeric`) and `value` (`numeric`, finite, no attributes).
     - **Returns**: `cyclopsFit` — raw model object returned by `Cyclops::fitCyclopsModel()`.
     - **Errors**: Aborts before creating `outputDirectory` for invalid `data`, invalid `population`, invalid `response`, temporal/aggregated `CovariateData`, non-finite or orphan covariates, or insufficient rows for cross-validation (`nrow(population) < fold` or `nrow(population) < minCVData` when `isTRUE(prior$useCrossValidation)`). Aborts if `outputDirectory` is invalid/non-empty, if `Cyclops::fitCyclopsModel()` does not return a converged `cyclopsFit` (`return_flag != "SUCCESS"` or non-finite coefficients), or if `saveRDS()` fails. Never alters prior fitted state on failure.
     - **Pseudocode**:
       ```
       1. Record start time and emit "outcome_model.fit.started" via logOutcomeModelEvent() with row_count.
       2. Inside tryCatch (on error: emit "outcome_model.fit.failed" and rethrow original error):
          a. Validate data with validatePlceData(data, purpose = "prediction").
          b. Validate population with validateOutcomeModelPredictionPopulation(data, population).
          c. Validate and align y <- validateContinuousModelResponse(response, population).
          d. Capture fittedFeatures <- captureOutcomeFeatures(data$covariateRef, data$analysisRef).
          e. Build validated covariates data.frame via extractCyclopsCovariates(
               data = data,
               population = population,
               featureSchema = fittedFeatures$schema
             ).
          f. Retrieve settings <- private$settings.
          g. If isTRUE(settings$prior$useCrossValidation):
             i. Check nrow(population) >= settings$control$fold and nrow(population) >= settings$control$minCVData;
                abort if insufficient rows.
          h. Validate/create outputDirectory via validateOutcomeModelOutputDirectory(outputDirectory).
          i. Construct outcomes <- data.frame(
               rowId = as.numeric(population$rowId),
               y = as.numeric(y),
               stringsAsFactors = FALSE
             ).
          j. Convert to Cyclops data via Cyclops::convertToCyclopsData(
               outcomes = outcomes,
               covariates = covariates,
               modelType = "ls",
               addIntercept = TRUE,
               checkRowIds = FALSE,
               normalize = NULL,
               quiet = TRUE
             ).
          k. Fit via Cyclops::fitCyclopsModel(
               cyclopsData = cyclopsData,
               prior = settings$prior,
               control = settings$control,
               forceNewObject = TRUE
             ).
          l. Validate fittedModel via validateFittedCyclopsModel(fittedModel):
             - inherits "cyclopsFit"
             - identical(fittedModel$return_flag, "SUCCESS")
             - stats::coef(fittedModel) is nonempty finite numeric with no NAs
          m. Save list(
               model = fittedModel,
               outcomeType = "continuous",
               featureSchema = fittedFeatures$schema,
               settings = settings
             ) to file.path(outputDirectory, "model.rds") via saveRDS().
          n. Commit private$cyclopsModel, private$featureSchema, and private$fittedFeatures.
          o. Emit "outcome_model.fit.completed" with row_count and elapsed_seconds.
          p. Return fittedModel.
       ```

  3. `predict(data, population)`
     - **Purpose**: Predict continuous conditional expectations for `population$rowId` in requested row order, enforcing feature schema and metadata alignment.
     - **Args**:
       - `data` (`PlceData`): Open, valid `PlceData`.
       - `population` (`data.frame`): Ordered data frame with unique `rowId` values present in `data@population`.
     - **Returns**: `numeric` vector of length `nrow(population)` containing finite predictions in `population$rowId` order.
     - **Errors**: Aborts if unfitted (`"Call fit() before predict()."`), if `data` or `population` is invalid, if feature metadata conflicts or a required absent feature has `missingMeansZero = "N"`, if covariates are non-finite or orphan, or if Cyclops predictions fail shape/finiteness/rowId checks.
     - **Pseudocode**:
       ```
       1. Record start time and emit "outcome_model.predict.started" with row_count.
       2. Inside tryCatch (on error: emit "outcome_model.predict.failed" and rethrow original error):
          a. Validate fitted state via validateFittedState(self$isFitted()).
          b. Validate data and population via validatePlceData(..., purpose = "prediction")
             and validateOutcomeModelPredictionPopulation(data, population).
          c. Capture predictionFeatures <- captureOutcomeFeatures(data$covariateRef, data$analysisRef).
          d. Enforce alignment via getPredictionFeatureAlignment(private$fittedFeatures, predictionFeatures).
          e. Extract and validate covariates via extractCyclopsCovariates(
               data = data,
               population = population,
               featureSchema = predictionFeatures$schema
             ).
          f. Filter covariates to rows with covariateId %in% private$featureSchema$covariateIds
             (silently dropping prediction-only features).
          g. Extract coefficients <- stats::coef(private$cyclopsModel).
          h. If length(coefficients) == 1L (intercept-only model):
             - Validate identical(names(coefficients), "(Intercept)") and finite scalar value.
             - Set predictions <- rep.int(as.numeric(coefficients[[1L]]), times = nrow(population)).
             Else:
             - Construct newOutcomes <- data.frame(
                 rowId = as.numeric(population$rowId),
                 stringsAsFactors = FALSE
               ).
             - Call rawPredictions <- stats::predict(
                 object = private$cyclopsModel,
                 newOutcomes = newOutcomes,
                 newCovariates = covariates
               ).
             - Reorder and validate via alignCyclopsPredictions(
                 predictions = rawPredictions,
                 requestedRowIds = population$rowId
               ).
          i. Validate finite numeric vector via validateOutcomeModelPredictions(
               predictions = predictions,
               rowIds = population$rowId,
               outcomeType = "continuous"
             ).
          j. Emit "outcome_model.predict.completed" with row_count and elapsed_seconds.
          k. Return predictions.
       ```

  4. `isFitted()`
     - **Purpose**: Report whether a complete successful fit is retained in memory.
     - **Returns**: `logical` scalar.

  5. `getSettings()`
     - **Purpose**: Return the configured `LinearRegressionMetaModelSettings`.
     - **Returns**: `LinearRegressionMetaModelSettings`.

**Internal helpers** (not exported):

#### `createLinearMetaModel(metaModelSettings)`
- **Purpose**: Internal factory helper returning `CyclopsLinearMetaModel$new(metaModelSettings = metaModelSettings)` (enables clean dependency mocking in `test-meta-model.R`).
- **Args**: `metaModelSettings` (`LinearRegressionMetaModelSettings`).
- **Returns**: `CyclopsLinearMetaModel`.

#### `extractCyclopsCovariates(data, population, featureSchema)`
- **Purpose**: Read and validate sparse COO covariates from `data` for `population$rowId` without mutating `data`.
- **Args**:
  - `data` (`PlceData`)
  - `population` (`data.frame` with `rowId`)
  - `featureSchema` (`PlceFeatureSchema`)
- **Returns**: `data.frame` with columns `rowId` (`numeric`), `covariateId` (`numeric`), `covariateValue` (`numeric`), filtered to `population$rowId`, with duplicate `(rowId, covariateId)` entries summed and zero values removed.
- **Errors**: Aborts if `data` is temporal or aggregated, if `covariates$covariateValue` has attributes/NAs/non-finite values, or if any `covariates$covariateId` is absent from `featureSchema$covariateIds`.
- **Pseudocode**:
  ```
  1. Reject temporal or aggregated CovariateData via FeatureExtraction::isTemporalCovariateData()
     and FeatureExtraction::isAggregatedCovariateData().
  2. Collect covariates <- collectTable(data$covariates).
  3. Validate covariates$covariateValue is plain numeric (no attributes), length == nrow(covariates),
     no NA, all finite.
  4. Validate all(covariates$covariateId %in% featureSchema$covariateIds); abort with
     "covariates$covariateId must occur in covariateRef$covariateId." otherwise.
  5. Filter rows to covariates$rowId %in% population$rowId.
  6. Keep only columns rowId, covariateId, covariateValue as plain numeric vectors.
  7. If nrow > 0L and anyDuplicated(covariates[, c("rowId", "covariateId")]) > 0L:
     sum covariateValue per (rowId, covariateId) via stats::aggregate().
  8. Drop rows where covariateValue == 0.
  9. Return data.frame(rowId, covariateId, covariateValue, stringsAsFactors = FALSE) with reset row names.
  ```

#### `validateFittedCyclopsModel(fittedModel)`
- **Purpose**: Confirm that `Cyclops::fitCyclopsModel()` returned a converged `cyclopsFit` with finite coefficients.
- **Args**: `fittedModel` (object returned by `Cyclops::fitCyclopsModel()`).
- **Returns**: Invisible `fittedModel`.
- **Errors**: Aborts with `"Cyclops fitting did not return a converged model."` if `!inherits(fittedModel, "cyclopsFit")`, `!identical(fittedModel$return_flag, "SUCCESS")`, or `stats::coef(fittedModel)` is not a nonempty finite numeric vector.

#### `alignCyclopsPredictions(predictions, requestedRowIds)`
- **Purpose**: Validate and reorder the named numeric vector returned by `stats::predict(cyclopsFit, ...)` to match `requestedRowIds`.
- **Args**:
  - `predictions` (named `numeric` vector returned by `predict.cyclopsFit`)
  - `requestedRowIds` (`numeric` vector of unique requested row IDs)
- **Returns**: Unnamed `numeric` vector of length `length(requestedRowIds)` in `requestedRowIds` order.
- **Errors**: Aborts with `"Cyclops predictions must contain one finite numeric result for every requested row."` if `predictions` is not a plain numeric vector of matching length, lacks valid unique numeric names, or does not cover every `requestedRowIds` entry.
- **Pseudocode**:
  ```
  1. Check is.numeric(predictions), is.null(dim(predictions)),
     length(predictions) == length(requestedRowIds), !is.null(names(predictions)).
  2. Parse predictionRowIds <- suppressWarnings(as.numeric(names(predictions))).
  3. Check !anyNA(predictionRowIds), all(is.finite(predictionRowIds)),
     all(predictionRowIds == floor(predictionRowIds)), !anyDuplicated(predictionRowIds).
  4. Match positions <- match(x = requestedRowIds, table = predictionRowIds).
  5. If anyNA(positions), abort.
  6. Return unname(as.numeric(predictions[positions])).
  ```

**Data structures**:
- Artifact persisted to `<outputDirectory>/model.rds`:
  ```
  list(
    model         = <cyclopsFit>,
    outcomeType   = "continuous",
    featureSchema = <PlceFeatureSchema>,
    settings      = <LinearRegressionMetaModelSettings>
  )
  ```

**Dependencies**: `R/FeatureAlignment.R`, `R/OutcomeModelUtilities.R`, `R/PlceDataClass.R` (`collectTable()`), `R/ValidationLogging.R`.

**New packages**: `Cyclops (>= 4.0.2)`.

---

### `R/GlmnetOutcomeModel.R` — Delete

**Responsibility**: Removed completely along with `glmnet` support.

---

### `R/LearnerSettings.R` — Modify

**Responsibility**: Define and validate learner, outcome-model, and meta-model settings without `glmnet`, exposing Cyclops `prior`/`control` on `createLinearRegressionMetaModelSettings()`.

**Changes**:

1. **Delete `createGlmnetOutcomeModelSettings()`** and its roxygen documentation.

2. **Modify `createLinearRegressionMetaModelSettings(prior = ..., control = ...)`** (exported):
   - **Purpose**: Create validated Cyclops least-squares settings for X-learner pseudo-outcome meta-models.
   - **Args**:
     - `prior` (`cyclopsPrior`, default `Cyclops::createPrior(priorType = "laplace", useCrossValidation = TRUE)`): Cyclops prior specification supporting `"none"`, `"laplace"`, `"normal"`, or `"elasticnet"`.
     - `control` (`cyclopsControl`, default `Cyclops::createControl(cvType = "auto", fold = 10L, seed = 1L, noiseLevel = "silent")`): Cyclops fitting and cross-validation control settings.
   - **Returns**: `LinearRegressionMetaModelSettings` / `MetaModelSettings` S3 list with exact fields `method = "linearRegression"`, `prior`, `control`.
   - **Errors**: Aborts via `validateMetaModelSettings()` when `prior` or `control` is invalid.

3. **Modify `validateMetaModelSettings(settings, argumentName = "metaModelSettings")`** (internal):
   - For `LinearRegressionMetaModelSettings`:
     - Update `requiredFields` from `c("method", "lambda", "nfolds", "seed")` to `c("method", "prior", "control")`.
     - Validate `prior <- settings[["prior"]]`:
       - Must be a `list` inheriting from `"cyclopsPrior"`.
       - `priorType <- prior[["priorType"]]` must be a nonempty character vector with no `NA`s where every element is in `c("none", "laplace", "normal", "elasticnet")`.
       - `useCv <- prior[["useCrossValidation"]]` must be a single non-NA logical.
       - If `isTRUE(useCv)` and `all(priorType == "none")`, abort (`"metaModelSettings$prior cannot enable useCrossValidation with priorType 'none'."`).
     - Validate `control <- settings[["control"]]`:
       - Must be a `list` inheriting from `"cyclopsControl"`.
       - If `isTRUE(useCv)`:
         - `control[["fold"]]` must satisfy `isWholeNumber(value, minimum = 2)`.
         - `control[["minCVData"]]` must satisfy `isWholeNumber(value, minimum = 1)`.
   - Keep `RandomForestMetaModelSettings` validation unchanged.

4. **Modify `validateOutcomeModelSettings(settings, argumentName = "outcomeModelSettings")`** (internal):
   - Remove all `GlmnetOutcomeModelSettings` / `"glmnet"` branches.
   - Require `is.list(settings)`, `inherits(settings, "OutcomeModelSettings")`, `inherits(settings, "PlpOutcomeModelSettings")`, exact class `c("PlpOutcomeModelSettings", "OutcomeModelSettings")` (rejecting unknown or ambiguous subclasses), `!anyDuplicated(names(settings))`, all required fields `c("backend", "modelSettings", "hyperParameterSettings")` present, `identical(settings[["backend"]], "plp")`, valid `modelSettings`, and valid `hyperParameterSettings`.

5. **Modify `validateBinaryOutcomeModelSettings(settings, argumentName)`** (internal):
   - Remove the `"glmnet"` `outcomeType` check; delegate directly to `validateOutcomeModelSettings(settings = settings, argumentName = argumentName)`.

6. **Update roxygen docs and `@examples`** on `createSLearnerSettings()`, `createTLearnerSettings()`, and `createXLearnerSettings()`:
   - Remove all references to native `glmnet`, `penalty.factor`, and `createGlmnetOutcomeModelSettings()`.
   - Update `@examples` in `createSLearnerSettings()` and `createTLearnerSettings()` to use `createPlpOutcomeModelSettings(modelSettings = PatientLevelPrediction::setLassoLogisticRegression())`.
   - Keep the PLP Ridge treatment-exemption documentation in `createSLearnerSettings()` `@details`.

**Dependencies**: `Cyclops`, `PatientLevelPrediction`, `R/ValidationLogging.R`.

---

### `R/OutcomeModelFactory.R` — Modify

**Responsibility**: Dispatch validated `PlpOutcomeModelSettings` to `PlpOutcomeModel`.

**Changes**:
- Remove the `GlmnetOutcomeModel$new(...)` fallback branch in `createOutcomeModel(outcomeModelSettings, treatmentCovariateId = NULL)`.
- After `validateOutcomeModelSettings()` and `validateTreatmentCovariateId()`, unconditionally return `PlpOutcomeModel$new(outcomeModelSettings = outcomeModelSettings, treatmentCovariateId = treatmentCovariateId)`.
- Retain `validateTreatmentCovariateId()` and `validateTreatmentCovariateFeature()` unchanged.

**Dependencies**: `R/LearnerSettings.R`, `R/PlpOutcomeModel.R`.

---

### `R/MetaModel.R` — Modify

**Responsibility**: Validate X-learner pseudo-outcome populations and delegate linear-regression fitting to `CyclopsLinearMetaModel`.

**Internal helper**:

#### `fitMetaModel(data, settings, population, outputDirectory)`
- **Purpose**: Fit a continuous Cyclops linear-regression pseudo-outcome meta-model for one treatment arm.
- **Args**:
  - `data` (`PlceData`): Open, valid `PlceData`.
  - `settings` (`LinearRegressionMetaModelSettings`): Validated Cyclops linear-regression settings.
  - `population` (`data.frame`): Nonempty data frame containing `rowId` and `pseudoOutcome` in `[-1, 1]`.
  - `outputDirectory` (`character`): Path to a new or empty directory for `model.rds`.
- **Returns**: `list(metaModel = <CyclopsLinearMetaModel>, fittedModel = <cyclopsFit>)`.
- **Errors**: Aborts before creating `outputDirectory` for invalid `settings`, invalid `data`, invalid `population`, or out-of-range/non-finite `pseudoOutcome`. Propagates `CyclopsLinearMetaModel$fit()` errors and aborts if `!isTRUE(metaModel$isFitted())`.
- **Pseudocode**:
  ```
  1. Validate settings via validateMetaModelSettings(settings = settings) and verify
     inherits(settings, "LinearRegressionMetaModelSettings").
  2. Validate data via validatePlceData(data = data, purpose = "prediction").
  3. Validate population is a nonempty data.frame containing rowId and pseudoOutcome,
     validate rowIds via validateOutcomeModelPopulationRowIds(), and validate
     population$pseudoOutcome is plain finite numeric in [-1, 1].
  4. Construct response <- data.frame(
       rowId = population$rowId,
       value = population$pseudoOutcome,
       stringsAsFactors = FALSE
     ).
  5. Construct metaModel <- createLinearMetaModel(metaModelSettings = settings).
  6. Call fittedModel <- metaModel$fit(
       data = data,
       population = population,
       outputDirectory = outputDirectory,
       response = response
     ).
  7. Verify isTRUE(metaModel$isFitted()); abort with
     "Meta-model adapter did not retain a fitted model." otherwise.
  8. Return list(metaModel = metaModel, fittedModel = fittedModel).
  ```
- **Removed logic**: Drops `toSparseMatrix()` `ncol < 2L` check, `createGlmnetOutcomeModelSettings()`, `createGlmnetFolds()`, and `createOutcomeModel()` call. Output directory validation happens inside `metaModel$fit()` right after input/CV-size validation so invalid inputs never create directories.

**Dependencies**: `R/CyclopsLinearMetaModel.R`, `R/LearnerSettings.R`, `R/OutcomeModelUtilities.R`, `R/ValidationLogging.R`.

---

### `R/PseudoPopulation.R` — Modify

**Responsibility**: Derive outcome-specific training rows and compute benefit-oriented pseudo-outcomes using fitted `PlpOutcomeModel` adapters.

**Changes**:
- Update roxygen `@param` docs for `targetOutcomeModel` and `comparatorOutcomeModel` to reference `PlpOutcomeModel` only.
- Replace the `isGlmnetModel == isPlpModel` check with:
  - Abort if `!inherits(x = outcomeModel, what = "PlpOutcomeModel")` with message `paste0(modelName, " must inherit from PlpOutcomeModel.")`.
  - Keep method checks (`isFitted`, `getSettings`, `predict`), `validateFittedState()`, `validateBinaryOutcomeModelSettings()`, and binary PLP `modelType == "binary"` check.

**Dependencies**: `R/LearnerSettings.R`, `R/OutcomeModelUtilities.R`, `R/TrainingPopulation.R`, `R/ValidationLogging.R`.

---

### `R/LearnerBoundary.R` — Modify

**Responsibility**: Public `createPlceLearner()` factory and `MetaLearner`/`SLearner`/`TLearner`/`XLearner` R6 classes.

**Changes**:
- Roxygen documentation only (no runtime logic changes needed):
  - In `createPlceLearner()` `@details`, replace `"Gaussian lasso meta-models"` with `"Cyclops linear-regression meta-models"`.
  - In `createPlceLearner()` `@examples`, replace `createGlmnetOutcomeModelSettings()` with `createPlpOutcomeModelSettings(modelSettings = PatientLevelPrediction::setLassoLogisticRegression())`.

**Dependencies**: unchanged.

---

### `extras/evaluateGlmnetCvSelection.R` — Delete

**Responsibility**: Removed completely per user confirmation (glmnet-only CV benchmark script).

---

### `tests/testthat/test-cyclops-linear-meta-model.R` — New

**Responsibility**: Comprehensive unit tests for `CyclopsLinearMetaModel`, `extractCyclopsCovariates()`, `validateFittedCyclopsModel()`, and `alignCyclopsPredictions()`.

**Test coverage**:
1. Construction validates `LinearRegressionMetaModelSettings`, rejects non-linear/malformed settings, starts unfitted, and `predict()` aborts with `"Call fit"` before fitting.
2. Real Cyclops `"ls"` fits with fixed variance (`"none"`, `"laplace"`, `"normal"`, `"elasticnet"` with `laplaceFraction = 0.5`) and cross-validation (`useCrossValidation = TRUE`, `cvType = "auto"`, `fold = 3L`, `minCVData = 3L`, `seed = 19L`):
   - Returns `cyclopsFit` with `return_flag == "SUCCESS"`.
   - Persists `model.rds` containing `model`, `outcomeType = "continuous"`, `featureSchema`, `settings`.
   - `predict()` matches direct `stats::predict()` in requested (non-sorted) `population$rowId` order, including large whole-number `rowId`s (e.g., `2^40 + 1`).
   - Reloading `model.rds` via `readRDS()` and calling `stats::predict()` produces identical predictions.
   - Repeated CV fits with the same `seed` are deterministic.
   - Caller's `PlceData` (covariates, covariateRef, analysisRef, population, outcomes) and `population` are completely unmutated.
3. Edge-case covariate designs:
   - 1-covariate design fits and predicts accurately.
   - 0-covariate (intercept-only) design fits and predicts constant mean without triggering Cyclops's `2:1` slice bug.
   - Duplicate `(rowId, covariateId)` rows are summed consistently with `toSparseMatrix()`.
4. Feature alignment at prediction time:
   - Reordered `covariateRef`, extra prediction-only covariates (ignored), absent fitted covariates with `missingMeansZero = "Y"` (treated as 0), empty prediction covariates (intercept prediction).
   - Conflicting `conceptId`/`analysisId`/`analysisRef` metadata or absent fitted feature with `missingMeansZero = "N"` aborts.
   - Orphan `covariates$covariateId` or non-finite `covariateValue` aborts.
5. Precondition and failure handling:
   - Insufficient rows for CV (`nrow < fold` or `nrow < minCVData`) aborts before creating `outputDirectory`.
   - Non-converged `cyclopsFit` (`return_flag = "MAX_ITERATIONS"` or `NA` coefficient via mock) aborts without writing `model.rds` or mutating prior fitted state.
   - Fit failure, save failure (obstructed `model.rds` path), and predict failure preserve prior fitted state, propagate primary errors even when `logPlceEvent()` fails, and emit `outcome_model.{fit,predict}.{started,completed,failed}` events.

---

### `tests/testthat/test-glmnet-outcome-model.R` — Delete

**Responsibility**: Removed along with `R/GlmnetOutcomeModel.R`.

---

### Existing `tests/testthat/test-*.R` — Modify

**Responsibility**: Remove all `glmnet` dependencies from unit tests and exercise the PLP + Cyclops contracts end to end.

**File-by-file changes**:
- **`tests/testthat/test-learner-settings.R`**:
  - Remove tests for `createGlmnetOutcomeModelSettings()` and legacy `lambdaSelection`.
  - Update S-, T-, and X-learner settings tests to construct `PlpOutcomeModelSettings` and Cyclops `LinearRegressionMetaModelSettings`.
  - Rewrite linear-regression meta-model settings tests to verify default `prior`/`control`, custom `prior`/`control` (`"none"`, `"laplace"`, `"normal"`, `"elasticnet"`), and rejection of invalid `prior` (wrong class, unsupported `priorType`, `useCrossValidation = TRUE` with `"none"`), invalid `control` (wrong class, `fold < 2`, `minCVData < 1` under CV), missing/extra/duplicate fields, and reordered fields.
- **`tests/testthat/test-outcome-model-factory.R`**:
  - Remove `GlmnetOutcomeModel` and `GlmnetOutcomeModelSettings` branches; verify `PlpOutcomeModel` dispatch, `treatmentCovariateId` forwarding/validation, and malformed `OutcomeModelSettings` rejection.
- **`tests/testthat/test-meta-model.R`**:
  - Update fixtures/tests for `CyclopsLinearMetaModel` and `cyclopsFit`: fixed-variance fit + prediction order + non-mutation, CV fit (`fold = 3L`, `minCVData = 3L`), 1-covariate fit succeeding (replacing old `"at least two"` error assertion), invalid `settings`/`population`/`data`/`outputDirectory` failing before directory creation, retained-state check mocking `createLinearMetaModel`, and backend error propagation mocking `Cyclops::fitCyclopsModel`.
- **`tests/testthat/test-pseudo-population.R`**:
  - Use `PlpOutcomeModel` fixtures exclusively; verify non-`PlpOutcomeModel` objects (including raw `plpModel`, `cyclopsFit`, or an object classed `"GlmnetOutcomeModel"`) are rejected.
- **`tests/testthat/test-weights-model.R`**:
  - Replace `createGlmnetOutcomeModelSettings()` with `createPlpOutcomeModelSettings()`, update mocked adapter class from `"GlmnetOutcomeModel"`/`"glmnet"` to `"PlpOutcomeModel"`/`"plpModel"`, remove the real `glmnet` persistence test, and test persistence failure by mocking `PatientLevelPrediction::savePlpModel`.
- **`tests/testthat/test-learner-boundary.R`**:
  - Replace `createGlmnetOutcomeModelSettings()` and `createLinearRegressionMetaModelSettings(lambda = 0.1)` with PLP + Cyclops settings, and adapt corrupted-settings assertions to PLP fields (`modelSettings`, `backend`) and Cyclops meta-model fields (`prior`, `control`).
- **`tests/testthat/test-s-learner.R`**:
  - Remove the real `glmnet` S-learner test (`makeSLearnerGlmnetData()` and `"glmnet S-learner retains a nonzero treatment effect and ordered PLCE"`).
  - Update `"SLearner supplies the treatment ID to every backend adapter"` to test PLP outcome settings (e.g., `setRidgeRegression()` and `setLassoLogisticRegression()`).
- **`tests/testthat/test-x-learner.R`**:
  - Update `makeXLearnerTestSettings()` to use `createPlpOutcomeModelSettings()` and Cyclops `createLinearRegressionMetaModelSettings()`.
  - Update mocked adapters in `mockXLearnerDependencies()` to `"PlpOutcomeModel"`/`"plpModel"` (arms & weights) and `"CyclopsLinearMetaModel"`/`"cyclopsFit"` (meta-models).
  - Replace `"XLearner fits and persists all glmnet model components"` with a real end-to-end PLP + Cyclops X-learner integration test using a synthetic dataset sized for PLP `splitData(nfold = 3)` and Cyclops `"ls"` (e.g., 40 rows per arm with balanced outcomes and `PatientLevelPrediction::setLassoLogisticRegression()` + `createLinearRegressionMetaModelSettings(prior = Cyclops::createPrior("laplace", variance = 1, useCrossValidation = FALSE))`), verifying persisted artifacts (`target/model`, `comparator/model`, `weights/model`, `target-meta/model.rds`, `comparator-meta/model.rds`), raw `plpModel` + `cyclopsFit` classes in `learner$getModel()`, prediction schema alignment (extra/absent features), requested row order, `plce` formula, and non-mutation of `PlceData`.

---

### `.project/overview.qmd` — Modify

**Responsibility**: Keep the project source-of-truth overview accurate per `AGENTS.md`.

**Changes**:
- Remove mentions of `GlmnetOutcomeModel`, `createGlmnetOutcomeModelSettings()`, `extras/evaluateGlmnetCvSelection.R`, `lambda.1se`/`lambda.min`, and the glmnet `>= 2 columns` restriction.
- Document PLP-only binary outcome models (`PlpOutcomeModel`), the new `CyclopsLinearMetaModel` (`R/CyclopsLinearMetaModel.R`) for X-learner `"ls"` meta-models (`target-meta/model.rds`, `comparator-meta/model.rds`), and the updated `createLinearRegressionMetaModelSettings(prior, control)` signature.
- Update the exported symbol count (10 functions and `PlceData`) and codebase map table accordingly.

## Data Flow

```
createLinearRegressionMetaModelSettings(prior, control)   [R/LearnerSettings.R]
        │  LinearRegressionMetaModelSettings (S3: method, prior, control)
        ▼
XLearner$fit(data, outputDirectory)                       [R/LearnerBoundary.R]
        ├── target/comparator arms ──► createOutcomeModel() ──► PlpOutcomeModel  [R/OutcomeModelFactory.R, R/PlpOutcomeModel.R]
        ├── propensity weights     ──► fitWeightsModel()    ──► PlpOutcomeModel  [R/WeightsModel.R]
        ├── pseudo-outcomes        ──► generatePseudoPopulation()                [R/PseudoPopulation.R]
        │       data.frame(rowId, treatment, outcomeCount, ..., pseudoOutcome)
        ▼
fitMetaModel(data, settings, armPseudoPop, armMetaDir)    [R/MetaModel.R]
        │  response = data.frame(rowId, value = pseudoOutcome)
        ▼
CyclopsLinearMetaModel$fit(...)                           [R/CyclopsLinearMetaModel.R]
        │  extractCyclopsCovariates() -> Cyclops::convertToCyclopsData(modelType = "ls", normalize = NULL)
        │  -> Cyclops::fitCyclopsModel(prior, control) -> saveRDS(model.rds)
        ▼
CyclopsLinearMetaModel$predict(data, population)          [R/CyclopsLinearMetaModel.R]
        │  getPredictionFeatureAlignment() -> extractCyclopsCovariates() -> filter to fitted IDs
        │  -> stats::predict(cyclopsFit, ...) [or intercept-only short-circuit]
        │  -> alignCyclopsPredictions() [reordered to population$rowId]
        ▼
XLearner$predict(data, population)                        [R/LearnerBoundary.R]
        │  data.frame(rowId, tau_0, tau_1, weight, plce = weight * tau_0 + (1 - weight) * tau_1)
```

## Execution Checklist

1. [ ] Update `DESCRIPTION`: remove `glmnet` from `Imports`, add `Cyclops (>= 4.0.2)` to `Imports`, and add `Remotes: OHDSI/Cyclops@develop`.
2. [ ] Install `OHDSI/Cyclops@develop` into the active `renv` library (without modifying `renv.lock`) and verify `packageVersion("Cyclops") >= "4.0.2"`.
3. [ ] Create `R/CyclopsLinearMetaModel.R` implementing `CyclopsLinearMetaModel`, `createLinearMetaModel()`, `extractCyclopsCovariates()`, `validateFittedCyclopsModel()`, and `alignCyclopsPredictions()`.
4. [ ] Update `R/LearnerSettings.R`: remove `createGlmnetOutcomeModelSettings()`, update `createLinearRegressionMetaModelSettings(prior, control)`, update `validateMetaModelSettings()`, `validateOutcomeModelSettings()`, `validateBinaryOutcomeModelSettings()`, and roxygen docs/examples.
5. [ ] Update `R/OutcomeModelFactory.R` to dispatch exclusively to `PlpOutcomeModel`.
6. [ ] Update `R/MetaModel.R` to delegate to `createLinearMetaModel()` / `CyclopsLinearMetaModel` and remove glmnet-specific checks.
7. [ ] Update `R/PseudoPopulation.R` to require `PlpOutcomeModel` only and update roxygen docs.
8. [ ] Update `R/LearnerBoundary.R` roxygen `@details` and `@examples` to remove glmnet references.
9. [ ] Delete `R/GlmnetOutcomeModel.R`, `extras/evaluateGlmnetCvSelection.R`, and `tests/testthat/test-glmnet-outcome-model.R`.
10. [ ] Create `tests/testthat/test-cyclops-linear-meta-model.R` covering fixed/CV fits, all supported priors, 0/1/multi-covariate designs, duplicate triplet summation, `model.rds` reload prediction, feature alignment, row-order preservation, convergence checks, failure rollback, and logging hygiene.
11. [ ] Update existing test files: `test-learner-settings.R`, `test-outcome-model-factory.R`, `test-meta-model.R`, `test-pseudo-population.R`, `test-weights-model.R`, `test-learner-boundary.R`, `test-s-learner.R`, and `test-x-learner.R` (including end-to-end PLP + Cyclops X-learner test).
12. [ ] Run `devtools::document()` to regenerate `NAMESPACE` and `man/` and confirm `glmnet` and `createGlmnetOutcomeModelSettings` no longer appear anywhere in exports, imports, or docs.
13. [ ] Update `.project/overview.qmd` to reflect the PLP-only outcome model architecture, `CyclopsLinearMetaModel`, updated exports, and removal of `glmnet`.
14. [ ] Run `devtools::test()` and confirm the entire test suite passes.
15. [ ] Run `devtools::check()` and confirm zero errors, zero warnings, and no unexpected notes.
