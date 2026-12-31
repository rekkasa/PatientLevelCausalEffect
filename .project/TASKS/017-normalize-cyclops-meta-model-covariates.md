# Code Implementation Plan

## Overview

Implement Fix 2 from `report.md` by adding consistent, adapter-managed covariate normalization across `fit()` and `predict()` in `CyclopsLinearMetaModel`, controlled by a new `normalize` setting (`"max"` default, `"stdev"`, or `"none"`) on `createLinearRegressionMetaModelSettings()`. To avoid `Cyclops 4.0.2`'s `predict.cyclopsFit()` bug (where `convertToCyclopsData(..., normalize != NULL)` fits on scaled features while `stats::predict(fit, newOutcomes, newCovariates)` multiplies unrescaled `coef(fit)` directly against raw `newCovariates`), `CyclopsLinearMetaModel` computes per-`covariateId` training-arm scales in pure R, divides post-dedup sparse COO covariates by those scales before calling `Cyclops::convertToCyclopsData(..., normalize = NULL)`, persists `featureScales` in memory and in `model.rds`, and reapplies the exact training scales before calling `stats::predict()` at prediction time. The change modifies `R/LearnerSettings.R`, `R/CyclopsLinearMetaModel.R`, regenerated `man/createLinearRegressionMetaModelSettings.Rd`, unit and integration tests in `tests/testthat/`, and agent-facing package docs under `.project/`. Scope is strictly limited to `LinearRegressionMetaModelSettings` and `CyclopsLinearMetaModel`; `PlpOutcomeModel`, `SLearner`, `TLearner`, `RandomForestMetaModelSettings`, and `XLearner$predict()` domain clamping (Fix 1, which remains mandatory) are untouched.

## Assumptions

- **Adapter-managed scaling with `Cyclops::convertToCyclopsData(..., normalize = NULL)` over Cyclops built-in normalization**: Empirical inspection of `Cyclops 4.0.2` confirms that `Cyclops:::predict.cyclopsFit()` uses `coef(object)` (`rescale = FALSE`) without normalizing `newCovariates`, silently mis-scaling new-data predictions whenever Cyclops's built-in `normalize` is non-`NULL`. Computing and applying scales inside `CyclopsLinearMetaModel` keeps `stats::predict()` intact, preserves existing mocked `stats::predict` unit tests, keeps sparsity (`0 -> 0`), and provides exact, transparent pure-R control over edge cases.
- **Explicit `normalize` option on `createLinearRegressionMetaModelSettings()` defaulting to `"max"`**: Adding `normalize = "max"` with allowed scalar values `c("max", "stdev", "none")` resolves mixed-scale regularization parity out of the box (matching OHDSI `FeatureExtraction::tidyCovariateData(normalize = TRUE)` sparsity semantics, improved to `max(abs(x))` so negative values neither flip sign nor divide by zero), gives callers `"stdev"` for heavy-tailed count covariates where a single training outlier compresses `max_abs`, and preserves `"none"` as an explicit opt-out for pre-normalized data, raw-unit fixed-variance priors, or raw `stats::predict(artifact$model, ...)` compatibility.
- **Indicator handling and sparse population SD formula under `normalize = "stdev"`**: To avoid inflating rare OMOP `0/1` indicators by `1 / sqrt(p * (1 - p))`, any covariate whose observed non-zero training values are all equal to `1` (`all(vals == 1)`) keeps `scale = 1`, matching `Cyclops`'s non-indicator normalization convention. For all other covariates, `"stdev"` computes the sparse population standard deviation over all `N = nrow(population)` training-arm rows (including the `N - n_nz` implicit zeros) using the overflow-safe scaled two-pass identity `u = vals / maxAbs`, `sd = maxAbs * sqrt((sum((u - meanU)^2) + (N - n_nz) * meanU^2) / N)`. If a non-indicator covariate is constant across all `N` rows (`sd == 0`, including `N == 1`), `scale` falls back to `maxAbs` (or `1` if `maxAbs == 0`) so division by zero never occurs and positive column rescaling remains invariant.
- **Scaled-space coefficients on `learner$getModel()` and `model.rds$model`**: When `normalize != "none"`, the raw `cyclopsFit` returned by `XLearner$getModel()` (`targetMeta`, `comparatorMeta`) and saved in `model.rds$model` holds coefficients on the scaled covariate space, and `model.rds$featureScales` stores the accompanying `(covariateId, scale)` table. Direct callers invoking `stats::predict(readRDS("model.rds")$model, newOutcomes, newCovariates)` must divide `newCovariates$covariateValue` by `artifact$featureScales` first (or fit with `normalize = "none"`). `CyclopsLinearMetaModel$predict()` and `XLearner$predict()` apply `private$featureScales` automatically.
- **Self-documenting `featureScales` table schema**: When `normalize %in% c("max", "stdev")`, `featureScales` records one row per distinct `covariateId` observed with at least one non-zero entry in the training arm (including binary `0/1` covariates with `scale = 1`), sorted ascending by numeric `covariateId`. When `normalize == "none"` or the training arm has zero non-zero covariate entries, `featureScales` is an empty 0-row `data.frame(covariateId = numeric(), scale = numeric(), stringsAsFactors = FALSE)`. Fitted covariates absent from `featureScales` (all-zero in the training arm) implicitly use `scale = 1` at prediction time.
- **`PlpOutcomeModel` preprocessing is out of scope**: `PlpOutcomeModel` delegates to `PatientLevelPrediction::fitPlp()`, which owns its own preprocessing pipeline and spans S-, T-, and X-learner binary models. Unifying preprocessing across `PlpOutcomeModel` is deferred to a separate task.
- **Fix 1 clamping remains mandatory**: Covariate normalization improves numerical conditioning and regularization parity, reducing out-of-`[-1, 1]` extrapolation frequency, but an unconstrained identity-link linear model can still extrapolate outside `[-1, 1]`. `XLearner$predict()` clamping from Task `016` remains unchanged.
- **No new operational log events or dependencies**: Normalization is a deterministic fit/predict data transform; no new `ParallelLogger` events, allowlist keys, or package dependencies are added.

## Language and Stack

- **Language**: R (>= 4.3.0)
- **Key packages**: `R6`, `Cyclops (>= 4.0.2)`, `rlang`, `stringr`, `FeatureExtraction`, `Andromeda`, `withr`, `testthat (>= 3.0.0)`, `roxygen2` (no new dependencies)
- **Style conventions**: OHDSI HADES R style — `camelCase` functions/arguments/variables, `PascalCase` R6/S4 classes and `R/*.R` filenames, literal tab indentation, `<-` assignment, braces on all `if`/`else` blocks, named arguments for multi-argument non-variadic calls, explicit `pkg::fn()` qualification, `stringr::str_c()` for string assembly, `rlang::abort()` for errors, `<= 100`-character line target, no `as.character()` coercion of large numeric `covariateId`/`rowId` values

## File Layout

```
PatientLevelCausalEffect/
├── R/
│   ├── CyclopsLinearMetaModel.R                 (modify)
│   └── LearnerSettings.R                        (modify)
├── man/
│   └── createLinearRegressionMetaModelSettings.Rd (modify — regenerated via devtools::document())
├── tests/
│   └── testthat/
│       ├── test-cyclops-linear-meta-model.R     (modify)
│       ├── test-learner-settings.R              (modify)
│       ├── test-meta-model.R                    (modify)
│       └── test-x-learner.R                     (modify)
└── .project/
    ├── ARCHITECTURE.md                          (modify)
    ├── DECISIONS.md                             (modify)
    └── SYMBOLS.md                               (modify — regenerated via r-package-overview if present)
```

## Module Specs

### `R/LearnerSettings.R` — Modify

**Responsibility**: Expose and validate the `normalize` scaling mode on `LinearRegressionMetaModelSettings` so callers can select `"max"` (default), `"stdev"`, or `"none"` and invalid values fail fast at the public boundary.

**Exported functions**:

#### `createLinearRegressionMetaModelSettings(prior = Cyclops::createPrior(priorType = "laplace", useCrossValidation = TRUE), control = Cyclops::createControl(cvType = "auto", fold = 10L, seed = 1L, noiseLevel = "silent"), normalize = "max")`

- **Purpose**: Construct and validate a `LinearRegressionMetaModelSettings` specification for Cyclops least-squares X-learner meta-models.
- **Args**:
  - `prior` (`cyclopsPrior`, default `Cyclops::createPrior(priorType = "laplace", useCrossValidation = TRUE)`): Cyclops prior object with `priorType` in `c("none", "laplace", "normal", "elasticnet")`.
  - `control` (`cyclopsControl`, default `Cyclops::createControl(cvType = "auto", fold = 10L, seed = 1L, noiseLevel = "silent")`): Cyclops control object.
  - `normalize` (`character(1L)`, default `"max"`): Per-covariate scaling mode applied consistently across `fit()` and `predict()` inside `CyclopsLinearMetaModel`. Allowed values are `"max"` (divide each covariate by its training-arm `max(abs(covariateValue))`, preserving sparsity and leaving binary `0/1` features at scale `1`), `"stdev"` (divide each non-indicator covariate by its training-arm population standard deviation across all `nrow(population)` rows including implicit zeros, keeping binary `0/1` indicators at scale `1`), and `"none"` (disable scaling).
- **Returns**: S3 list of class `c("LinearRegressionMetaModelSettings", "MetaModelSettings")` with exact fields `method = "linearRegression"`, `prior`, `control`, and `normalize`.
- **Errors**:
  - Delegates validation to `validateMetaModelSettings()`; aborts with `"metaModelSettings$normalize is invalid."` when `normalize` is not a single non-`NA` character value in `c("max", "stdev", "none")` (no partial matching).
  - Existing `prior` and `control` validation errors remain unchanged.
- **Changes**:
  - Add `normalize = "max"` parameter to `createLinearRegressionMetaModelSettings()`.
  - Add `normalize = normalize` to the `.Data` list passed to `structure()`.
  - Update roxygen2 `@param normalize` and add `@details` explaining the three normalization modes, that scaling happens inside `CyclopsLinearMetaModel` before `Cyclops::convertToCyclopsData(..., normalize = NULL)` and is persisted in `model.rds$featureScales`, that raw `cyclopsFit` coefficients returned by `learner$getModel()` / `model.rds$model` live on the scaled space when `normalize != "none"`, and that `XLearner$predict()` still clamps finite linear extrapolations to `[-1, 1]`.

**Internal helpers** (not exported):

#### `validateMetaModelSettings(settings, argumentName = "metaModelSettings")`

- **Purpose**: Validate S3 class, exact field schema, and field values of `LinearRegressionMetaModelSettings` and `RandomForestMetaModelSettings`.
- **Args**:
  - `settings` (`list`): Candidate meta-model settings object.
  - `argumentName` (`character(1L)`, default `"metaModelSettings"`): Caller argument name used in error messages.
- **Returns**: Invisibly returns `settings`.
- **Errors**: Aborts with `paste0(argumentName, "$normalize is invalid.")` when `normalize` is invalid, or `paste0(argumentName, " must contain exactly the required fields without duplicate names.")` when `normalize` is missing or duplicated.
- **Changes**:
  - Update `requiredFields` for `isLinearRegression` to `c("method", "prior", "control", "normalize")`.
  - Inside `if (isLinearRegression)`, after validating `control`, validate `normalize`:
    ```
    1. Check that settings[["normalize"]] passes isCharacterScalar() and belongs to
       c("max", "stdev", "none").
    2. If not, call abortInvalidField(field = "normalize").
    ```

**Dependencies**: `Cyclops`, `rlang` (unchanged).

**New packages**: none.

---

### `R/CyclopsLinearMetaModel.R` — Modify

**Responsibility**: Compute per-`covariateId` training-arm scaling factors, apply them consistently to sparse COO covariates during `fit()` and `predict()`, persist `featureScales` in memory and in `model.rds`, and preserve fit atomicity and caller `PlceData` immutability.

**Exported functions**: none (internal adapter module).

**Internal helpers** (not exported):

#### `validateCyclopsFeatureScales(featureScales)`

- **Purpose**: Validate the schema and numerical invariants of a `featureScales` data frame before applying it to COO covariates.
- **Args**:
  - `featureScales` (`data.frame`): Table with columns `covariateId` and `scale`.
- **Returns**: Invisibly returns `featureScales`.
- **Errors**: Aborts with `"featureScales must contain unique covariateId values and positive finite scales."` if:
  - `!is.data.frame(featureScales)` or `!identical(names(featureScales), c("covariateId", "scale"))`;
  - `featureScales$covariateId` is not an unidimensional base-R numeric vector (rejecting `integer64`), contains `NA`/non-finite/non-whole values, or has duplicates;
  - `featureScales$scale` is not an unidimensional base-R numeric vector (rejecting `integer64`), contains `NA`/non-finite values, or has any value `<= 0`.

#### `computeCyclopsFeatureScales(covariates, populationRowCount, normalize)`

- **Purpose**: Compute deterministic, sparsity-preserving per-`covariateId` scaling factors from post-dedup non-zero training COO covariates without coercing numeric `covariateId` values to character.
- **Args**:
  - `covariates` (`data.frame`): Post-`extractCyclopsCovariates()` data frame with finite non-zero numeric columns `rowId`, `covariateId`, and `covariateValue`.
  - `populationRowCount` (`numeric(1L)` / `integer(1L)`): Total number of rows in the training-arm `population` (`>= 1`).
  - `normalize` (`character(1L)`): One of `"max"`, `"stdev"`, or `"none"`.
- **Returns**: `data.frame` with columns `covariateId` (`numeric`, unique, sorted ascending) and `scale` (`numeric`, strictly positive finite `> 0`), `stringsAsFactors = FALSE`, `rownames = NULL`. Returns a 0-row data frame when `normalize == "none"` or `nrow(covariates) == 0L`.
- **Errors**:
  - Aborts with `"normalize must be one of max, stdev, or none."` if `normalize` is invalid.
  - Aborts with `"populationRowCount must be a positive whole number."` if `populationRowCount` is not a finite whole scalar `>= 1`.
  - Aborts with `"Covariate entries exceed populationRowCount for a covariate."` if any `covariateId` has more than `populationRowCount` rows (defensive guard against malformed non-deduplicated inputs).
  - Aborts with `"Computed feature scales must be positive finite numeric values."` if any computed scale is `NA`, non-finite, or `<= 0`.
- **Pseudocode**:
  ```
  1. Validate normalize is a length-1 non-NA character in c("max", "stdev", "none")
     and populationRowCount is a finite whole numeric scalar >= 1.
  2. Define emptyScales <- data.frame(covariateId = numeric(), scale = numeric(),
     stringsAsFactors = FALSE).
  3. If normalize == "none" or nrow(covariates) == 0L, return emptyScales.
  4. Sort covariates by numeric covariateId:
     a. ord <- order(covariates$covariateId)
     b. sortedIds <- as.numeric(covariates$covariateId[ord])
     c. sortedValues <- as.numeric(covariates$covariateValue[ord])
  5. Identify contiguous runs per distinct covariateId:
     a. nEntries <- length(sortedIds)
     b. runStarts <- which(c(TRUE, sortedIds[-1L] != sortedIds[-nEntries]))
     c. runEnds <- c(runStarts[-1L] - 1L, nEntries)
     d. uniqueIds <- sortedIds[runStarts]
  6. Preallocate scales <- numeric(length(uniqueIds)) and N <- as.numeric(populationRowCount).
  7. For each group k in seq_along(uniqueIds):
     a. Extract vals <- sortedValues[runStarts[[k]]:runEnds[[k]]].
     b. Compute maxAbs <- max(abs(vals)).
     c. If normalize == "max":
        - Set scales[[k]] <- if (is.finite(maxAbs) && maxAbs > 0) maxAbs else 1.
     d. Else (normalize == "stdev"):
        - If all(vals == 1):
          Set scales[[k]] <- 1 (binary 0/1 indicator remains unscaled).
        - Else:
          i.   Check length(vals) <= N; abort if exceeded.
          ii.  Compute overflow-safe normalized values u <- vals / maxAbs.
          iii. Compute meanU <- sum(u) / N.
          iv.  Compute nZero <- N - length(u).
          v.   Compute sumSqU <- sum((u - meanU)^2) + nZero * (meanU^2).
          vi.  Compute sdVal <- maxAbs * sqrt(sumSqU / N).
          vii. Set scales[[k]] <- if (is.finite(sdVal) && sdVal > 0) sdVal
               else if (is.finite(maxAbs) && maxAbs > 0) maxAbs else 1.
  8. Verify !anyNA(scales) && all(is.finite(scales)) && all(scales > 0); abort otherwise.
  9. Return data.frame(covariateId = uniqueIds, scale = scales, stringsAsFactors = FALSE).
  ```

#### `applyCyclopsFeatureScales(covariates, featureScales)`

- **Purpose**: Divide sparse COO `covariates$covariateValue` by stored per-`covariateId` training scales while leaving unmatched or unit-scale entries untouched, guarding against non-finite overflow, and dropping entries that underflow to zero.
- **Args**:
  - `covariates` (`data.frame`): Sparse COO data frame with columns `rowId`, `covariateId`, `covariateValue`.
  - `featureScales` (`data.frame`): Validated `(covariateId, scale)` data frame produced by `computeCyclopsFeatureScales()`.
- **Returns**: `data.frame` with columns `rowId`, `covariateId`, `covariateValue` (`stringsAsFactors = FALSE`, `rownames = NULL`) containing finite non-zero scaled values.
- **Errors**:
  - Delegates `featureScales` checks to `validateCyclopsFeatureScales()`.
  - Aborts with `"Scaled covariates$covariateValue must contain finite numeric values."` if scaling produces any `NA`, `NaN`, or `±Inf`.
- **Pseudocode**:
  ```
  1. Call validateCyclopsFeatureScales(featureScales = featureScales).
  2. If nrow(covariates) == 0L or nrow(featureScales) == 0L:
     Reset rownames(covariates) <- NULL and return covariates unchanged.
  3. Look up positions <- match(x = covariates$covariateId, table = featureScales$covariateId).
  4. Identify matched <- !is.na(positions).
  5. If any(matched):
     a. matchedScales <- featureScales$scale[positions[matched]]
     b. needsDivision <- matchedScales != 1
     c. If any(needsDivision):
        i.   targetRows <- which(matched)[needsDivision]
        ii.  scaledValues <- covariates$covariateValue
        iii. scaledValues[targetRows] <- scaledValues[targetRows] / matchedScales[needsDivision]
        iv.  If anyNA(scaledValues) || !all(is.finite(scaledValues)):
             abort("Scaled covariates$covariateValue must contain finite numeric values.")
        v.   covariates$covariateValue <- scaledValues
        vi.  nonZero <- covariates$covariateValue != 0
        vii. If any(!nonZero):
             covariates <- covariates[nonZero, , drop = FALSE]
  6. Reset rownames(covariates) <- NULL and return covariates.
  ```

**Internal R6 class modifications** (`CyclopsLinearMetaModel`):

- **Private fields**: Add `featureScales = NULL` alongside `settings`, `cyclopsModel`, `featureSchema`, and `fittedFeatures`.
- **`fit(data, population, outputDirectory, response)` changes**:
  ```
  1. [Unchanged] Validate data, population, response, capture fittedFeatures,
     extract deduplicated non-zero COO covariates via extractCyclopsCovariates(),
     enforce CV fold/minCVData preconditions, and validate outputDirectory.
  2. Compute training-arm scales:
     featureScales <- computeCyclopsFeatureScales(
       covariates = covariates,
       populationRowCount = nrow(population),
       normalize = settings$normalize
     )
  3. Apply scales to training covariates:
     scaledCovariates <- applyCyclopsFeatureScales(
       covariates = covariates,
       featureScales = featureScales
     )
  4. Build Cyclops data using scaledCovariates with normalize = NULL:
     cyclopsData <- Cyclops::convertToCyclopsData(
       outcomes = outcomes,
       covariates = scaledCovariates,
       modelType = "ls",
       addIntercept = TRUE,
       checkRowIds = FALSE,
       normalize = NULL,
       quiet = TRUE
     )
  5. [Unchanged] Fit via Cyclops::fitCyclopsModel() and validate via
     validateFittedCyclopsModel().
  6. Persist artifact to file.path(outputDirectory, "model.rds") with exact names:
     list(
       model = fittedModel,
       outcomeType = "continuous",
       featureSchema = fittedFeatures$schema,
       featureScales = featureScales,
       settings = settings
     )
  7. Atomically commit in-memory state after saveRDS() succeeds:
     private$cyclopsModel <- fittedModel
     private$featureSchema <- fittedFeatures$schema
     private$fittedFeatures <- fittedFeatures
     private$featureScales <- featureScales
  ```
- **`predict(data, population)` changes**:
  ```
  1. [Unchanged] Validate fitted state, data, population, capture predictionFeatures,
     check schema compatibility via getPredictionFeatureAlignment(), extract COO
     covariates via extractCyclopsCovariates(), and filter to
     private$featureSchema$covariateIds.
  2. Scale prediction covariates with stored training scales:
     covariates <- applyCyclopsFeatureScales(
       covariates = covariates,
       featureScales = private$featureScales
     )
  3. [Unchanged] Short-circuit intercept-only models (length(coefficients) == 1L)
     or call stats::predict(private$cyclopsModel, newOutcomes, newCovariates = covariates),
     align via alignCyclopsPredictions(), validate via validateOutcomeModelPredictions(),
     log completion, and return predictions.
  ```
- **`isFitted()` changes**:
  - Return `!is.null(private$cyclopsModel) && !is.null(private$featureSchema) && !is.null(private$fittedFeatures) && !is.null(private$featureScales)`.
- **New public method `getFeatureScales()`**:
  - **Purpose**: Return the fitted training-arm scaling table for inspection and testing.
  - **Args**: none.
  - **Returns**: `data.frame` (`covariateId`, `scale`) retained in `private$featureScales`.
  - **Errors**: Aborts via `validateFittedState(isFitted = self$isFitted())` (`"Call fit() before predict()."` — matching `getModel()`/`predict()` fitted-state guard) if unfitted.

**Data structures**:

- **`featureScales` (`data.frame`)**:
  - `covariateId` (`numeric`): Unique finite whole-number covariate IDs sorted ascending.
  - `scale` (`numeric`): Strictly positive finite scaling divisors (`> 0`).
- **`model.rds` artifact (`list`)**:
  - `model`: Converged `cyclopsFit` object (coefficients on scaled feature space when `settings$normalize != "none"`).
  - `outcomeType`: `"continuous"`.
  - `featureSchema`: `PlceFeatureSchema` object.
  - `featureScales`: `data.frame(covariateId, scale)` described above.
  - `settings`: Validated `LinearRegressionMetaModelSettings` object (including `normalize`).

**Dependencies**: `R/LearnerSettings.R` (`validateMetaModelSettings`), `R/FeatureAlignment.R` (`captureOutcomeFeatures`, `getPredictionFeatureAlignment`), `R/OutcomeModelUtilities.R`, `R/ValidationLogging.R`, `Cyclops`, `FeatureExtraction`, `R6`, `rlang`, `stats`.

**New packages**: none.

---

### `man/createLinearRegressionMetaModelSettings.Rd` — Modify

**Responsibility**: Installed manual page for `createLinearRegressionMetaModelSettings()`, synchronized with `R/LearnerSettings.R` roxygen2 comments.

**Changes**: Regenerated via `devtools::document()` (never hand-edited) so `\usage{}`, `\arguments{}`, and `\details{}` reflect `normalize = "max"` and its scaling/artifact semantics.

---

### `tests/testthat/test-learner-settings.R` — Modify

**Responsibility**: Verify `createLinearRegressionMetaModelSettings()` and `validateMetaModelSettings()` accept `"max"`, `"stdev"`, and `"none"` and reject malformed `normalize` values or missing fields.

**Changes**:
1. Update `"linear-regression meta-model settings preserve their Cyclops contract"`:
   - Expect `normalize = "max"` in the default `createLinearRegressionMetaModelSettings()` structure.
   - Verify explicit `normalize = "max"`, `normalize = "stdev"`, and `normalize = "none"` are preserved identically across custom priors/controls.
   - Assert invalid `normalize` values (`NULL`, `NA_character_`, `""`, `"m"`, `"median"`, `"q95"`, `c("max", "none")`, `1`, `TRUE`, `matrix("max", nrow = 1L, ncol = 1L)`) abort with `"metaModelSettings\\$normalize is invalid"`.
2. Update `"meta-model validation rejects malformed mutable settings"`:
   - Update field-reordering check to `settings[c("control", "normalize", "method", "prior")]`.
   - Add `missingNormalize` (`settings$normalize <- NULL`) and `invalidNormalize` (`settings$normalize <- "median"`) to the rejected cases.

---

### `tests/testthat/test-cyclops-linear-meta-model.R` — Modify

**Responsibility**: Update existing artifact/prediction assertions for `featureScales` and add comprehensive unit and regression tests for normalization math, fit/predict consistency, scale invariance, and reload semantics.

**Changes**:
1. Update helper `directCyclopsPredict(fittedModel, data, population, featureScales = NULL)` to apply `PatientLevelCausalEffect:::applyCyclopsFeatureScales(covariates = covariates, featureScales = featureScales)` when `!is.null(featureScales)`.
2. Update `"CyclopsLinearMetaModel fits all fixed-variance priors and persists model.rds"`:
   - Expect `names(artifact)` to be `c("model", "outcomeType", "featureSchema", "featureScales", "settings")`.
   - Assert `artifact$featureScales` matches `model$getFeatureScales()` and passes `directCyclopsPredict(..., featureScales = artifact$featureScales)` as well as in-sample `alignCyclopsPredictions(stats::predict(fitted), fixture$population$rowId)` (tolerance `1e-10`).
   - Also verify `normalize = "none"` stores a 0-row `featureScales` table and matches unscaled `directCyclopsPredict(fittedModel = artifact$model, data = fixture$data, population = fixture$population, featureScales = NULL)` verbatim.
3. Update `"CyclopsLinearMetaModel handles 1-covariate, 0-covariate, and duplicate triplet designs"`:
   - Pass `featureScales = oneModel$getFeatureScales()` to `directCyclopsPredict()` for the 1-covariate check.
   - Verify the 0-covariate fit stores a 0-row `featureScales` data frame (`nrow(zeroModel$getFeatureScales()) == 0L`) and remains fitted.
4. Add unit test `"computeCyclopsFeatureScales and applyCyclopsFeatureScales handle modes and edge cases"`:
   - Verify `"none"` and empty COO inputs return 0-row `data.frame(covariateId = numeric(), scale = numeric())`.
   - Verify `"max"` on mixed covariates (`0/1` binary -> `scale = 1`, negative continuous `[-20, 15]` -> `scale = 20`, large positive `[80, 220]` -> `scale = 220`, large `> 2^31` `covariateId = 4.48e11 + 1` preserved without precision loss).
   - Verify `"stdev"` keeps `0/1` binary indicators at `scale = 1`, matches exact analytical population SD over `N` rows (including implicit zeros) for continuous and sparse count covariates, falls back to `maxAbs` for constant non-binary columns (`sd == 0`) and `N = 1`, and stays finite for very large values (`1e200`, overflow safety).
   - Verify `applyCyclopsFeatureScales()` leaves unmatched `covariateId`s and `scale == 1` covariates unchanged, drops entries that underflow to `0` (e.g., `1e-310 / 1e100`), aborts on overflow to `Inf` (e.g., `1e308 / 1e-10`), and rejects malformed `featureScales` (`scale <= 0`, `NA`, duplicate `covariateId`, `integer64`, wrong columns).
5. Add regression test `"CyclopsLinearMetaModel normalizes mixed-scale covariates consistently across fit and predict"`:
   - Construct a mixed-scale `PlceData` fixture combining:
     - `covariateId = 101`: binary `0/1` indicator;
     - `covariateId = 102`: continuous measurement (`sbp` in `[80, 220]`);
     - `covariateId = 103`: right-skewed sparse count (`0` to `50`, with implicit zeros);
     - `covariateId = 104`: negative/signed continuous covariate (`[-20, 15]`).
   - For each mode in `c("max", "stdev", "none")` and regularized priors (`laplace` fixed-variance, `normal` fixed-variance, `laplace` CV with fixed seed):
     - Fit on training rows and assert `model$predict(trainData, trainPop)` matches in-sample `alignCyclopsPredictions(stats::predict(fittedModel), trainPop$rowId)` within `1e-10`.
     - Verify `readRDS(file.path(outputDirectory, "model.rds"))$featureScales` equals `model$getFeatureScales()` and `directCyclopsPredict(artifact$model, testData, testPop, featureScales = artifact$featureScales)` equals `model$predict(testData, testPop)` within `1e-10`.
   - **Scale-invariance test**: Multiply `covariateId = 102` and `covariateId = 103` by `100` in both training and test `PlceData`. Assert:
     - Under `normalize = "max"` and `normalize = "stdev"` (with `laplace` and `normal` fixed-variance priors), predictions on test rows match the unscaled-input predictions within `1e-6` and `featureScales$scale` for IDs `102`/`103` increased by exact factor `100`.
     - Under `normalize = "none"`, predictions change materially (proving the invariance test is non-vacuous).
   - **Caller immutability**: Assert training and prediction `PlceData` Andromeda tables are identical before and after fit/predict.
6. Update `"CyclopsLinearMetaModel preserves prior fitted state on failures and emits lifecycle events"`:
   - Assert `model$getFeatureScales()` also remains equal to the initial fit's scales after failed refitting (e.g., non-convergence, `saveRDS` error).

---

### `tests/testthat/test-meta-model.R` — Modify

**Responsibility**: Keep `fitMetaModel()` artifact and direct-prediction checks synchronized with `featureScales` while preserving the existing out-of-`[-1, 1]` linear extrapolation check.

**Changes**:
- In `"fitMetaModel fits an ordered continuous Cyclops linear model"`:
  - Assert `artifact$featureScales` is a `data.frame` with columns `c("covariateId", "scale")` and expected training-arm `max_abs` scales (`12` for `covariateId = 101`, `max(abs(sin(1:12)))` for `covariateId = 102`).
  - Pass scaled COO covariates (`PatientLevelCausalEffect:::applyCyclopsFeatureScales(..., featureScales = artifact$featureScales)`) into the direct `stats::predict(result$fittedModel, ...)` check, and also verify exact agreement with in-sample `alignCyclopsPredictions(stats::predict(result$fittedModel), fixture$population$rowId)`.
  - Keep the existing `covariateValue = 100` extrapolation check unchanged (still produces finite values outside `[-1, 1]`).

---

### `tests/testthat/test-x-learner.R` — Modify

**Responsibility**: Verify end-to-end `XLearner` fitting, prediction, artifact persistence, and `PlceData` immutability with normalized mixed-scale covariates across both `"max"` and `"stdev"` modes.

**Changes**:
- Add an integration test `"XLearner normalizes mixed-scale meta-model covariates and persists arm featureScales"`:
  - Build a synthetic `PlceData` based on `makeXLearnerIntegrationData(rowsPerArm = 100L)` augmented with mixed-scale covariates (e.g., rescale `101` to `[80, 220]` and add a `0/1` binary covariate `103`).
  - Fit an `XLearner` with `createLinearRegressionMetaModelSettings(normalize = "max")` and another with `normalize = "stdev"`.
  - Verify both `target-meta/model.rds` and `comparator-meta/model.rds` persist arm-specific `featureScales` tables with `scale == 1` for binary covariate `103` and `scale > 1` for rescaled covariate `101`.
  - Verify `learner$predict()` returns finite `tau_0`, `tau_1`, `plce` in `[-1, 1]` and `weight` in `[0, 1]`, and leaves caller `PlceData` unmutated.

---

### `.project/ARCHITECTURE.md`, `.project/DECISIONS.md`, and `.project/SYMBOLS.md` — Modify

**Responsibility**: Keep agent-facing architecture, rationale, and symbol index synchronized with the updated `createLinearRegressionMetaModelSettings()` signature and `CyclopsLinearMetaModel` scaling contract (per `AGENTS.md`).

**Changes**:
- **`.project/ARCHITECTURE.md`**:
  - Under `## Invariants & constraints` (**Outcome & CV requirements**), update the `CyclopsLinearMetaModel` bullet to note that `CyclopsLinearMetaModel` applies adapter-managed per-`covariateId` scaling (`normalize = "max"` default, `"stdev"`, or `"none"`) before `Cyclops::convertToCyclopsData(..., normalize = NULL)`, persists `featureScales` in `model.rds`, and reapplies training scales during prediction.
- **`.project/DECISIONS.md`**:
  - Under `## Design decisions` (**PLP-only binary models and Cyclops `"ls"` for X-learner meta-models**), record adapter-managed covariate scaling (`"max"` / `"stdev"` / `"none"`), the `Cyclops 4.0.2` `predict.cyclopsFit` unrescaled-coefficient gotcha, the `featureScales` artifact contract, and the trade-off that raw `cyclopsFit` coefficients in `getModel()`/`model.rds$model` live on the scaled feature space when `normalize != "none"`.
  - Under `## What changed and why`, prepend a dated entry summarizing Fix 2 and referencing `.project/TASKS/017-normalize-cyclops-meta-model-covariates.md`.
- **`.project/SYMBOLS.md`**:
  - Refresh via the `r-package-overview` skill (per `AGENTS.md`, since the exported signature of `createLinearRegressionMetaModelSettings()` changed).

## Data Flow

```
LearnerSettings.R :: createLinearRegressionMetaModelSettings(prior, control, normalize = "max")
  └─> validateMetaModelSettings() [checks exact fields + normalize in c("max", "stdev", "none")]
        ↓
CyclopsLinearMetaModel$fit(data, population, outputDirectory, response)
  ├─> extractCyclopsCovariates()        ──> deduplicated finite non-zero COO data.frame
  ├─> computeCyclopsFeatureScales()     ──> featureScales data.frame(covariateId, scale)
  ├─> applyCyclopsFeatureScales()       ──> scaled COO covariates (0 -> 0 preserved)
  ├─> Cyclops::convertToCyclopsData(..., normalize = NULL)
  ├─> Cyclops::fitCyclopsModel()        ──> converged cyclopsFit (scaled coefficient space)
  ├─> saveRDS(list(model, outcomeType, featureSchema, featureScales, settings), "model.rds")
  └─> atomic commit to private$cyclopsModel, featureSchema, fittedFeatures, featureScales
        ↓
CyclopsLinearMetaModel$predict(data, population)
  ├─> getPredictionFeatureAlignment()   ──> validates metadata & missingMeansZero
  ├─> extractCyclopsCovariates() + filter to private$featureSchema$covariateIds
  ├─> applyCyclopsFeatureScales(..., featureScales = private$featureScales)
  ├─> intercept-only guard OR stats::predict(private$cyclopsModel, newOutcomes, newCovariates)
  └─> alignCyclopsPredictions() -> validateOutcomeModelPredictions()
        ↓
XLearner$predict() [Fix 1 clamping to [-1, 1] still applied before propensity weighting]
```

## Execution Checklist

1. [ ] Add `normalize = "max"` argument, list field, and roxygen2 documentation (`@param normalize`, `@details`) to `createLinearRegressionMetaModelSettings()` in `R/LearnerSettings.R`.
2. [ ] Update `validateMetaModelSettings()` in `R/LearnerSettings.R` to require `"normalize"` in `LinearRegressionMetaModelSettings` and validate scalar membership in `c("max", "stdev", "none")`.
3. [ ] Add internal helpers `validateCyclopsFeatureScales()`, `computeCyclopsFeatureScales()`, and `applyCyclopsFeatureScales()` (sorted-run numeric grouping, overflow-safe sparse population SD, binary indicator preservation, zero-SD fallback, underflow drop, overflow abort) to `R/CyclopsLinearMetaModel.R`.
4. [ ] Update `CyclopsLinearMetaModel` in `R/CyclopsLinearMetaModel.R` to store `private$featureScales`, compute and apply training scales in `fit()` before `Cyclops::convertToCyclopsData(..., normalize = NULL)`, persist `featureScales` in `model.rds`, atomically commit `private$featureScales`, apply `private$featureScales` in `predict()`, require `!is.null(private$featureScales)` in `isFitted()`, and expose `getFeatureScales()`.
5. [ ] Run `devtools::document()` and confirm `man/createLinearRegressionMetaModelSettings.Rd` updates cleanly with no unexpected `NAMESPACE` diffs.
6. [ ] Update `tests/testthat/test-learner-settings.R` to cover default `normalize = "max"`, explicit `"max"`/`"stdev"`/`"none"`, invalid `normalize` values, and mutable-settings validation (`missingNormalize`, reordered fields).
7. [ ] Update existing tests in `tests/testthat/test-cyclops-linear-meta-model.R` (`directCyclopsPredict`, `names(artifact)`, 1-covariate, 0-covariate, refit failure preservation) and add unit tests for `computeCyclopsFeatureScales()`/`applyCyclopsFeatureScales()` plus mixed-scale fit/predict consistency, scale-invariance (`100x`), reload contract, and `PlceData` immutability regression tests.
8. [ ] Update `tests/testthat/test-meta-model.R` to verify `artifact$featureScales` and scaled direct `stats::predict()` agreement alongside in-sample `stats::predict(result$fittedModel)`.
9. [ ] Add an `XLearner` mixed-scale normalization integration test to `tests/testthat/test-x-learner.R` verifying arm-specific `featureScales` persistence in `target-meta/model.rds` and `comparator-meta/model.rds`.
10. [ ] Update `.project/ARCHITECTURE.md`, `.project/DECISIONS.md`, and refresh `.project/SYMBOLS.md` (via `r-package-overview`) to document the new `normalize` parameter and `CyclopsLinearMetaModel` scaling/artifact contract.
11. [ ] Run `devtools::test()` and `devtools::check()` (or `R CMD check`) to verify all tests pass with 0 failures and 0 unexpected warnings, and inspect `git diff` for HADES style compliance.
