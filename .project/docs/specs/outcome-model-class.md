# Class: `PlpOutcomeModel`

**Status:** Approved

## Purpose

`PlpOutcomeModel` is an internal R6 adapter around `PatientLevelPrediction`
(PLP). One instance owns one binary outcome-risk model and is responsible for:

- converting learner-prepared `PlceData` and population objects into
  PLP-compatible structures;
- fitting one PLP model;
- retaining the fitted model and its fitted covariate reference;
- generating ordered binary-outcome risk predictions.

The class does not implement S- or T-learner semantics.

## Signature

```r
PlpOutcomeModel$new(
  modelSettings,
  hyperParameterSettings = NULL
)
```

### Public methods

```r
model$fit(data, population, outputDirectory)

model$predictRisk(data, population)

model$isFitted()

model$getSettings()
```

The class is internal and is not exported.

## Inputs

### `initialize()`

#### `modelSettings`

A complete PLP `"modelSettings"` object configuring a binary outcome model.

It must:

- inherit from `"modelSettings"`;
- contain the components required by PLP;
- declare `modelType = "binary"`.

Survival models, including Cox proportional-hazards models, are not supported.

#### `hyperParameterSettings`

Either:

- `NULL`, meaning use PLP's default hyperparameter settings; or
- an object inheriting from `"hyperparameterSettings"`, forwarded unchanged to
  PLP.

### `fit()`

#### `data`

A valid learner-prepared `PlceData` object.

The enclosing learner prepares this object without modifying the caller-owned
original:

- an S-learner adds the treatment feature and any explicitly requested
  treatment-covariate interactions;
- a T-learner supplies ordinary covariates, with arm selection represented by
  the training population.

`PlpOutcomeModel` does not decide which interactions to create or which
treatment arm to select.

#### `population`

A data frame containing:

- `rowId`
- `treatment`
- `outcomeCount`
- `timeAtRisk`
- `daysToEvent`
- `survivalTime`

Requirements:

- `rowId` values are unique, finite, nonmissing whole-number numeric values.
- Every `rowId` references a row in `data`.
- `outcomeCount` contains only `0` and `1`.
- Both outcome classes occur.
- `treatment` contains only `0` and `1`.
- Both treatment arms are not required because a T-learner model receives one
  arm.
- Time-at-risk and event-time values satisfy the established training-population
  contract.

Population derivation is not this class's responsibility.

#### `outputDirectory`

One nonmissing, nonempty character path selected by the enclosing learner.

- A missing directory is created.
- An existing empty directory may be used.
- An existing populated directory causes an error before fitting.
- Separate outcome models must receive separate directories.

PLP uses this directory for its fitting artifacts. Persisting and reloading a
complete fitted PatientLevelCausalEffect learner across R sessions remains out of scope.

### `predictRisk()`

#### `data`

A valid learner-prepared `PlceData` object containing the features under which
risk should be predicted.

Its covariate reference is aligned to the fitted feature schema:

- Prediction-only covariate IDs are dropped because the fitted model has no
  coefficient for them.
- A fitted ID absent from the prediction reference contributes an implicit
  zero unless its fitted analysis declares `missingMeansZero = "N"`.
- When metadata is unavailable, including for ID-only references, the existing
  sparse-zero convention applies.
- Shared covariate and analysis metadata must not conflict where both sides
  provide a value.

Alignment does not rewrite recorded values; existing backend value validation
still applies. An empty prediction reference is valid and contributes no
features. Callers must supply data extracted with compatible covariate
definitions and encodings; alignment cannot prove feature availability at
another site.

#### `population`

A data frame containing a unique `rowId` for every requested prediction.

Each `rowId` must reference a row in `data`. Extra columns may be used when
required by PLP, but prediction does not require observed outcomes.

## Output

### `initialize()`

A new, unfitted `PlpOutcomeModel` instance.

### `fit()`

On success:

- returns the fitted object inheriting from `"plpModel"`;
- retains that model internally;
- retains the fitted covariate reference and training feature schema;
- retains the training `riskWindowEnd` as the binary model's prediction
  horizon;
- makes `isFitted()` return `TRUE`.

A later successful fit replaces the retained state.

If fitting fails, any previously fitted model, fitted covariate reference,
feature schema, and prediction horizon remain unchanged.

### `predictRisk()`

Returns a numeric vector containing one predicted binary-outcome probability
for each row of `population`, in exactly the order of `population$rowId`.

Every result must be:

- nonmissing;
- finite;
- within `[0, 1]`.

Invalid PLP predictions cause an error.

### `isFitted()`

Returns one nonmissing logical value:

- `FALSE` before the first successful fit;
- `TRUE` after a successful fit.

### `getSettings()`

Returns a list containing:

- `modelSettings`
- `hyperParameterSettings`

## Dependencies

### Project dependencies

- `PlceData`
- `validateModelSettings()`
- `validateHyperparameterSettings()`
- training-population validation
- `validatePlceData()`
- `captureOutcomeFeatures()`
- `getPredictionFeatureAlignment()`
- `projectPlpCovariates()`
- row-ID and probability validation
- `logCateEvent()`

### External dependencies

- `R6`
- `PatientLevelPrediction`
- `ParallelLogger`

The implementation targets the project's locked PLP version and uses PLP's
fitting and prediction interfaces.

## Behavior

### Construction

1. Validate `modelSettings`.
2. Reject non-binary model settings.
3. Validate non-`NULL` `hyperParameterSettings`.
4. Store the settings privately.
5. Initialize the fitted model, fitted reference, feature schema, and
   prediction horizon to `NULL`.

### Fitting

1. Validate `data`, `population`, and `outputDirectory`.
2. Reject a populated output directory before calling PLP.
3. Create `outputDirectory` if necessary.
4. Confirm that population row IDs belong to `data`.
5. Convert the learner-prepared data and population into PLP training
   structures.
6. Capture the ordered covariate and analysis references.
7. Use PLP's default hyperparameter settings when the configured value is
   `NULL`; otherwise forward the configured object unchanged.
8. Fit the binary PLP model using `outputDirectory`.
9. Only after PLP succeeds, replace the retained model, fitted reference,
   schema, and training horizon.
10. Return the fitted PLP model directly.

The supplied `PlceData` and population must not be modified.

### Prediction

1. Error if the adapter is not fitted.
2. Validate prediction data and row IDs.
3. Capture the prediction covariate and analysis references.
4. Compute alignment against the retained fitted reference:
   - reject conflicting available metadata;
   - reject an absent fitted feature whose analysis declares
     `missingMeansZero = "N"`.
5. Reject observed covariate IDs that are absent from the prediction
   covariate reference.
6. Convert the prepared inputs into PLP prediction structures.
7. If the ID sets differ, replace the private copy's references with the fitted
   references and filter its sparse covariate rows to fitted IDs in DuckDB.
8. Predict using the `riskWindowEnd` retained from training.
9. Align PLP results to the exact order of `population$rowId`.
10. Validate the resulting probabilities.
11. Return the numeric probability vector.

Because the supported model is binary, callers cannot request a different
prediction time point. Different risk horizons require separately configured
and fitted learners.

### Repeated fitting

- A successful refit replaces the current in-memory fitted state.
- Each fit requires a new or empty output directory.
- A failed refit preserves the last successful fitted state.
- Failure may leave a newly created output directory or partial PLP artifacts,
  but these are not treated as valid fitted state.

### Logging

The adapter logs fitting and prediction start, success, and failure through the
package's existing `ParallelLogger` integration.

It:

- uses the caller-configured logger;
- does not configure appenders;
- does not change global logger state;
- permits PLP to use the same logger;
- logs only sanitized operational metadata, such as row counts and elapsed
  time;
- does not log row IDs, covariate values, model contents, or other sensitive
  data.

Logging failure must not replace the primary fitting or prediction result or
error.

## Tests

### Construction

- Accept valid binary `modelSettings`.
- Accept valid explicit hyperparameter settings.
- Interpret `NULL` as PLP's default hyperparameter settings.
- Reject incomplete or incorrectly classed model settings.
- Reject non-binary model settings, including Cox models.
- Reject invalid non-`NULL` hyperparameter settings.
- Begin in an unfitted state.
- Return the configured settings from `getSettings()`.

### Fitting

- Accept valid prepared `PlceData` and a valid two-arm S-learner population.
- Accept a valid single-arm T-learner population.
- Reject a population missing required columns.
- Reject duplicate, missing, invalid, or unmatched row IDs.
- Reject invalid outcome labels or a population lacking one outcome class.
- Reject invalid time-at-risk or event-time relationships.
- Create a missing output directory.
- Accept an existing empty output directory.
- Reject an existing populated output directory before invoking PLP.
- Forward explicit hyperparameter settings unchanged.
- Use PLP defaults when hyperparameter settings are `NULL`.
- Return and retain the fitted `"plpModel"`.
- Capture the fitted covariate and analysis references plus the risk horizon.
- Leave caller-owned inputs unchanged.
- Replace fitted state after a successful refit.
- Preserve prior fitted state after a failed refit.

### Prediction

- Reject prediction before successful fitting.
- Accept prediction data with an identical feature reference.
- Accept a valid same-definition cohort whose reference has extra IDs; drop
  prediction-only IDs.
- Accept absent fitted IDs as implicit zeros when their analyses permit zero.
- Reject an absent fitted ID whose analysis declares `missingMeansZero = "N"`.
- Accept an empty prediction reference of eligible fitted IDs.
- Reject conflicting shared covariate or analysis metadata.
- Reject observed covariate IDs absent from the prediction reference.
- Reject duplicate, missing, invalid, or unmatched row IDs.
- Pass the retained training risk horizon to PLP.
- Return one probability per requested row.
- Restore the exact requested row order when PLP returns another order.
- Reject missing, non-finite, or out-of-range predictions.
- Leave prediction inputs unchanged.
- Close the private PLP copy after success or failure.

### Logging

- Emit fitting and prediction lifecycle events.
- Emit failure events when validation or PLP fails.
- Exclude row-level and model-content data from events.
- Do not create or modify global logger configuration.
- Preserve the primary result or error if logging itself fails.

## Out of scope

- Deriving the outcome-specific training population.
- Selecting treatment arms.
- Creating treatment features or treatment-covariate interactions.
- Choosing learner-level output-directory names.
- Combining models into S- or T-learner estimates.
- Calculating `mu0`, `mu1`, or CATE.
- Survival modeling, including Cox proportional-hazards models.
- Prediction at arbitrary time points.
- Propensity models, diagnostics, uncertainty estimates, or plots.
- Saving and reloading complete fitted PatientLevelCausalEffect learners across R sessions.

---

## Confirmed decisions

- The canonical class name is `PlpOutcomeModel`.
- The class is internal and represents exactly one binary outcome model.
- It accepts learner-prepared `PlceData`.
- S-/T-learner feature semantics remain outside the adapter.
- It retains and directly returns the fitted PLP model.
- The enclosing learner supplies a distinct output directory.
- Populated output directories are rejected.
- Prediction returns ordered, validated probabilities.
- Prediction aligns changed feature references to the fitted schema.
- The model's training risk window defines its fixed binary prediction horizon.
- Failed refitting preserves the previous successful state.
- Logging uses the existing caller-configured infrastructure.

## Remaining limitations

There are no unresolved public-contract decisions. PLP-specific metadata and
internal analysis identifiers can be chosen during implementation, provided
they do not alter this interface or behavior.

## Preliminary implementation batch outline

**Status:** Preliminary - not an approved implementation batch

### Objective

Implement the internal `PlpOutcomeModel` R6 adapter for binary PLP fitting and
risk prediction.

### Referenced specification

`.project/docs/specs/plp-outcome-model-class.md`

### Expected dependencies

- Existing `PlceData`, validation, feature-schema, population, and logging
  utilities
- `PatientLevelPrediction`
- `ParallelLogger`
- `R6`

### Likely authorized files

- `R/PlpOutcomeModel.R`
- `tests/testthat/test-plp-outcome-model.R`
- Possibly package-loading or test-helper files if PLP calls require controlled
  test doubles

### Likely constraints

- No exported API.
- No mutation of caller-owned `PlceData`.
- Binary PLP models only.
- Prediction alignment through fitted covariate and analysis references.
- Atomic replacement of fitted state.
- No global logger configuration.
- No automatic overwrite of existing artifacts.

### Candidate acceptance criteria

- All constructor, fitting, prediction, state, directory, schema, and logging
  tests pass.
- PLP receives correctly converted data and settings.
- Predictions are aligned and validated.
- Failed refits preserve prior usable state.
- Package checks continue to pass.
