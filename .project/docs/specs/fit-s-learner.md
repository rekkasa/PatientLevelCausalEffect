# Function: `SLearner$fit()`

**Status:** Approved

## Purpose

Extend the configured R6 `SLearner` with fitting, counterfactual risk
prediction, fitted-model access, and fitted-state reporting.

The learner fits one binary PLP outcome model across both treatment arms, using
treatment as a covariate. It predicts:

- `mu0`: comparator risk;
- `mu1`: target-treatment risk;
- `cate = mu0 - mu1`.

Positive CATE represents reduced adverse-outcome risk under target treatment.

## Signature

```r
learner$fit(data, outputDirectory)

learner$predict(data, population)

learner$getModel()

learner$isFitted()
```

Internal helper:

```r
setTreatment(data, setTo)
```

Settings and `outcomeId` come from `learner$getSettings()`. There is no
standalone `fitSLearner()` or `trainSLearner()` function.

## Inputs

### `fit(data, outputDirectory)`

#### `data`

An open, valid `PlceData` object.

It must:

- satisfy the training `PlceData` contract;
- contain both treatment arms;
- contain the outcome configured in the learner settings;
- not already contain the reserved treatment covariate or metadata.

The caller retains ownership. Fitting must not modify or close it.

#### `outputDirectory`

One nonmissing, nonempty character path serving as the learner-run directory.

- A missing directory is created.
- An existing empty directory is accepted.
- An existing populated directory is rejected.
- Every refit requires a different new or empty directory.

The loadable PLP model is saved under:

```text
<outputDirectory>/model
```

### `predict(data, population)`

#### `data`

An open, valid `PlceData` object with a covariate-ID schema compatible with the
training data before treatment preparation.

Its observed treatment assignments and outcome records are not used to
calculate predictions. It must not already contain the reserved treatment
covariate.

Because the current `PlceData` class structurally includes treatment and
outcome tables, those tables must still satisfy its general validity contract.

#### `population`

A data frame containing a `rowId` column.

Requirements:

- row IDs are nonmissing, finite, unique whole-number numeric values;
- every row ID references a row in `data`;
- at least one row is requested;
- additional columns are permitted but ignored.

Observed treatment, outcome, or time-at-risk columns are not required.

### `setTreatment(data, setTo)`

#### `data`

An open, valid, treatment-prepared `PlceData` object containing the canonical
treatment feature:

- covariate ID `999`;
- analysis ID `999`;
- name `"Treatment"`.

#### `setTo`

One nonmissing whole-number numeric value equal to `0` or `1`.

## Output

### `fit()`

On success:

- invisibly returns the same `SLearner` object;
- makes `isFitted()` return `TRUE`;
- retains the fitted `PlpOutcomeModel` adapter internally;
- retains the raw fitted `"plpModel"` for `getModel()`;
- saves the raw PLP model under `<outputDirectory>/model`.

### `predict()`

Returns a new data frame with exactly these columns:

| Column | Meaning |
|---|---|
| `rowId` | Requested row identifier |
| `mu0` | Predicted comparator risk |
| `mu1` | Predicted target-treatment risk |
| `cate` | `mu0 - mu1` |

Rows appear in exactly the same order as `population$rowId`.

`mu0` and `mu1` are finite probabilities in `[0, 1]`. `cate` is finite and
lies within `[-1, 1]`.

### `getModel()`

After successful fitting, returns the raw object inheriting from `"plpModel"`.

Before successful fitting, it raises an error instructing the user to call
`fit()`.

The returned model can be inspected with compatible PatientLevelPrediction
functionality. It may also be loaded from disk using:

```r
PatientLevelPrediction::loadPlpModel(
  file.path(outputDirectory, "model")
)
```

### `isFitted()`

Returns one nonmissing logical value:

- `FALSE` before the first completely successful fit;
- `TRUE` after fitting and model persistence both succeed.

### `setTreatment()`

Returns a new open `PlceData` object backed by an independent store. The
supplied object remains unchanged and open.

The caller owns the returned object and must close it.

## Dependencies

### Project dependencies

- `SLearner` and `MetaLearner`
- `SLearnerSettings`
- `validateLearnerSettings()`
- `validatePlceData()`
- `deriveTrainingPopulation()`
- `addTreatmentAsCovariate()`
- `PlpOutcomeModel`
- `validateProbabilities()`
- `validateFittedState()`
- `copyPlceData()`
- `logCateEvent()`

### External dependencies

- `PatientLevelPrediction`
- `Andromeda`
- `FeatureExtraction`
- `R6`
- `ParallelLogger`

## Behavior

### Fitting

1. Validate the stored learner settings, `data`, and `outputDirectory`.
2. If `interactionCovariateIds` is non-`NULL`, emit one R warning stating that
   interactions are unsupported and will be ignored.
3. Derive the training population for the configured `outcomeId`.
4. Create an independent treatment-prepared copy with
   `addTreatmentAsCovariate()`.
5. Construct a new `PlpOutcomeModel` using the configured model and
   hyperparameter settings.
6. Fit it using the complete two-arm training population.
7. Save the fitted raw PLP model to `<outputDirectory>/model`.
8. Only after fitting and saving both succeed, replace the learner's retained
   model state.
9. Close the temporary treatment-prepared data in all cases.

The interaction IDs are not checked against the data because they are ignored.

No treatment-covariate correlation screening is performed.

Any binary model accepted by the existing model-settings contract may be used;
support is not restricted to logistic regression.

### Failed and repeated fitting

- A failed initial fit leaves the learner unfitted.
- A failed refit preserves the previous usable in-memory model.
- Failure to save the PLP model counts as fitting failure.
- A failed operation may leave partial fitting or model files in the attempted
  output directory.
- Existing artifacts are never automatically deleted or overwritten.
- A later successful refit replaces the retained in-memory model.
- Previously saved model directories remain caller-owned and unchanged.

### Prediction

1. Require a successfully fitted learner.
2. Validate `data`, `population`, and requested row IDs.
3. Add the canonical treatment feature to an independent copy of `data`.
4. Use `setTreatment(..., setTo = 0)` to create comparator data.
5. Use `setTreatment(..., setTo = 1)` to create target-treatment data.
6. Call the retained adapter's `predictRisk()` for each counterfactual dataset.
7. Align both risk vectors to `population$rowId`.
8. Validate `mu0` and `mu1`.
9. Calculate `cate = mu0 - mu1`.
10. Return the four-column result.
11. Close every temporary copy, including when prediction fails.

Prediction does not modify `data` or `population` and does not change fitted
state.

### `setTreatment()`

The helper:

1. Validates `data`, `setTo`, and canonical treatment metadata.
2. Validates the existing sparse treatment representation.
3. Creates an independent copy.
4. Sets every value of `population$treatment` to `setTo`.
5. Removes the copy's existing covariate rows with covariate ID `999`.
6. When `setTo = 1`, adds exactly one row per population row with:
   - the corresponding `rowId`;
   - `covariateId = 999`;
   - `covariateValue = 1`.
7. When `setTo = 0`, adds no treatment-value rows.
8. Preserves the canonical treatment reference and analysis metadata.
9. Leaves all other population fields, outcomes, covariates, settings, and
   metadata unchanged.

If copying or updating fails, the incomplete copy is closed and the input
remains unchanged.

### Logging

Fitting and prediction emit sanitized start, completion, and failure events
through the existing caller-configured logger.

Logging:

- does not configure appenders or global logger state;
- does not include row IDs, feature values, model contents, or filesystem
  contents;
- does not replace the primary result or error if logging fails.

The unsupported-interaction notice is an R warning, not merely a log event.

## Tests

### Fitting

- Fit a valid two-arm S-learner and return `self` invisibly.
- Derive the configured outcome-specific training population internally.
- Add treatment as a sparse feature without modifying caller data.
- Forward model and hyperparameter settings to `PlpOutcomeModel`.
- Accept any valid binary PLP model settings.
- Save a loadable `"plpModel"` under `<outputDirectory>/model`.
- Create a missing output directory.
- Accept an empty output directory.
- Reject a populated output directory.
- Reject invalid training data or an unavailable configured outcome.
- Close treatment-prepared temporary data after success and failure.
- Perform no correlation-based rejection.

### Interactions

- Emit one warning when `interactionCovariateIds` is non-`NULL`.
- State that requested interactions are ignored.
- Continue fitting without interaction features.
- Do not reject unknown interaction IDs at fit time.

### State and model access

- Report `FALSE` before fitting and `TRUE` after complete success.
- Reject `getModel()` before fitting.
- Return the raw `"plpModel"` after fitting.
- Preserve the previous fitted state after failed refitting.
- Treat model-saving failure as fitting failure.
- Preserve prior state if saving a replacement model fails.

### Prediction

- Reject prediction before fitting.
- Accept a population containing only valid `rowId` values.
- Accept and ignore extra population columns.
- Reject missing, duplicate, invalid, or unmatched row IDs.
- Reject incompatible feature schemas.
- Predict once with all rows assigned comparator and once with all rows assigned
  target treatment.
- Return exactly `rowId`, `mu0`, `mu1`, and `cate`.
- Preserve requested row order.
- Calculate `cate` as `mu0 - mu1`.
- Reject invalid probabilities.
- Leave prediction inputs and fitted state unchanged.
- Close all temporary copies after success and failure.

### `setTreatment()`

- Return an independently backed copy.
- Leave the input unchanged and open.
- Set both population treatment values and sparse treatment rows consistently.
- Produce no treatment rows for `setTo = 0`.
- Produce one treatment row per population row for `setTo = 1`.
- Preserve treatment metadata and all unrelated data.
- Reject invalid `setTo` values.
- Reject missing, malformed, or inconsistent treatment metadata.
- Close incomplete copies following failure.

### Logging

- Emit fitting and prediction lifecycle events.
- Emit failure events for validation, fitting, saving, and prediction failures.
- Exclude sensitive or row-level content.
- Preserve the primary result or error if logging fails.

## Out of scope

- Treatment-covariate interaction generation.
- Treatment-covariate correlation screening.
- Positivity, overlap, leakage, or causal-validity diagnostics.
- Automated predictive-performance reports.
- CATE uncertainty intervals or plots.
- Exposing or retaining prepared training `PlceData`.
- `getData()`.
- Automatically reloading a complete fitted `SLearner`.
- Persisting learner settings, feature-preparation behavior, or fitted learner
  state as one reloadable object.
- Arbitrary prediction horizons.
- Survival or non-binary outcome models.

---

## Confirmed decisions

- The authoritative API consists of R6 `SLearner` methods.
- Settings and outcome ID are retained by the learner.
- `fit()` invisibly returns the learner.
- `getModel()` exposes the raw fitted `"plpModel"`.
- The raw model is always saved under `<outputDirectory>/model`.
- `getData()` is omitted.
- Prediction returns exactly `rowId`, `mu0`, `mu1`, and `cate`.
- Explicit interaction requests produce a warning and are ignored.
- No correlation guard is applied.
- Counterfactual treatment changes both population values and the sparse
  treatment feature.
- Failed refitting preserves the previous in-memory model.

## Remaining limitations

- A saved raw PLP model is not a saved `SLearner`; loading it does not restore
  counterfactual preparation or learner settings.
- Model-performance assessment requires an appropriate validation design and
  remains the analyst's responsibility.
- Prediction outcomes and observed treatment assignments are computationally
  unnecessary, although the current `PlceData` class still structurally
  contains those tables.

---

## Preliminary implementation batch outline

**Status:** Preliminary - not an approved implementation batch

### Objective

Implement S-learner fitting, model persistence and access, counterfactual risk
prediction, and non-mutating treatment assignment.

### Referenced specification

`.project/docs/specs/fit-s-learner.md`

### Expected dependencies

Existing learner settings, training-population derivation, treatment
preparation, PLP adapter, validation, copying, and logging utilities.

### Likely authorized files

- `R/LearnerBoundary.R`
- A focused learner file such as `R/SLearner.R`
- `R/TreatmentCovariate.R`
- `tests/testthat/test-s-learner.R`
- `tests/testthat/test-treatment-covariate.R`

No new exported standalone fitting function should be required.

### Candidate acceptance criteria

- Successful fits are retained and saved as loadable PLP models.
- Failed fits and saves preserve prior learner state.
- Counterfactual predictions are ordered and numerically correct.
- Caller-owned data remains unchanged.
- Temporary Andromeda stores are always closed.
- Unsupported interactions warn and are ignored.
- Existing package tests continue to pass.
