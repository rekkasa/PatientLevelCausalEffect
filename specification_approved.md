# Function: `XLearner$predict()`

**Status:** Approved

## Purpose

Predict patient-level conditional treatment effects using a fitted `XLearner`.

The method combines two meta-model estimates using the predicted probability of receiving the target treatment. Positive effects represent lower adverse-outcome risk under the target treatment:

```text
plce = P(T=1 | X) * tau_0 + (1 - P(T=1 | X)) * tau_1
```

## Signature

```r
learner$predict(data, population)
```

## Inputs

### `data`

An open, valid `PlceData` object.

Requirements:

- Its covariate-ID schema must exactly match the baseline schema retained by each fitted prediction model.
- It must not contain missing or unexpected covariates relative to that schema.
- Its treatment and outcome tables must satisfy the general `PlceData` validity contract, although their values are not used to calculate predictions.
- It is not modified or closed by the method.

### `population`

A nonempty data frame containing a `rowId` column.

Requirements:

- `rowId` values are nonmissing, finite, unique, whole-number numeric values.
- Every `rowId` must reference a row in `data`.
- Additional columns are permitted but ignored.
- Observed treatment assignments, outcomes, and time-at-risk values are not required.
- The population is not modified.

## Output

Returns a new data frame with exactly these columns, in this order:

| Column | Meaning |
|---|---|
| `rowId` | Requested row identifier |
| `tau_0` | Effect predicted by the comparator-arm meta-model |
| `tau_1` | Effect predicted by the target-arm meta-model |
| `weight` | Predicted probability of target treatment |
| `plce` | Weighted patient-level treatment effect |

Rows appear in exactly the same order as `population$rowId`.

All prediction columns are numeric and contain one value per requested row.

Requirements:

- `tau_0` and `tau_1` are finite and within `[-1, 1]`.
- `weight` is finite and within `[0, 1]`.
- `plce` is finite and within `[-1, 1]`.
- Missing, non-finite, incorrectly sized, or out-of-range predictions cause an error.
- Predictions are not clipped or otherwise adjusted.

The treatment-effect estimate is:

```r
plce <- weight * tau_0 + (1 - weight) * tau_1
```

Consequently:

- `weight = 1` produces `plce = tau_0`.
- `weight = 0` produces `plce = tau_1`.

## Dependencies

### Project dependencies

- `XLearner`
- `validateFittedState()`
- `validatePlceData()`
- Prediction-population and row-ID validation
- Feature-schema validation retained by the model adapters
- Outcome-model prediction validation
- Treatment-effect range validation
- `logSLearnerEvent()`

### Retained fitted models

- `private$comparatorMetaModel`
- `private$targetMetaModel`
- `private$weightsModel`

The fitted target and comparator outcome models are not called during prediction, although they remain part of the learner's complete fitted-state contract.

### External dependencies

- `R6`
- `rlang` for structured errors

## Behavior

### Validation

1. Emit the prediction-start logging event.
2. Require the `XLearner` to be completely fitted.
3. Validate `data` for prediction.
4. Validate `population` and its row IDs.
5. Require compatibility with the feature schemas retained during fitting.

Calling `predict()` before successful fitting causes an error instructing the caller to fit the learner.

### Component predictions

Each retained model is called once with the supplied `data` and `population`:

```r
tau_0 <- private$comparatorMetaModel$predict(
  data = data,
  population = population
)

tau_1 <- private$targetMetaModel$predict(
  data = data,
  population = population
)

weight <- private$weightsModel$predict(
  data = data,
  population = population
)
```

The method then validates:

- prediction length and ordering;
- numeric type;
- absence of missing and non-finite values;
- `tau_0` and `tau_1` membership in `[-1, 1]`;
- `weight` membership in `[0, 1]`.

### Effect calculation

After component validation:

```r
plce <- weight * tau_0 + (1 - weight) * tau_1
```

The calculated `plce` is validated as finite and within `[-1, 1]`. No partial result is returned if any validation or model prediction fails.

### Result construction

The result is constructed as:

```r
data.frame(
  rowId = population$rowId,
  tau_0 = tau_0,
  tau_1 = tau_1,
  weight = weight,
  plce = plce,
  stringsAsFactors = FALSE
)
```

### State and mutation

Prediction:

- does not modify or close `data`;
- does not modify `population`;
- does not change the learner's fitted state;
- does not retain prediction results or propensity scores.

### Logging

Prediction emits sanitized lifecycle events:

- `x_learner.predict.started`
- `x_learner.predict.completed`
- `x_learner.predict.failed`

Events may contain operational metadata such as learner type, row count, and elapsed time.

Logging must:

- exclude row IDs, covariates, predictions, and fitted-model contents;
- use the caller-configured logger;
- not configure appenders or change global logger state;
- not alter or mask the prediction result or primary error if logging fails.

## Tests

### Successful prediction

- Predict with a fitted learner and valid inputs.
- Call each retained prediction model exactly once.
- Pass the supplied `data` and `population` to each model.
- Return exactly `rowId`, `tau_0`, `tau_1`, `weight`, and `plce`.
- Preserve the exact order of `population$rowId`.
- Calculate the documented weighted effect.
- Confirm that `weight = 0` selects `tau_1`.
- Confirm that `weight = 1` selects `tau_0`.
- Accept extra population columns and produce the same result.
- Leave inputs and fitted state unchanged.

### State and input validation

- Reject prediction before successful fitting.
- Reject an invalid or closed `PlceData`.
- Reject an empty population.
- Reject a population missing `rowId`.
- Reject missing, non-finite, non-whole-number, duplicate, or unmatched row IDs.
- Reject missing or unexpected covariate IDs relative to the fitted schemas.

### Component validation

For each component prediction, reject:

- an incorrect number of values;
- missing or non-finite values;
- nonnumeric values.

Additionally:

- reject `tau_0` or `tau_1` outside `[-1, 1]`;
- reject weights outside `[0, 1]`;
- do not clip out-of-range values;
- return no partial data frame following failure.

### Logging

- Emit start and completion events after successful prediction.
- Emit a failure event after validation or model-prediction failure.
- Exclude row-level, prediction, and model-content data.
- Do not modify global logger configuration.
- Preserve the primary result or error when logging fails.

## Out of scope

- Refitting any component model.
- Calling the target or comparator outcome models.
- Estimating counterfactual risks during prediction.
- Clipping, calibrating, or transforming component predictions.
- Uncertainty intervals, standard errors, or hypothesis tests.
- Positivity, overlap, calibration, or causal-validity diagnostics.
- Persisting prediction results.
- Modifying or repairing incompatible prediction data.

---

## Confirmed decisions

- The signature is `XLearner$predict(data, population)`.
- `weight` is the predicted probability of target treatment.
- `tau_0` comes from the comparator-arm meta-model.
- `tau_1` comes from the target-arm meta-model.
- The cross-weighted formula is retained exactly.
- The output contains exactly five specified columns.
- Output order follows `population$rowId`.
- Effect predictions outside `[-1, 1]` cause an error and are not clipped.
- The established prediction-input convention applies.
- Prediction follows the package's sanitized logging convention.
- Inputs and fitted state remain unchanged.

## Remaining assumptions and limitations

No material contract choices remain unresolved.

The specification inherits the fitted adapters' exact feature-schema checks. It also assumes the weights model retains its established meaning: probability of assignment to the target-treatment arm.

---

# Preliminary implementation batch outline

**Status:** Preliminary - not an approved implementation batch

## Objective

Replace the `XLearner$predict()` placeholder with validated, ordered X-learner effect prediction and lifecycle logging.

## Referenced specification

`specification_approved.md` - approved `XLearner$predict()` specification.

## Expected dependencies

- Existing fitted-state, `PlceData`, population, row-ID, and prediction validators
- The three retained model adapters
- Existing learner logging infrastructure

## Likely authorized files

- `R/LearnerBoundary.R`
- `tests/testthat/test-x-learner.R`
- `tests/testthat/test-learner-boundary.R`
- A focused validation utility file only if shared validation is necessary

## Likely constraints

- Do not change X-learner fitting or model access.
- Do not call the two outcome models during prediction.
- Do not modify caller-owned inputs or fitted state.
- Do not clip invalid predictions.
- Preserve population order and the exact output schema.
- Replace tests that assert the current placeholder behavior.

## Candidate acceptance criteria

- Correct cross-weighted predictions are returned.
- All component predictions are strictly validated.
- Invalid data, row IDs, schemas, or prediction values cause errors.
- Inputs and fitted state remain unchanged.
- Logging is sanitized and failure-tolerant.
- Existing package tests continue to pass.
