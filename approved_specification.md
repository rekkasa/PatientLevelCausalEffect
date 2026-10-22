# Function: `TLearner$predict()`

**Status:** Approved

## Purpose

Generate arm-specific predicted outcome risks and conditional treatment-effect
estimates for a requested population using a fitted T-learner.

Every requested patient is evaluated by both fitted outcome models:

- the comparator-arm model produces `mu0`;
- the target-treatment model produces `mu1`;
- `cate` is calculated as `mu0 - mu1`.

Positive CATE values indicate lower predicted adverse-outcome risk under target
treatment than under the comparator.

## Signature

```r
learner$predict(data, population)
```

`predict()` is a public method of an R6 `TLearner`. There is no standalone
T-learner prediction function.

## Inputs

### `data`

An open, valid `PlceData` object containing the covariates under which
predictions should be generated.

Requirements:

- It satisfies the general `PlceData` prediction contract.
- Its covariate-ID schema exactly matches the schema used to fit each retained
  outcome model.
- It contains every row referenced by `population$rowId`.
- It does not contain an additional treatment covariate introduced for
  prediction.

Observed treatment assignments and outcomes in `data` are not used to
calculate predictions. They must nevertheless remain structurally valid because
they are part of the current `PlceData` contract.

The method must not modify or close `data`.

### `population`

A data frame containing a `rowId` column.

Requirements:

- At least one row is requested.
- Row IDs are nonmissing, finite, unique whole-number numeric values.
- Every row ID references a population row in `data`.
- The population may be a subset or reordering of `data@population`.
- Additional columns are permitted but ignored.

Observed treatment, outcome, and time-at-risk columns are not required for
prediction.

The method must not modify `population`.

## Output

Returns a new data frame with exactly these columns:

| Column | Meaning |
|---|---|
| `rowId` | Requested row identifier |
| `mu0` | Predicted comparator-arm outcome probability |
| `mu1` | Predicted target-treatment outcome probability |
| `cate` | `mu0 - mu1` |

Rows appear in exactly the same order as `population$rowId`.

For every row:

- `mu0` and `mu1` are finite numeric probabilities in `[0, 1]`;
- `cate` is finite and lies in `[-1, 1]`.

Example:

```text
population$rowId = [8, 3]

comparator predictions = [0.30, 0.10]
target predictions     = [0.20, 0.25]

result:
rowId  mu0   mu1   cate
8      0.30  0.20   0.10
3      0.10  0.25  -0.15
```

## Dependencies

### Project dependencies

- `TLearner` and `MetaLearner`
- Retained target and comparator `PlpOutcomeModel` adapters
- `TLearner$isFitted()`
- `validateFittedState()`
- `validatePlceData()`
- `validatePlpPredictionPopulation()`
- `validateProbabilities()`
- Existing feature-schema validation in `PlpOutcomeModel$predictRisk()`
- Existing sanitized logging integration

### External dependencies

- `R6`
- `PatientLevelPrediction`, through `PlpOutcomeModel`
- `ParallelLogger`, through the existing logging integration

## Behavior

1. Require the T-learner to be successfully fitted.
2. Validate `data` for prediction.
3. Validate `population` and its requested row IDs.
4. Pass the unchanged `data` and requested `population` to the retained
   comparator model's `predictRisk()` method to obtain `mu0`.
5. Pass the same unchanged inputs to the retained target model's `predictRisk()`
   method to obtain `mu1`.
6. Preserve alignment with `population$rowId`.
7. Treat both `predictRisk()` results as final probability-scale predictions.
8. Do not apply `plogis()` or any other link-function transformation.
9. Validate that `mu0` and `mu1`:
   - are numeric vectors;
   - each contain one value per requested row;
   - contain no missing or non-finite values;
   - lie entirely within `[0, 1]`.
10. Calculate `cate = mu0 - mu1`.
11. Validate that `cate` is finite and lies within `[-1, 1]`.
12. Return the four-column result.

The method:

- predicts every requested row under both arm-specific models;
- does not split the prediction population by observed treatment;
- does not add, remove, or modify treatment covariates;
- does not transform, clip, round, or silently repair predictions;
- does not modify or close caller-owned inputs;
- does not alter the learner's fitted state.

If either model fails or returns invalid predictions, the method raises an error
and returns no partial result.

Prediction emits sanitized start, completion, and failure events using the
established logging integration. Logging failures must not replace the primary
prediction result or error.

## Tests

### Fitted state

- Reject prediction before both arm-specific models have been fitted
  successfully.
- Accept prediction after a complete successful T-learner fit.
- Leave fitted state unchanged after successful or failed prediction.

### Input validation

- Accept an open, valid prediction `PlceData`.
- Reject invalid or closed `PlceData`.
- Reject prediction data whose feature IDs differ from the training schema.
- Accept a nonempty subset of the data population.
- Accept requested rows in a different order from `data@population`.
- Accept and ignore additional population columns.
- Reject a population without `rowId`.
- Reject empty, missing, duplicate, fractional, non-finite, or unmatched row
  IDs.

### Prediction behavior

- Invoke both the comparator and target models for every requested row.
- Pass the same unchanged `data` and requested population to both models.
- Do not split rows according to observed treatment.
- Do not add a treatment covariate.
- Preserve the exact requested row order.
- Assign comparator predictions to `mu0`.
- Assign target-treatment predictions to `mu1`.
- Calculate `cate` as `mu0 - mu1`.
- Return exactly `rowId`, `mu0`, `mu1`, and `cate`.

### Probability scale

- Preserve valid model probabilities without transformation.
- For a logistic model returning `0.2`, return `0.2`, not `plogis(0.2)`.
- Support different valid binary model types for the two arms without
  learner-level transformations.
- Reject prediction vectors of the wrong length.
- Reject missing, nonnumeric, infinite, or out-of-range values.
- Do not clip or otherwise repair invalid probabilities.

### Side effects and failures

- Leave `data` and `population` unchanged.
- Return no partial result if either model fails.
- Preserve the original prediction error when logging also fails.
- Emit sanitized T-learner prediction lifecycle events.

## Out of scope

- Fitting or refitting either outcome model.
- Adding treatment as a covariate.
- Counterfactual mutation of treatment assignments.
- Treatment-covariate interactions.
- Applying inverse-link transformations in the learner.
- Splitting prediction rows by observed treatment.
- Propensity, overlap, leakage, or causal-validity diagnostics.
- Prediction-performance reports.
- CATE uncertainty intervals or plots.
- Survival or non-binary outcome models.
- Arbitrary prediction horizons.
- Saving or reloading a complete fitted T-learner.

---

## Confirmed decisions

- Prediction populations may be subsets or reorderings of `data@population`.
- Requested row order is preserved.
- Both models predict every requested patient.
- `predictRisk()` output is treated as final probability-scale output.
- No additional `plogis()` transformation is applied.
- Invalid probabilities cause an error rather than transformation or clipping.
- Prediction requires the training covariate-ID schema.
- Observed treatment assignments and outcomes are not used computationally.
- `cate` is defined as `mu0 - mu1`.

## Remaining assumptions and limitations

- Built-in binary PatientLevelPrediction models are expected to return risks on
  the probability scale.
- A custom prediction function might violate that expectation; explicit
  probability validation protects the T-learner boundary.
- The current `PlpOutcomeModel` implementation does not itself enforce the
  complete approved `[0, 1]` validation contract. T-learner validation must
  therefore not be omitted.

---

## Preliminary implementation batch outline

**Status:** Preliminary - not an approved implementation batch

### Objective

Add ordered, non-mutating probability prediction and CATE calculation to the
existing R6 `TLearner`.

### Referenced specification

`approved_specification.md` - `TLearner$predict(data, population)`

### Expected dependencies

Existing fitted-state, `PlceData`, population, feature-schema,
probability-validation, outcome-model, and logging facilities.

### Likely authorized files

- `R/LearnerBoundary.R`
- `tests/testthat/test-t-learner.R`
- Associated generated documentation if the public learner documentation changes

### Likely implementation constraints

- Reuse the two retained `PlpOutcomeModel` adapters.
- Do not create temporary `PlceData` copies.
- Do not add or modify treatment features.
- Do not apply model-specific inverse links.
- Validate final arm-specific probabilities at the learner boundary.
- Preserve inputs and fitted state.
- No new exported standalone function or package dependency.

### Candidate acceptance criteria

- Every requested row receives comparator and target predictions.
- Output order and columns exactly match the specification.
- CATE equals `mu0 - mu1`.
- Valid probabilities remain unchanged.
- Invalid probabilities fail explicitly.
- Prediction data is not mutated or closed.
- Prediction lifecycle logging is safe and sanitized.
- Existing package tests continue to pass.
