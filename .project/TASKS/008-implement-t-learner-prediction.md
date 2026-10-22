# Batch 008 - Implement T-Learner Prediction

**Status:** Approved

## Objective

Implement ordered, non-mutating probability prediction and CATE calculation
for the existing fitted `TLearner`.

## Function specifications

- `approved_specification.md`
  - `TLearner$predict(data, population)`

Related specifications:

- `.project/docs/specs/outcome-model-class.md`
- `.project/docs/specs/fit-s-learner.md`

## Dependencies

Existing and implemented:

- `TLearner$isFitted()`
- `validateFittedState()`
- `validatePlceData()`
- `validatePlpPredictionPopulation()`
- `validateProbabilities()`
- `PlpOutcomeModel$predictRisk()`
- Existing feature-schema validation
- Existing safe learner logging through `logSLearnerEvent()`
- Retained target and comparator `PlpOutcomeModel` adapters

No new package dependencies are required.

## Authorized files

```text
R/LearnerBoundary.R                    (modify)
tests/testthat/test-t-learner.R        (modify)
man/createCateLearner.Rd               (regenerate if documentation changes)
```

No `NAMESPACE` change or standalone prediction function is authorized.

## Implementation constraints

- Add only the public `TLearner$predict(data, population)` method.
- Require a completely fitted T-learner before prediction.
- Validate `data` and `population` using existing validators.
- Pass the original `data` and `population` unchanged to both retained outcome
  models.
- Invoke both models for every requested row.
- Assign comparator predictions to `mu0` and target predictions to `mu1`.
- Do not add treatment covariates, split rows by observed treatment, or create
  temporary `PlceData` objects.
- Treat `predictRisk()` results as final probabilities; do not apply `plogis()`,
  clipping, or other transformations.
- Validate both probability vectors and the resulting CATE.
- Preserve requested row order and return exactly `rowId`, `mu0`, `mu1`, and
  `cate`.
- Preserve caller-owned inputs and fitted state.
- Emit sanitized `t_learner.predict.started`, `.completed`, and `.failed`
  events.
- Logging failures must not replace prediction results or original prediction
  errors.
- Preserve established HADES-style naming, indentation, explicit namespaces,
  and `rlang::abort()` validation errors.

## Acceptance criteria

- Prediction before complete fitting fails.
- Valid fitted prediction succeeds.
- Subsets, reorderings, and additional population columns are handled
  correctly.
- Invalid or closed `PlceData` is rejected.
- Feature-schema mismatches are rejected.
- Missing, duplicated, fractional, non-finite, unmatched, or empty row IDs are
  rejected.
- Both retained models receive the unchanged inputs and predict every requested
  row.
- Observed treatment assignments are not used to select prediction rows.
- Output has exactly the required four columns in requested order.
- Comparator and target predictions are assigned correctly.
- `cate` equals `mu0 - mu1`.
- Valid probabilities are returned unchanged.
- Wrong-length, nonnumeric, missing, non-finite, or out-of-range predictions
  fail without repair.
- `data`, `population`, and fitted state remain unchanged after success and
  failure.
- No partial result is returned when either model fails.
- Logging failures do not mask the primary result or error.
- Existing package tests remain compatible.

## Completion requirements

- Add focused T-learner prediction tests to `test-t-learner.R`.
- Cover fitted state, input validation, row ordering, both-arm invocation,
  probability validation, CATE calculation, side-effect preservation, model
  failure, and logging failure.
- Update learner documentation if it still states that T-learner prediction is
  unavailable.
- Regenerate only directly affected documentation.
- Ensure no unrelated files or functionality are changed.

## Out of scope

- Fitting or refitting outcome models.
- Changes to `PlpOutcomeModel`.
- Changes to shared validators or logging infrastructure.
- Treatment-feature creation or counterfactual data mutation.
- Propensity methods, diagnostics, uncertainty estimates, or prediction reports.
- New public APIs, dependencies, or learner types.
