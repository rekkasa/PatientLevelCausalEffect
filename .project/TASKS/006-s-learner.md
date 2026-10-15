# Batch 006 - Implement S-Learner Fitting and Prediction

**Status:** Approved

## Objective

Implement the approved R6 `SLearner` API for fitting, counterfactual risk
prediction, raw model access, fitted-state reporting, and non-mutating
treatment assignment.

## Function specifications

- `.project/docs/specs/fit-s-learner.md`
  - `SLearner$fit(data, outputDirectory)`
  - `SLearner$predict(data, population)`
  - `SLearner$getModel()`
  - `SLearner$isFitted()`
  - Internal helper `setTreatment(data, setTo)`

## Dependencies

Existing and available:

- `SLearner` and `MetaLearner`
- `SLearnerSettings`
- `validateLearnerSettings()`
- `validateCateData()`
- `deriveTrainingPopulation()`
- `addTreatmentAsCovariate()`
- `PlpOutcomeModel`
- `validateProbabilities()`
- `validateFittedState()`
- `copyCateData()`
- `logCateEvent()`
- `Andromeda`
- `PatientLevelPrediction`
- Existing test helpers and PLP mocking patterns

## Authorized files

- `R/LearnerBoundary.R`
  - Extend the existing `SLearner` R6 definition.
- `R/TreatmentCovariate.R`
  - Add or colocate the internal `setTreatment()` helper.
- `tests/testthat/test-s-learner.R`
  - Add focused fitting, state, prediction, cleanup, and logging tests.
- `tests/testthat/test-learner-boundary.R`
  - Update configured S-learner boundary expectations for the newly approved
    `fit()` and `predict()` methods while retaining factory and initial-state
    coverage.
- `tests/testthat/test-treatment-covariate.R`
  - May be extended only for `setTreatment()` behavior if necessary.

No changes to `NAMESPACE`, `DESCRIPTION`, specifications, or unrelated modules
are authorized.

## Implementation constraints

- Preserve the public R6 API and do not add standalone fitting functions.
- Keep `SLearner` internal through the existing learner factory.
- Do not implement T-learner behavior.
- Do not generate treatment interactions or perform treatment-covariate
  correlation screening.
- Use the configured outcome ID and model settings from `learner$getSettings()`.
- Use `deriveTrainingPopulation()` before fitting.
- Prepare treatment covariates on independent copies only.
- Preserve the caller's `CateData`, prediction population, and fitted state.
- Retain both the `PlpOutcomeModel` adapter and its raw `"plpModel"`.
- Replace fitted state only after fitting and model persistence succeed.
- Preserve the previous fitted state after failed refitting.
- Save the raw model beneath `<outputDirectory>/model`; never overwrite
  populated directories.
- Ensure every temporary `CateData` or Andromeda-backed copy is closed on
  success and failure.
- Emit one R warning when interaction IDs are non-`NULL`, then ignore them.
- Emit sanitized lifecycle logging without exposing row IDs, feature values,
  model contents, or filesystem contents.
- Follow existing local R conventions: camelCase identifiers, explicit
  namespaces, named arguments, and existing validation/logging helpers.

## Acceptance criteria

- `fit()` accepts valid two-arm training data and invisibly returns the same
  learner.
- The configured outcome-specific training population is derived internally.
- Treatment is added as sparse covariate data without modifying caller-owned
  data.
- Model and hyperparameter settings are forwarded to `PlpOutcomeModel`.
- Valid binary PLP model settings, including non-logistic binary models, are
  accepted.
- Missing output directories are created; empty directories are accepted;
  populated directories are rejected.
- A successful fit saves a loadable raw `"plpModel"` at
  `<outputDirectory>/model`.
- `isFitted()` is `FALSE` initially and `TRUE` only after complete successful
  fitting and saving.
- `getModel()` errors before fitting and returns the raw `"plpModel"` afterward.
- Failed initial fits leave the learner unfitted.
- Failed refits preserve the previous adapter and raw model.
- Model-saving failures preserve the previous fitted state.
- A configured, unfitted S-learner exposes `fit()` and `predict()` while
  retaining its existing factory behavior and `isFitted() == FALSE` state.
- Non-`NULL` interaction IDs generate one warning stating that interactions are
  ignored.
- `predict()` rejects unfitted learners, invalid populations, incompatible
  schemas, invalid row IDs, and unmatched row IDs.
- Prediction performs comparator and target counterfactual predictions
  separately.
- Results contain exactly `rowId`, `mu0`, `mu1`, and `cate`.
- Requested row order is preserved and `cate` equals `mu0 - mu1`.
- Invalid probabilities are rejected.
- `setTreatment()` returns an independently backed copy, leaves its input
  unchanged, updates population treatment values, and synchronizes sparse
  treatment rows.
- Comparator copies contain no treatment-value rows; target copies contain one
  treatment row per population row.
- Temporary stores are closed after successful and failed fitting and
  prediction.
- Existing package tests remain unaffected.

## Completion requirements

- Implement only the specified `SLearner` methods and `setTreatment()` helper.
- Add focused testthat coverage for all acceptance criteria, using mocks where
  PLP behavior is external.
- Verify model persistence and failed-refit state preservation.
- Verify input immutability and temporary-store cleanup.
- Run the focused S-learner tests and the full package test suite.
- Report any unavailable runtime or database-dependent verification separately.

## Out of scope

- T-learner implementation.
- Treatment-covariate interactions.
- Treatment-covariate correlation screening.
- Positivity, overlap, leakage, or causal diagnostics.
- Performance reports, uncertainty intervals, or plots.
- `getData()`.
- Complete learner reload or persistence.
- Survival models or arbitrary prediction horizons.
- Changes to architecture documentation, specifications, function indexes,
  exports, or package dependencies.
