# Batch 001 — Implement `PlpOutcomeModel`

**Status:** Approved

## Objective

Implement the internal `PlpOutcomeModel` R6 adapter that fits one binary
PatientLevelPrediction outcome-risk model and returns validated risk
probabilities in the requested population-row order. Extend the internal
training-population validator so learner-level validation can require both
treatment arms while a one-arm T-learner subset remains valid for the adapter.

## Function specifications

- `.project/docs/specs/outcome-model-class.md`
  - Constructor: `PlpOutcomeModel$new()`
  - Methods: `fit()`, `predictRisk()`, `isFitted()`, and `getSettings()`

## Dependencies

The planned implementation relies on the existing `CateData`, model-settings,
hyperparameter-settings, training-population, feature-schema, row-ID,
probability-validation, and logging utilities, plus `R6`,
`PatientLevelPrediction`, and `ParallelLogger`.

The project architecture states that an S-learner fits one model on the entire
dataset and that a T-learner fits one model in each treatment arm. The full
learner training population must contain both treatment arms. An S-learner
passes that full population to one outcome model; a T-learner validates the
full population before splitting it into one-arm populations for its two
outcome models. `PlpOutcomeModel` remains arm-agnostic and does not select an
arm.

## Authorized files

- `R/PlpOutcomeModel.R`
- `R/TrainingPopulation.R`
- `tests/testthat/test-plp-outcome-model.R`
- `tests/testthat/test-training-population.R`

No other source, test, dependency, specification, or public-interface file is
authorized by this batch.

## Implementation constraints

- Implement `PlpOutcomeModel` as an internal, unexported R6 class.
- Support binary PLP outcome models only; reject survival and Cox settings.
- Use the locked `PatientLevelPrediction` version and the existing package
  validation and logging utilities.
- Extend `validateTrainingPopulation()` with
  `requireBothTreatmentArms = TRUE`. Its default must preserve the existing
  requirement that a full learner training population contains both arms.
- When `requireBothTreatmentArms = FALSE`, retain every existing population
  validation rule except the requirement that both values occur in
  `treatment`. This supports one-arm populations already selected by a
  T-learner; it does not select an arm or relax outcome-class validation.
- Preserve caller-owned `CateData` and population inputs.
- Create a missing output directory, allow an empty existing directory, and
  reject a populated directory before calling PLP.
- Retain fitted state, training feature schema, and training risk horizon only
  after a successful fit. A failed refit must retain all prior fitted state.
- Require prediction feature IDs to exactly match the retained training schema.
- Return one finite probability in `[0, 1]` per requested row, in exactly the
  supplied `population$rowId` order.
- Use caller-configured `ParallelLogger` infrastructure only. Logging failures
  must not replace the primary result or error.
- Follow established HADES R conventions. Do not add dependencies, global
  state, file I/O beyond PLP's specified output directory, or learner-level
  S-/T-learner behavior to this adapter.

## Acceptance criteria

- Valid binary model settings and optional explicit hyperparameter settings
  construct an unfitted adapter; invalid, incomplete, non-binary, survival, or
  invalid-hyperparameter settings fail validation.
- `validateTrainingPopulation()` continues to reject a full population lacking
  either treatment arm by default. With
  `requireBothTreatmentArms = FALSE`, it accepts a valid one-arm population
  while retaining all other column, row-ID, outcome, and time validation.
- `getSettings()` returns configured model and hyperparameter settings, and
  `isFitted()` changes from `FALSE` to `TRUE` only after successful fitting.
- Fitting validates data, population columns, outcome labels, time values,
  row-ID validity and membership, output-directory state, and PLP results.
- Explicit hyperparameter settings are forwarded unchanged; `NULL` selects PLP
  defaults.
- Successful fitting returns and retains a `"plpModel"`, its feature schema,
  and its risk horizon; successful refits replace retained state and failed
  refits preserve it.
- Prediction before fitting fails. Prediction rejects invalid or unmatched row
  IDs and mismatched feature schemas, uses the retained risk horizon, restores
  requested row order, and rejects incomplete, duplicate, non-finite, missing,
  or out-of-range PLP probabilities.
- Lifecycle and failure events are logged without row-level, feature, model, or
  other sensitive content and without modifying global logger configuration.

## Completion requirements

- Add focused tests for construction, fitting, output-directory behavior,
  schema and risk-horizon retention, prediction alignment and validation,
  refitting, input immutability, and logging failure isolation.
- Add focused tests for the training-population validator's default two-arm
  requirement and its permitted one-arm adapter mode.
- Use controlled PLP test doubles where appropriate; do not require a
  database-dependent model fit for unit tests.
- Inspect the final diff for unauthorized changes.
- Run relevant tests and report executed commands and results.

## Out of scope

- S-learner or T-learner fitting and prediction methods.
- Treatment-arm selection, outcome-population derivation, treatment features,
  and treatment-covariate interactions.
- CATE, `mu0`, `mu1`, propensity models, diagnostics, uncertainty estimates,
  and plots.
- Arbitrary prediction horizons.
- Persisting or reloading complete fitted learners.
- Public API changes, dependency changes, or unrelated refactoring.
