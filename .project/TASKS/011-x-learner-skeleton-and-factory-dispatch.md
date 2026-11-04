# Batch 011 - XLearner Skeleton and Factory Dispatch

**Status:** Proposed

## Objective

Implement the internal `XLearner` R6 placeholder and extend learner validation
and `createPlceLearner()` to explicitly dispatch S-, T-, and X-learner settings.

## Function specifications

- `specification.md`
  - `XLearner$new()`
  - `XLearner$getSettings()`
  - `XLearner$fit()`
  - `XLearner$predict()`
  - `XLearner$getModel()`
  - `XLearner$isFitted()`
  - `createPlceLearner()`

## Dependencies

Existing project dependencies:

- `MetaLearner`, `SLearner`, and `TLearner`
- `XLearnerSettings` and `createXLearnerSettings()`
- `validateOutcomeId()`
- `validateBinaryOutcomeModelSettings()`
- `validateMetaModelSettings()`
- `newConfiguredLearner()`
- `logPlceEvent()`

External dependencies:

- `R6`
- `rlang`
- `testthat`

## Authorized files

- `R/LearnerBoundary.R`
- `tests/testthat/test-learner-boundary.R`
- Generated `man/createPlceLearner.Rd`

## Implementation constraints

- Add an internal `XLearner` inheriting from `MetaLearner`.
- Validate X-learner settings during direct `XLearner$new()` construction.
- Extend `validateLearnerSettings()` to recognize exactly one of S-, T-, or
  X-learner settings.
- Revalidate all six X-learner fields, including three binary outcome-model
  settings and two meta-model settings.
- Replace the current binary S-or-T factory dispatch with explicit S/T/X
  dispatch.
- Preserve existing valid S- and T-learner behavior.
- `fit()`, `predict()`, and `getModel()` must emit exactly `"Not implemented"`
  and invisibly return `NULL`.
- Placeholder methods must not validate inputs, modify state, fit models, or
  create filesystem artifacts.
- `isFitted()` must always return `FALSE`.
- Do not export `XLearner` or add dependencies.

## Acceptance criteria

- `createPlceLearner()` returns the correct R6 class for valid S, T, and X
  settings.
- Unsupported or multi-classed learner settings fail rather than defaulting to
  `TLearner`.
- Direct `XLearner$new()` rejects invalid, mutated, S-, T-, and ambiguous
  settings.
- Valid `XLearner` instances retain settings and inherit from `MetaLearner`.
- Creation logs `learner.created` with `learner_type = "X"` and the configured
  outcome ID.
- Placeholder methods message once, return invisible `NULL`, and leave inputs
  and state unchanged.
- `isFitted()` remains exactly `FALSE`.
- Existing boundary and learner tests remain valid.

## Completion requirements

1. Implement only the approved behavior in authorized files.
2. Generate updated roxygen documentation for `createPlceLearner()`.
3. Run the focused learner-boundary tests.
4. Run the full package test suite.
5. Inspect the final diff against `specification.md`.

## Out of scope

- X-learner fitting or prediction.
- Outcome, propensity, or meta-model fitting.
- Pseudo-population generation.
- Treatment-weight estimation or combination formulas.
- Cross-fitting, persistence, diagnostics, or filesystem behavior.
