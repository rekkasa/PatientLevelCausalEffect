# Batch 010 - X-Learner Settings Constructors

**Status:** Approved

## Objective

Implement the public X-learner settings constructor, both public meta-model
settings constructors, and the internal meta-model settings validator according
to `specification.md`.

The batch provides strict validation and exact classed-list output contracts
without implementing X-learner fitting or execution.

## Function specifications

- `specification.md`
  - `createXLearnerSettings()`
  - `createLinearRegressionMetaModelSettings()`
  - `createRandomForestMetaModelSettings()`
  - `validateMetaModelSettings()`

## Dependencies

Existing and available:

- `validateOutcomeId()`
- `validateOutcomeModelSettings()`
- `validateBinaryOutcomeModelSettings()`
- Existing `GlmnetOutcomeModelSettings` and `PlpOutcomeModelSettings`
- `logPlceEvent()`
- Existing test conventions in `test-learner-settings.R`

New functions in this batch:

- `validateMetaModelSettings()` supports both public meta-model constructors.
- `createXLearnerSettings()` depends on `validateMetaModelSettings()` and the
  existing outcome-model validators.

No `glmnet`, `ranger`, or PLP fitting dependency is required.

## Authorized files

- `R/LearnerSettings.R`
- `tests/testthat/test-learner-settings.R`
- Generated `NAMESPACE` entries for the two public meta-model constructors and
  `createXLearnerSettings()`, if required by package export conventions
- Generated reference documentation for the new public constructors, if
  generated as part of the normal roxygen workflow

No unrelated files may be changed.

## Implementation constraints

- Preserve existing S-learner and T-learner behavior.
- Return exact documented field sets and field order.
- Apply documented defaults.
- Coerce whole-number constructor inputs to integer storage.
- Preserve nullable values as `NULL`.
- Validate mutable settings objects rather than trusting their classes.
- Reject missing, duplicate, and unknown fields.
- Require exactly one supported specific meta-model class plus
  `"MetaModelSettings"`.
- Enforce all random-forest enumerated-value and compatibility rules.
- Reject irrelevant nondefault random-forest controls.
- Reject overlapping IDs between `splitSelectionWeights` and
  `alwaysSplitCovariateIds`.
- Preserve nested outcome and meta-model objects unchanged in
  `createXLearnerSettings()`.
- Emit only sanitized logging metadata.
- Do not fit models, inspect data, calculate propensity scores, or validate
  feature schemas.
- Do not add X-learner execution, factory support, or model-fitting
  dependencies.

## Acceptance criteria

- `createLinearRegressionMetaModelSettings()` returns exactly:
  - `method`
  - `lambda`
  - `nfolds`
  - `seed`
  - classes `"LinearRegressionMetaModelSettings"`, `"MetaModelSettings"`
- `createRandomForestMetaModelSettings()` returns `method` followed by all
  constructor arguments in signature order, with exactly the documented
  classes.
- Defaults and integer coercions are correct.
- Invalid scalar, numeric, logical, enumerated, range, and whole-number inputs
  are rejected.
- Random-forest compatibility combinations are enforced.
- Mutated settings objects are fully revalidated.
- Valid covariate-specific controls are accepted and preserved.
- Invalid or overlapping covariate-specific controls are rejected.
- `createXLearnerSettings()` accepts valid binary glmnet settings and
  structurally valid PLP settings in all three outcome-model positions.
- Nonbinary glmnet settings are rejected.
- Mixed meta-model configurations and the same object in both arms are
  accepted.
- The returned X-learner object contains exactly the six documented fields in
  order and has class `"XLearnerSettings"`.
- `outcomeId` is stored as an integer.
- Nested settings objects are unchanged.
- Success logging emits `settings.x.created` with `learner_type = "X"` and the
  validated outcome ID.
- Validation failures emit sanitized `validation.failed` with stage
  `settings.x` and rethrow the original error.
- Inputs are not mutated.
- Existing settings tests and unrelated learner behavior remain unchanged.

## Completion requirements

- Add focused tests covering all constructor contracts, validation rules,
  mutation cases, logging, and nested-object preservation.
- Ensure tests verify exact field names, order, values, and classes.
- Ensure only authorized files are modified.
- Run the focused learner-settings tests and the full package test suite.
- Report unavailable runtime or package-dependent verification separately.

## Out of scope

- Implementing an `XLearner` class.
- Adding X-learners to `createPlceLearner()`.
- Fitting outcome, propensity, or meta-models.
- Propensity or treatment-weight calculation.
- Cross-fitting or X-learner combination formulas.
- Feature-schema validation.
- Survival meta-models.
- Causal diagnostics, uncertainty estimation, reporting, threading, or memory
  controls.
- Automatically planning or implementing subsequent batches.
