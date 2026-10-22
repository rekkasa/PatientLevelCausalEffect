# Code Implementation Plan: Batch 007 - Implement T-Learner Fitting

**Status:** Approved

## Overview

Implement the approved R6 `TLearner$fit(data, outputDirectory)` and
`TLearner$isFitted()` contract. The learner will derive one configured
outcome-specific training population, validate both treatment arms, fit a
separate `PlpOutcomeModel` for each arm, save both raw PLP models, and install
the replacement state only after the entire operation succeeds.

The implementation extends the existing learner boundary, extracts the existing
reserved-treatment-feature collision check into a non-mutating internal helper,
and uses focused mocked PLP tests. No new exported API or package dependency is
required.

## Function specifications

- `specification.md`
  - `TLearner$fit(data, outputDirectory)`
  - `TLearner$isFitted()`

## Language and stack

- **Language:** R 4.3+
- **Key packages:** R6, PatientLevelPrediction, Andromeda, FeatureExtraction,
  rlang, stringr, withr, testthat
- **Style conventions:** HADES-style camelCase for functions and variables,
  PascalCase R6 classes, tabs for indentation, explicit package namespaces,
  named arguments, `rlang::abort()` for validation errors, and testthat edition
  3 expectations.

## Dependencies

Existing and available:

- `TLearner`, `MetaLearner`, and `TLearnerSettings`
- `validateLearnerSettings()`
- `validatePlceData()`
- `validatePlpOutputDirectory()`
- `deriveTrainingPopulation()`
- `validateTreatmentArmOutcomes()`
- `PlpOutcomeModel`
- `PatientLevelPrediction::savePlpModel()`
- `logCateEvent()` through the existing safe learner logging wrapper
- FeatureExtraction-compatible covariate tables and the existing treatment
  metadata collision logic
- Existing PLP mocking patterns in `tests/testthat/test-s-learner.R`

No new package dependency, export, `NAMESPACE` change, or database integration
is required.

## Authorized files

```text
PatientLevelCausalEffect/
|- R/
|  |- LearnerBoundary.R              (modify)
|  `- TreatmentCovariate.R           (modify)
`- tests/
   `- testthat/
      `- test-t-learner.R            (new)
```

`R/LearnerBoundary.R` also contains the roxygen documentation for
`createCateLearner()`. Update its details to state that T-learner fitting is
available while T-learner prediction remains unavailable. This does not require
a `NAMESPACE` change because `createCateLearner()` is already exported.

## Module specs

### `R/TreatmentCovariate.R` - Modify

**Responsibility:** Centralize the existing validation that forbids collision
with the reserved sparse treatment covariate and its metadata, without copying,
mutating, or closing a `PlceData` object.

**Internal helper:**

#### `validateNoTreatmentCovariate(data)`

- **Purpose:** Reject data containing reserved treatment covariate values,
  references, analysis references, or canonical treatment names.
- **Args:**
  - `data` (`PlceData`): Open data whose general `PlceData` validity has
    already been checked by the caller.
- **Returns:** `NULL` invisibly after successful validation.
- **Errors:** Abort when required covariate tables lack their required columns,
  or when any reserved identifier or metadata name is present.
- **Pseudocode:**

  ```text
  1. Collect covariates, covariateRef, and analysisRef without modifying data.
  2. Validate the existing required columns in each table.
  3. Abort if any covariate ID is 999 in covariates or covariateRef.
  4. Abort if analysis ID 999 occurs in covariateRef or analysisRef.
  5. Abort if covariateName or analysisName is exactly "Treatment".
  6. Return invisibly.
  ```

Modify `addTreatmentAsCovariate()` to call this helper after its current
`PlceData` and FeatureExtraction-shape validation and before making its working
copy. Preserve its existing error text and behavior. The helper must not call
`addTreatmentAsCovariate()`, `copyPlceData()`, or any write or close operation.

**Dependencies:** `collectTable()`, `validateTreatmentColumns()`, and the
existing `PlceData` validation contract.

### `R/LearnerBoundary.R` - Modify

**Responsibility:** Add the T-learner fitting implementation and atomically
maintain its internal fitted state.

Extend `TLearner` with four private fields, all initialized to `NULL`:

- `targetOutcomeModel` (`PlpOutcomeModel` or `NULL`)
- `comparatorOutcomeModel` (`PlpOutcomeModel` or `NULL`)
- `targetPlpModel` (`"plpModel"` or `NULL`)
- `comparatorPlpModel` (`"plpModel"` or `NULL`)

#### `TLearner$fit(data, outputDirectory)`

- **Purpose:** Fit and persist target- and comparator-arm binary PLP outcome
  models using the configured outcome and separate settings.
- **Args:**
  - `data` (`PlceData`): Open, valid training data containing both treatment
    arms and the configured outcome. It must not already contain reserved
    treatment feature values or metadata.
  - `outputDirectory` (`character`, length 1): New or empty T-learner run
    directory.
- **Returns:** The same `TLearner` object, invisibly, after both fits and both
  saves succeed.
- **Errors:** Propagate validation, PLP fitting, or model-persistence errors.
  The learner's previously retained state remains unchanged whenever an error
  occurs.
- **Pseudocode:**

  ```text
  1. Record start time and safely log t_learner.fit.started.
  2. Validate stored T-learner settings.
  3. Validate data for training with settings$outcomeId.
  4. Call validateNoTreatmentCovariate(data).
  5. Validate or create the empty root outputDirectory.
  6. Derive trainingPopulation for settings$outcomeId.
  7. Call validateTreatmentArmOutcomes(trainingPopulation) before fitting.
  8. Split rows into targetPopulation (treatment == 1L) and
     comparatorPopulation (treatment == 0L).
  9. Construct local targetOutcomeModel and comparatorOutcomeModel with their
     corresponding model and hyperparameter settings.
  10. Fit the target model using data, targetPopulation, and
      file.path(outputDirectory, "target").
  11. Fit the comparator model using data, comparatorPopulation, and
      file.path(outputDirectory, "comparator").
  12. Save the raw target model beneath target/model.
  13. Save the raw comparator model beneath comparator/model.
  14. Assign all four local objects to private fields together.
  15. Safely log t_learner.fit.completed with learner type, configured outcome,
      training-row count, and elapsed time.
  16. Return invisible(self).
  17. On error, safely log t_learner.fit.failed and rethrow the original error
      without changing private fields.
  ```

Use local variables for every newly constructed adapter and raw model. Do not
assign private fields until both `savePlpModel()` calls succeed. Invoke
`PlpOutcomeModel$fit()` with the original `data`; do not add a treatment
covariate or create a temporary `PlceData` copy.

The target and comparator fit paths are exactly:

```text
<outputDirectory>/target
<outputDirectory>/comparator
```

The raw model save paths are exactly:

```text
<outputDirectory>/target/model
<outputDirectory>/comparator/model
```

The existing `logSLearnerEvent()` wrapper may be reused because it is a safe
thin wrapper over the shared logging integration. Use T-specific event names:

- `t_learner.fit.started`
- `t_learner.fit.completed`
- `t_learner.fit.failed`

#### `TLearner$isFitted()`

- **Purpose:** Report whether one complete, usable pair of target and
  comparator models has been retained.
- **Args:** None.
- **Returns:** One nonmissing `logical` value.
- **Behavior:** Return `TRUE` only when all four private fitted-state fields
  are non-`NULL`; otherwise return `FALSE`.

Update the `createCateLearner()` roxygen details so its documentation no longer
claims that T-learner fitting is unavailable. Do not add public model access,
prediction, or a standalone T-learner fitting function.

**Dependencies:** `TLearner`, `validateLearnerSettings()`,
`validatePlceData()`, `validateNoTreatmentCovariate()`,
`validatePlpOutputDirectory()`, `deriveTrainingPopulation()`,
`validateTreatmentArmOutcomes()`, `PlpOutcomeModel`,
`PatientLevelPrediction::savePlpModel()`, and the existing safe logging
wrapper.

### `tests/testthat/test-t-learner.R` - New

**Responsibility:** Test the observable T-learner fitting and fitted-state
contract with isolated `PlceData` fixtures and mocked PLP operations.

Create local test helpers in this file rather than relying on helper functions
from another test file:

- binary `"modelSettings"` constructor;
- a four-row `PlceData` fixture with two rows per arm and one outcome and one
  non-outcome per arm;
- a mock train-data constructor compatible with the existing mocked
  `splitData()` shape.

Mock `PatientLevelPrediction::splitData()`, `fitPlp()`, and `savePlpModel()`
with `testthat::local_mocked_bindings()`. Inspect `trainData$labels` and
`analysisPath` in `fitPlp()` to prove arm selection and directory routing. Use
distinct raw mock `"plpModel"` objects so state replacement behavior can be
observed through later fit outcomes and `isFitted()`.

Cover:

- successful fitting returns the same learner invisibly and makes it fitted;
- target fitting receives only `treatment == 1L` and comparator fitting only
  `treatment == 0L`;
- target and comparator settings and hyperparameter settings are forwarded to
  their respective fits;
- the two fitting and two model-save paths match the approved directory layout;
- source population and covariate tables remain unchanged and readable;
- unfitted learners report `FALSE`;
- missing root directories are created and empty roots are accepted;
- populated root directories fail before either PLP fit;
- either arm lacking an outcome class fails before either PLP fit;
- each reserved ID or canonical metadata collision fails without invoking PLP;
- failed initial target fit, comparator fit, target save, and comparator save
  leave a learner unfitted;
- a failed refit after a successful fit preserves `isFitted() == TRUE` and does
  not replace the previous retained pair;
- start, completion, and failure event names are emitted, and a mocked logging
  failure does not replace the main fit result or error.

Do not add prediction, raw-model accessor, CATE, or treatment-feature creation
tests in this file.

## Implementation constraints

- Preserve the existing R6 learner factory and public API.
- Keep raw PLP models and adapters private; do not expose getters.
- Do not call `addTreatmentAsCovariate()` from `TLearner$fit()`.
- Do not mutate or close caller-owned `PlceData`.
- Validate both arm-specific outcome distributions before constructing or
  fitting either adapter.
- Use separate local adapters and raw-model variables, then replace all private
  state only after both fitting and persistence operations complete.
- Do not delete or overwrite partial artifacts after failure.
- Reuse the existing output-directory behavior: root and arm directories must
  be missing or empty before use.
- Keep event fields sanitized; do not log row IDs, feature values, filesystem
  contents, or model contents.
- Make no changes to `DESCRIPTION`, `NAMESPACE`, specifications, architecture
  documents, or unrelated modules.

## Data flow

```text
configured TLearner settings + PlceData
                |
                v
validate settings, data, absent treatment feature, and output directory
                |
                v
deriveTrainingPopulation(outcomeId)
                |
                v
validate both arms and split by treatment
       |                                |
       v                                v
target PlpOutcomeModel             comparator PlpOutcomeModel
target population                  comparator population
target/                            comparator/
       |                                |
       +---------- save raw models -----+
                         |
                         v
          atomically replace private fitted state
```

## Acceptance criteria

- Valid two-arm data fits exactly one target and one comparator model.
- Target and comparator models receive only their corresponding arm-specific
  populations and settings.
- `fit()` invisibly returns the same learner.
- Models are persisted under `target/model` and `comparator/model`.
- `isFitted()` is `FALSE` before complete success and `TRUE` only after both
  models fit and save successfully.
- Failed initial fits leave the learner unfitted.
- Failed refits preserve the last complete in-memory model pair.
- Reserved treatment identifiers and metadata are rejected without adding a
  treatment feature.
- Caller-owned `PlceData` is unchanged and remains open.
- Fitting lifecycle events are safe and sanitized.
- Existing package tests continue to pass.

## Completion requirements

1. [ ] Extract `validateNoTreatmentCovariate()` and preserve
   `addTreatmentAsCovariate()` behavior through that helper.
2. [ ] Add T-learner private state, `fit()`, and `isFitted()` to
   `R/LearnerBoundary.R`.
3. [ ] Update `createCateLearner()` roxygen details to reflect available
   T-learner fitting.
4. [ ] Add isolated T-learner fixtures and mocked PLP tests in
   `tests/testthat/test-t-learner.R`.
5. [ ] Run `testthat::test_file("tests/testthat/test-t-learner.R")`.
6. [ ] Run the full package test suite with `devtools::test()`.
7. [ ] Report focused and full-suite outcomes, including any unavailable PLP
   runtime dependencies.

## Out of scope

- `TLearner$predict()` and public access to fitted models.
- `mu0`, `mu1`, or CATE calculation.
- Adding treatment covariates, changing treatment values, or creating
  treatment-covariate interactions.
- Propensity, overlap, leakage, causal-validity, or performance diagnostics.
- Uncertainty estimates, plots, or policy recommendations.
- Automatic cleanup of partial output artifacts.
- Saving or reloading a complete fitted `TLearner` across sessions.
- Survival or non-binary outcome models.
- New dependencies, exports, or subsequent implementation batches.
