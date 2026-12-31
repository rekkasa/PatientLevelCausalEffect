# Code Implementation Plan

## Overview

Update `XLearner$predict()` in `PatientLevelCausalEffect` so finite out-of-range linear meta-model predictions (`tau_0`, `tau_1`) outside `[-1, 1]` are clamped to `[-1, 1]` instead of aborting prediction, while emitting an allowlisted `ParallelLogger` operational `"warn"` event (`x_learner.predict.meta_clipped`) and a base R `warning(..., call. = FALSE)` reporting per-arm clipped counts. Strict validation of non-finite (`NA`, `NaN`, `Inf`, `-Inf`), misshapen, or non-numeric meta-model outputs and out-of-`[0, 1]` propensity weights remains enforced before any clamping, and the combined `plce` is verified finite before safeguarding to `[-1, 1]` against IEEE-754 floating-point overshoot. The implementation modifies `R/ValidationLogging.R`, `R/LearnerBoundary.R`, regenerated `man/createPlceLearner.Rd`, unit and integration tests in `tests/testthat/`, and the documented invariant in `.project/ARCHITECTURE.md` and `.project/DECISIONS.md`. Scope is strictly limited to Fix 1 from `report.md`; Fix 2 (covariate normalization in `CyclopsLinearMetaModel`), `createXLearnerSettings()`, `SLearner`, and `TLearner` are explicitly out of scope. This is an OHDSI HADES-style R 4.3+ package using R6 learners/adapters, S3 settings, `rlang::abort()`, `ParallelLogger` operational logging, `roxygen2`, and `testthat` edition 3.

## Assumptions

- **Unconditional domain clamping without a new `XLearnerSettings` field**: `validateLearnerSettings()` enforces an exact 6-field schema on `XLearnerSettings`, and `[-1, 1]` is the mathematical domain of binary risk differences. Finite out-of-range `tau_0` and `tau_1` predictions are clamped unconditionally in `XLearner$predict()` without changing `createXLearnerSettings()` or any public function signature.
- **Structured operational `"warn"` log event followed by base R `warning()`**: Because `logPlceEvent()` never configures global `ParallelLogger` appenders, callers without an active appender would not observe a log-only diagnostic. When `clippedTau0Count > 0L || clippedTau1Count > 0L`, `XLearner$predict()` emits `logSLearnerEvent(level = "warn", event = "x_learner.predict.meta_clipped", ...)` immediately before `warning(..., call. = FALSE)` (so the operational event is emitted even when a caller runs under `options(warn = 2)`). Message construction uses `stringr::str_c()` (consistent with `R/LearnerBoundary.R`, avoiding `sprintf("%d", ...)` type sensitivity on numeric counts).
- **Exact boundary values `±1` are not clipped**: Only values strictly `< -1` or `> 1` count as clipped and trigger clamping, logging, and warning. Exact `-1` and `1` predictions pass silently without emitting `x_learner.predict.meta_clipped` or a warning.
- **Coarse operational counts only in logs**: Only `learner_type = "X"`, `clipped_tau0_count`, and `clipped_tau1_count` are logged in `x_learner.predict.meta_clipped` (no `rowId`s, `subjectId`s, or raw min/max prediction values), preserving the package's PHI-safe operational logging contract.
- **Defense-in-depth finiteness guard inside `clampToRiskDifferenceBounds()`**: Because `pmin(pmax(Inf, -1), 1)` silently evaluates to `1` in base R, `clampToRiskDifferenceBounds()` lives at module scope in `R/LearnerBoundary.R` and validates that `values` is a finite, unidimensional base-R numeric vector before calling `pmin(pmax(values, -1), 1)`, preventing any accidental masking of non-finite inputs.
- **Silent floating-point safeguard on `plce`**: After `tau_0` and `tau_1` are validated finite and clamped to `[-1, 1]` and `weight` is validated in `[0, 1]`, `plce <- weight * tau_0 + (1 - weight) * tau_1` is mathematically bounded in `[-1, 1]`. After checking `anyNA(plce) || !all(is.finite(plce))` (which aborts if non-finite), `clampToRiskDifferenceBounds(values = plce)` guards against 1-ulp IEEE-754 rounding overshoot beyond `±1` without emitting a second warning or leaving an unreachable range-abort branch.
- **Training pseudo-outcomes and S/T learners remain unchanged**: `generatePseudoPopulation()` (`R/PseudoPopulation.R`), `fitMetaModel()` (`R/MetaModel.R`), `SLearner$predict()`, `TLearner$predict()`, and `CyclopsLinearMetaModel` (`R/CyclopsLinearMetaModel.R`) remain untouched.

## Language and Stack

- **Language**: R (>= 4.3.0)
- **Key packages**: `R6`, `rlang`, `stringr`, `ParallelLogger`, `Cyclops (>= 4.0.2)`, `PatientLevelPrediction`, `FeatureExtraction`, `Andromeda`, `withr`, `testthat (>= 3.0.0)`, `roxygen2` (no new dependencies)
- **Style conventions**: OHDSI HADES R style — `camelCase` functions/arguments/variables, `PascalCase` R6/S4 classes and `R/*.R` filenames, literal tab indentation, `<-` assignment, braces on all `if`/`else` blocks, named arguments for multi-argument non-variadic calls, explicit `pkg::fn()` qualification, `stringr::str_c()` for string assembly, `rlang::abort()` for errors, base `warning(..., call. = FALSE)` for user warnings, `snake_case` operational log field keys, `<= 100`-character line target

## File Layout

```
PatientLevelCausalEffect/
├── R/
│   ├── LearnerBoundary.R                   (modify)
│   └── ValidationLogging.R                 (modify)
├── man/
│   └── createPlceLearner.Rd                (modify — regenerated via devtools::document())
├── tests/
│   └── testthat/
│       ├── test-validation-logging.R       (modify)
│       └── test-x-learner.R                (modify)
└── .project/
    ├── ARCHITECTURE.md                     (modify)
    └── DECISIONS.md                        (modify)
```

## Module Specs

### `R/ValidationLogging.R` — Modify

**Responsibility**: Allowlist coarse per-arm meta-model clipping counts in operational log metadata validation so `x_learner.predict.meta_clipped` passes `logPlceEvent()` and dispatches to `ParallelLogger::logWarn()` instead of failing silently inside `logSLearnerEvent()`.

**Exported functions**: none (internal module).

**Internal helpers** (not exported):

#### `validateOperationalFields(fields)`

- **Purpose**: Validate that operational log metadata contains only allowlisted keys whose values satisfy their per-field scalar type predicates.
- **Args**:
  - `fields` (`list`): Named list (or empty list) of operational metadata fields passed to `logPlceEvent()`.
- **Returns**: `logical(1L)` — `TRUE` if all field names belong to the allowlist and pass their scalar validators; `FALSE` otherwise.
- **Errors**: none (returns `FALSE`; caller `logPlceEvent()` aborts with `"event and fields must be valid operational metadata."`).
- **Changes**:
  - Add two entries to the `validators` named list (lines 263–271), both mapped to the existing `isCountScalar` predicate (finite, non-`NA`, non-`integer64`, length-1 unidimensional whole-number numeric `>= 0`):
    - `clipped_tau0_count = isCountScalar`
    - `clipped_tau1_count = isCountScalar`
  - No changes to `logPlceEvent()` event-name validation (regex already accepts `"x_learner.predict.meta_clipped"`) or `level = "warn"` dispatch (already routes to `ParallelLogger::logWarn`).
  - Because `logPlceEvent()` sorts `fields` alphabetically by field name, `list(learner_type = "X", clipped_tau0_count = n0, clipped_tau1_count = n1)` formats deterministically as:
    `"PatientLevelCausalEffect event=x_learner.predict.meta_clipped clipped_tau0_count=<n0> clipped_tau1_count=<n1> learner_type=X"`.

**Dependencies**: `ParallelLogger`, `purrr`, `rlang`, `stringr` (unchanged).

**New packages**: none.

---

### `R/LearnerBoundary.R` — Modify

**Responsibility**: Clamp finite out-of-range X-learner meta-model predictions (`tau_0`, `tau_1`) to `[-1, 1]` with an operational `"warn"` log event and base R warning, safeguard `plce` against floating-point rounding overshoot, and document the updated X-learner prediction behavior in `createPlceLearner()`.

**Exported functions** (roxygen documentation update only; signature and code of `createPlceLearner()` unchanged):

#### `createPlceLearner(plceSettings)`

- **Purpose**: Construct an unfitted configured `SLearner`, `TLearner`, or `XLearner` R6 object.
- **Args**:
  - `plceSettings` (`SLearnerSettings`, `TLearnerSettings`, or `XLearnerSettings`): Validated learner configuration object.
- **Returns**: `SLearner`, `TLearner`, or `XLearner` — configured, unfitted R6 learner instance.
- **Errors**: Unchanged (`"plceSettings must inherit from..."`, etc.).
- **Changes**:
  - Update `@details` roxygen prose (lines 793–805) to state that during X-learner prediction, finite out-of-range meta-model predictions (`tau_0`, `tau_1`) outside `[-1, 1]` are clamped to `[-1, 1]` before propensity weighting with a warning and an operational `x_learner.predict.meta_clipped` log event, whereas non-finite predictions abort. Also clean up the stray line break between `binary` and `predictions`.

**Internal R6 method** (not exported; invoked on `XLearner` instances returned by `createPlceLearner()`):

#### `XLearner$predict(data, population)`

- **Purpose**: Score `tau_0`, `tau_1`, propensity `weight`, and combined `plce` for `population$rowId` on `data`, clamping finite out-of-range meta-model extrapolations to `[-1, 1]` with diagnostic logging and a warning.
- **Args**:
  - `data` (`PlceData`): Open, valid `PlceData` store for prediction (never mutated).
  - `population` (`data.frame`): Nonempty data frame containing unique finite whole-number `rowId` values present in `data@population`.
- **Returns**: `data.frame` with columns `rowId` (`numeric`), `tau_0` (`numeric`, finite in `[-1, 1]`), `tau_1` (`numeric`, finite in `[-1, 1]`), `weight` (`numeric`, finite in `[0, 1]`), and `plce` (`numeric`, finite in `[-1, 1]`), ordered to match `population$rowId`, with `stringsAsFactors = FALSE`.
- **Errors**:
  - Aborts via `validateFittedState()`, `validatePlceData()`, or `validateOutcomeModelPredictionPopulation()` on invalid learner state or prediction inputs.
  - Aborts via `validateOutcomeModelPredictions(..., outcomeType = "continuous")` if `tau_0` or `tau_1` is non-numeric, has non-`NULL` `dim`, has wrong length, or contains any `NA`, `NaN`, `Inf`, or `-Inf` (`"Outcome model predictions must contain one finite numeric value per row."`) — strictly before any clamping.
  - Aborts via `validateOutcomeModelPredictions(..., outcomeType = "binary")` if `weight` is non-numeric, wrong length, non-finite, `< 0`, or `> 1` (`"Binary outcome model predictions must be probabilities in [0, 1]."`).
  - Aborts with `"plce must contain finite values in [-1, 1]."` if `plce` contains any `NA`, `NaN`, or non-finite value before floating-point clamping.
  - On any error inside `tryCatch()`, emits `logSLearnerEvent(level = "error", event = "x_learner.predict.failed", fields = list(learner_type = "X"))` and rethrows the original error.
- **Warnings & operational logs**:
  - When `clippedTau0Count > 0L || clippedTau1Count > 0L`:
    1. Emits `logSLearnerEvent(level = "warn", event = "x_learner.predict.meta_clipped", fields = list(learner_type = "X", clipped_tau0_count = clippedTau0Count, clipped_tau1_count = clippedTau1Count))`. Because `logSLearnerEvent()` wraps `logPlceEvent()` in `try(..., silent = TRUE)`, logger failures never abort prediction or suppress the warning.
    2. Emits a single base R warning (`call. = FALSE`):
       `"Clipped X-learner meta-model predictions to [-1, 1] (tau_0: <clippedTau0Count>, tau_1: <clippedTau1Count>)."`
  - When `clippedTau0Count == 0L && clippedTau1Count == 0L`: emits neither the log event nor the warning.
- **Pseudocode** (replacing lines 610–625 of `R/LearnerBoundary.R` immediately after the three `validateOutcomeModelPredictions()` calls):
  ```
  1. Count finite out-of-range meta-model predictions per arm:
     a. clippedTau0Count <- sum(tau_0 < -1 | tau_0 > 1)
     b. clippedTau1Count <- sum(tau_1 < -1 | tau_1 > 1)
  2. If clippedTau0Count > 0L or clippedTau1Count > 0L:
     a. If clippedTau0Count > 0L, clamp tau_0 <- clampToRiskDifferenceBounds(values = tau_0)
        (skip clamping tau_0 when clippedTau0Count == 0L to avoid copying an in-bounds vector).
     b. If clippedTau1Count > 0L, clamp tau_1 <- clampToRiskDifferenceBounds(values = tau_1)
        (skip clamping tau_1 when clippedTau1Count == 0L to avoid copying an in-bounds vector).
     c. Emit structured operational warning event via logSLearnerEvent(
          level = "warn",
          event = "x_learner.predict.meta_clipped",
          fields = list(
            learner_type = "X",
            clipped_tau0_count = clippedTau0Count,
            clipped_tau1_count = clippedTau1Count
          )
        ).
     d. Emit base R warning with call. = FALSE using stringr::str_c():
        "Clipped X-learner meta-model predictions to [-1, 1] (tau_0: <clippedTau0Count>, tau_1: <clippedTau1Count>)."
  3. Compute propensity-weighted treatment effect:
     plce <- weight * tau_0 + (1 - weight) * tau_1
  4. Verify plce is finite:
     If anyNA(plce) or !all(is.finite(plce)), abort with
     "plce must contain finite values in [-1, 1]."
  5. Safeguard plce against IEEE-754 floating-point rounding overshoot at ±1:
     plce <- clampToRiskDifferenceBounds(values = plce)
  6. Construct result data.frame(rowId, tau_0, tau_1, weight, plce, stringsAsFactors = FALSE),
     emit "x_learner.predict.completed", and return result.
  ```

**Internal helpers** (not exported; placed at module scope alongside `logSLearnerEvent()` and `newConfiguredLearner()` in `R/LearnerBoundary.R`):

#### `clampToRiskDifferenceBounds(values)`

- **Purpose**: Project a validated finite numeric vector onto the risk-difference domain `[-1, 1]`.
- **Args**:
  - `values` (`numeric`): Finite, unidimensional base-R numeric vector (including `numeric(0)` or `integer` vectors; rejects `integer64`, matrices/arrays, `NA`, `NaN`, `Inf`, and `-Inf`).
- **Returns**: `numeric` (`double`) — vector of the same length with elements `< -1` mapped to `-1`, elements `> 1` mapped to `1`, and elements in `[-1, 1]` preserved (`numeric(0)` for empty input).
- **Errors**: Aborts via `rlang::abort("values must contain finite numeric values.")` if `!is.numeric(values) || !is.null(dim(values)) || inherits(x = values, what = "integer64") || anyNA(values) || !all(is.finite(values))`.
- **Pseudocode**:
  ```
  1. Check that values is numeric, has NULL dim, does not inherit from "integer64",
     contains no NA/NaN, and has all finite elements; if not, abort with
     "values must contain finite numeric values.".
  2. Return pmin(pmax(values, -1), 1).
  ```

**Dependencies**: `R/OutcomeModelUtilities.R` (`validateOutcomeModelPredictionPopulation`, `validateOutcomeModelPredictions`), `R/ValidationLogging.R` (`validateFittedState`, `validatePlceData`, `logPlceEvent`), `rlang`, `stringr`.

**New packages**: none.

---

### `man/createPlceLearner.Rd` — Modify

**Responsibility**: Installed manual page for `createPlceLearner()`, synchronized with `R/LearnerBoundary.R` roxygen comments.

**Changes**: Regenerated via `devtools::document()` (never hand-edited) so `\details{}` documents X-learner meta-model clamping, warning/logging, and non-finite abort semantics.

---

### `tests/testthat/test-validation-logging.R` — Modify

**Responsibility**: Unit-test operational `"warn"` log dispatch and the new `clipped_tau0_count` and `clipped_tau1_count` allowlist count validators in `validateOperationalFields()`.

**Changes**:
- Add a `test_that` block verifying:
  1. `logPlceEvent(level = "warn", event = "x_learner.predict.meta_clipped", fields = list(learner_type = "X", clipped_tau0_count = 3L, clipped_tau1_count = 0L))` dispatches to `ParallelLogger::logWarn` (mocked via `testthat::local_mocked_bindings`) with exact message:
     `"PatientLevelCausalEffect event=x_learner.predict.meta_clipped clipped_tau0_count=3 clipped_tau1_count=0 learner_type=X"`.
  2. Invalid values for either `clipped_tau0_count` or `clipped_tau1_count` (`NA_real_`, `NaN`, `-1`, `1.5`, `Inf`, `c(0, 1)`, `"1"`, `bit64::as.integer64(1)`) cause `logPlceEvent()` to abort with `"event and fields must be valid operational metadata\\."` without invoking `ParallelLogger::logWarn`.

---

### `tests/testthat/test-x-learner.R` — Modify

**Responsibility**: Update the superseded out-of-range abort expectation and add unit and end-to-end regression coverage for meta-model clamping, warning/log emission, strict non-finite guards, and real Cyclops linear extrapolation.

**Changes**:
1. **Add direct unit test `"clampToRiskDifferenceBounds clamps finite values and rejects non-finite inputs"`**:
   - Verify `clampToRiskDifferenceBounds(numeric(0))` returns `numeric(0)`.
   - Verify exact boundary values `c(-1, 0, 1)` are preserved identically.
   - Verify out-of-range doubles `c(-2.5, -1, -0.25, 0, 1, 1.8)` clamp to `c(-1, -1, -0.25, 0, 1, 1)` and integers `c(-2L, 0L, 2L)` clamp to `c(-1, 0, 1)`.
   - Verify `NA_real_`, `NaN`, `Inf`, `-Inf`, `bit64::as.integer64(1)`, `matrix(0, nrow = 1L, ncol = 1L)`, and `"0.5"` abort with `"values must contain finite numeric values\\."`.
2. **Update existing test `"XLearner prediction validates inputs and component predictions"`**:
   - Remove the `comparatorMeta = c(1.1, 0.2)` entry from `invalidValues` (finite out-of-range predictions now clamp instead of aborting).
   - Expand `invalidValues` so `NA_real_`, `NaN`, `Inf`, and `-Inf` are tested on both `comparatorMeta` (`tau_0`) and `targetMeta` (`tau_1`) and abort with `"finite numeric"` (confirming `Inf`/`-Inf` are never masked by clamping), and both negative (`c(-0.1, 0.2)`) and `> 1` (`c(1.1, 0.2)`) `weights` abort with `"probabilities"`.
3. **Add mocked unit test `"XLearner clamps finite out-of-range meta-model predictions with warning and log event"`** (using `mockXLearnerDependencies()`):
   - **Comparator-only clipping**: `comparatorMeta = c(1.2, -1.5, 0.3)`, `targetMeta = c(0.1, -0.2, 0.4)`, `weights = c(0.75, 0.5, 0.25)`. Assert single warning matching `"Clipped X-learner meta-model predictions to \\[-1, 1\\] \\(tau_0: 2, tau_1: 0\\)\\."`, `tau_0 == c(1, -1, 0.3)`, `tau_1 == c(0.1, -0.2, 0.4)`, `plce == c(0.775, -0.6, 0.375)`, and event sequence `x_learner.predict.started` -> `x_learner.predict.meta_clipped` (`level = "warn"`, `fields = list(learner_type = "X", clipped_tau0_count = 2L, clipped_tau1_count = 0L)`) -> `x_learner.predict.completed`.
   - **Target-only clipping**: `comparatorMeta = c(0.2, -0.3)`, `targetMeta = c(-1.4, 0.5)`, `weights = c(0.25, 0.75)`. Assert warning `(tau_0: 0, tau_1: 1)`, clamped `tau_1 == c(-1, 0.5)`, `plce == c(-0.7, -0.1)`, and `clipped_tau0_count = 0L, clipped_tau1_count = 1L`.
   - **Both-arm clipping**: `comparatorMeta = c(1.5, 0.2)`, `targetMeta = c(-1.2, 2.0)`, `weights = c(0.4, 0.6)`. Assert single warning `(tau_0: 1, tau_1: 2)`, `tau_0 == c(1, 0.2)`, `tau_1 == c(-1, 1)`, `plce == c(-0.2, 0.52)`, and `clipped_tau0_count = 1L, clipped_tau1_count = 2L`.
   - **Exact boundary `±1` no-op**: `comparatorMeta = c(-1, 1)`, `targetMeta = c(1, -1)`, `weights = c(0, 1)`. Assert `testthat::expect_no_warning(...)`, no `x_learner.predict.meta_clipped` event in `state$events`, and exact values returned.
   - **Clipping resilience when operational logging throws**: Set `state$logFails <- TRUE` with `comparatorMeta = c(1.5, 0.2)` and assert `learner$predict()` still emits the base R warning and returns clamped predictions without error.
4. **Add unmocked end-to-end integration test `"XLearner clamps real Cyclops linear meta-model extrapolation and emits allowlisted warn log"`**:
   - Note: `mockXLearnerDependencies()` mocks `logPlceEvent` directly, which would bypass `validateOperationalFields()`. This integration test runs with real PLP + `CyclopsLinearMetaModel` adapters AND real `logPlceEvent()`.
   - Fit a real `XLearner` (using unregularized or weakly regularized `Cyclops::createPrior(priorType = "normal", variance = 100, useCrossValidation = FALSE)`) on deterministic synthetic `PlceData` (e.g., `makeXLearnerIntegrationData(rowsPerArm = 100L)`).
   - Construct a compatible prediction `PlceData` with extreme values on continuous covariate `101` (e.g., `1000` and `-1000`). Query the fitted `private$comparatorMetaModel$predict()` and `private$targetMetaModel$predict()` directly to compute `expectedTau0Clipped` and `expectedTau1Clipped` and assert `expectedTau0Clipped + expectedTau1Clipped > 0L` so the test cannot pass vacuously.
   - Mock **only** `ParallelLogger::logWarn` via `testthat::local_mocked_bindings` (leaving `logPlceEvent()` and `validateOperationalFields()` unmocked) and invoke `learner$predict()`.
   - Assert:
     - Prediction succeeds and emits the clipping warning containing `(tau_0: <expectedTau0Clipped>, tau_1: <expectedTau1Clipped>)`.
     - Captured `ParallelLogger::logWarn` output includes `"PatientLevelCausalEffect event=x_learner.predict.meta_clipped clipped_tau0_count=<expectedTau0Clipped> clipped_tau1_count=<expectedTau1Clipped> learner_type=X"`.
     - Returned `tau_0`, `tau_1`, and `plce` are finite and within `[-1, 1]`, with `plce` equal to `pmin(pmax(weight * tau_0 + (1 - weight) * tau_1, -1), 1)`.
     - The prediction `PlceData` Andromeda tables remain unmodified.

---

### `.project/ARCHITECTURE.md` and `.project/DECISIONS.md` — Modify

**Responsibility**: Keep agent-facing invariant documentation and design rationale synchronized with the updated X-learner prediction contract (per `AGENTS.md`).

**Changes**:
- **`.project/ARCHITECTURE.md`** (`## Invariants & constraints`, **Sign convention** bullet): Replace `"and reject tau_0/tau_1 outside [-1, 1]"` with the clamping invariant: non-finite meta-model predictions still abort, while finite out-of-range `tau_0`/`tau_1` linear extrapolations are clamped to `[-1, 1]` before propensity weighting with a base R warning and an allowlisted `x_learner.predict.meta_clipped` operational log event (`plce` safeguarded to `[-1, 1]`).
- **`.project/DECISIONS.md`**:
  - Under `## Design decisions` (**Benefit-oriented sign convention (`plce = mu0 - mu1`)**), replace `"clamp-reject meta-model predictions outside [-1, 1]"` with clamping finite out-of-range meta-model predictions to `[-1, 1]` (with warning + `x_learner.predict.meta_clipped` log event) while strictly rejecting non-finite outputs.
  - Under `## What changed and why`, prepend a dated entry recording Fix 1, why unconstrained identity-link `Cyclops` `"ls"` meta-models extrapolate outside `[-1, 1]` in tail patients, why clamping is unconditional rather than controlled by a settings flag, and referencing `.project/TASKS/016-clamp-x-learner-meta-predictions.md`.

## Data Flow

```
CyclopsLinearMetaModel$predict() / PlpOutcomeModel$predict()
  └─> raw numeric vectors: tau_0, tau_1, weight
        ↓
OutcomeModelUtilities.R :: validateOutcomeModelPredictions()
  ├─> tau_0, tau_1 ("continuous"): abort on non-numeric / dim / wrong length / NA / NaN / ±Inf
  └─> weight ("binary"): abort on non-finite or outside [0, 1]
        ↓
LearnerBoundary.R :: XLearner$predict()
  ├─> count clippedTau0Count, clippedTau1Count (strictly < -1 or > 1)
  ├─> if clippedTau0Count > 0L || clippedTau1Count > 0L:
  │     ├─> clampToRiskDifferenceBounds() on out-of-range arm vector(s)
  │     ├─> logSLearnerEvent("warn", "x_learner.predict.meta_clipped", fields)
  │     │     └─> ValidationLogging.R :: logPlceEvent()
  │     │           └─> validateOperationalFields() [clipped_tau0_count, clipped_tau1_count]
  │     │                 └─> ParallelLogger::logWarn()
  │     └─> base::warning(..., call. = FALSE)
  ├─> plce <- weight * tau_0 + (1 - weight) * tau_1
  ├─> abort if anyNA(plce) || !all(is.finite(plce))
  └─> plce <- clampToRiskDifferenceBounds(values = plce)
        ↓
data.frame(rowId, tau_0, tau_1, weight, plce)
  [all finite; tau_0, tau_1, plce in [-1, 1]; weight in [0, 1]]
```

## Execution Checklist

1. [ ] Add `clipped_tau0_count = isCountScalar` and `clipped_tau1_count = isCountScalar` to `validators` inside `validateOperationalFields()` in `R/ValidationLogging.R`.
2. [ ] Add module-scope internal helper `clampToRiskDifferenceBounds(values)` (with finite-numeric defense-in-depth validation and HADES tab indentation) in `R/LearnerBoundary.R`.
3. [ ] Update `XLearner$predict()` in `R/LearnerBoundary.R` to count finite out-of-range `tau_0`/`tau_1` predictions, clamp affected arm vectors via `clampToRiskDifferenceBounds()`, emit `logSLearnerEvent(level = "warn", event = "x_learner.predict.meta_clipped", ...)` followed by `warning(..., call. = FALSE)` via `stringr::str_c()`, verify `plce` finiteness, and apply `clampToRiskDifferenceBounds(values = plce)`.
4. [ ] Update the `@details` roxygen block on `createPlceLearner()` in `R/LearnerBoundary.R` to document X-learner meta-model prediction clamping and strict non-finite abort behavior.
5. [ ] Run `devtools::document()` and confirm `man/createPlceLearner.Rd` regenerates cleanly with no `NAMESPACE` changes.
6. [ ] Add `"warn"` dispatch and `clipped_tau0_count`/`clipped_tau1_count` allowlist validation tests (valid + invalid scalar cases) to `tests/testthat/test-validation-logging.R`.
7. [ ] Add direct unit tests for `clampToRiskDifferenceBounds()` in `tests/testthat/test-x-learner.R` covering empty vectors, exact `±1` bounds, out-of-range doubles/integers, and rejection of non-finite/non-vector inputs.
8. [ ] Update `"XLearner prediction validates inputs and component predictions"` in `tests/testthat/test-x-learner.R` to remove the `comparatorMeta = c(1.1, 0.2)` error expectation and expand `NA_real_`, `NaN`, `Inf`, `-Inf`, and out-of-range `weights` abort assertions.
9. [ ] Add mocked unit tests in `tests/testthat/test-x-learner.R` covering `tau_0`-only clipping, `tau_1`-only clipping, both-arm clipping, exact `-1`/`1` boundary no-op, and logging-failure resilience during clipping.
10. [ ] Add an unmocked end-to-end integration test in `tests/testthat/test-x-learner.R` exercising real `CyclopsLinearMetaModel` linear extrapolation outside `[-1, 1]` and the real `logPlceEvent()` -> `validateOperationalFields()` -> `ParallelLogger::logWarn()` pipeline.
11. [ ] Update `.project/ARCHITECTURE.md` and `.project/DECISIONS.md` to record the revised X-learner meta-model clamping invariant and rationale.
12. [ ] Run `devtools::test()` and `devtools::check()` (or `R CMD check`) to confirm all tests pass with 0 errors and 0 unexpected warnings, and inspect `git diff` to verify HADES style compliance and confirm Fix 2 / unrelated modules remain untouched.
