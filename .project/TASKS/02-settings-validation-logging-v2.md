# Code Implementation Plan

## Overview

Resolve only the remaining extraction lifecycle failure from the completed
settings/validation/logging task. The root cause is a logging-contract defect:
`getDbCateData()` correctly supplies the coarse, non-sensitive
`outcome_count`, but `log_cate_event()` omits that field from its allowlist and
aborts before caller-configured `ParallelLogger` is invoked. The extraction
field construction and the three existing extraction test boundaries are
therefore retained; settings, validators, learner shells, extraction logic,
and all previously verified fixes are not re-planned.

**Further Notes:** `.project/ISSUES.md` records the three failures as
pre-existing after Cycle 3. This continuation converts that historical label
into one explicit logging-contract defect, proved by a direct
`log_cate_event()` regression test before relying on extraction integration
tests. The unchanged extraction scenarios at the former failing locations are
acceptance coverage, so another test-versus-code classification is not left
ambiguous. No `vignettes/` directory exists, and `Docs: readme-only` is
preserved.

## Language and Stack

- **Language**: R >= 4.3.
- **Runtime packages**: `ParallelLogger`, `purrr`, `rlang`, and `stringr`.
- **Testing**: testthat edition 3 with package-local and ParallelLogger mocked
  bindings.
- **Conventions**: preserve public `camelCase` APIs; use `snake_case` for
  internal functions, variables, and event-field keys; use explicit package
  namespaces, native `|>`, named arguments one per line, and an 80-character
  line limit.
- **Logging ownership**: PatientLevelCausalEffect emits messages through the caller's current
  ParallelLogger configuration and never creates appenders, changes thresholds,
  or writes a logging destination itself.

## File Layout

```text
PatientLevelCausalEffect/
├── R/
│   └── validation-logging.R                  (modify)
├── tests/
│   └── testthat/
│       ├── test-validation-logging.R         (modify)
│       └── test-get-db-cate-data.R           (modify tests only)
└── README.md                                 (modify)
```

`R/get-db-cate-data.R` is intentionally absent: its use of
`fields = list(stage = "database", outcome_count = ...)` already expresses the
intended extraction contract and requires no source change.

## Module Specs

### `R/validation-logging.R` — Modify

**Responsibility**: Make the operational metadata validator accept the
non-sensitive extraction outcome count while retaining strict rejection of
unknown or sensitive fields and best-effort dispatch to caller-configured
ParallelLogger.

No exported function or public signature changes. `getDbCateData()` remains
the existing camelCase public extraction API; only the package-internal event
metadata contract it consumes changes.

**Interface Contract — internal `log_cate_event()`**

Function:

```r
log_cate_event <- function(
  level = c("info", "warn", "error", "debug"),
  event,
  fields = list()
)
```

Args:

- `level` (`character(1)`): selects the caller-configured ParallelLogger level
  function used to emit the event.
- `event` (`character(1)`): nonempty dotted snake-case operational event name
  rendered after `PatientLevelCausalEffect event=`.
- `fields` (`named list`, default `list()`): scalar, non-sensitive operational
  metadata rendered in name-sorted order. Permitted keys are `learner_type`,
  `outcome_id`, `stage`, `row_count`, `feature_count`, `outcome_count`, and
  `elapsed_seconds`; `outcome_count` is the nonnegative whole number of outcome
  cohort definitions configured for extraction.

Returns:

- `NULL`, invisibly, after an attempted dispatch. The function does not return
  logger output or alter global logging configuration.

Errors:

- Abort with `event and fields must be valid operational metadata.` when the
  event name, field names, scalar shape, or field value domain is invalid.
- Reject unknown keys, including connection details, credentials, subject or
  row identifiers, dates, model payloads, and condition text.
- Swallow only errors raised by caller-configured ParallelLogger dispatch so a
  logger/appender failure cannot replace an operation result or its original
  error.

Worked Examples:

1. With a mocked info logger,
   `log_cate_event(level = "info", event = "extraction.started", fields =
   list(stage = "database", outcome_count = 2L))` -> `invisible(NULL)`, and the
   logger receives exactly
   `"PatientLevelCausalEffect event=extraction.started outcome_count=2 stage=database"`.
2. `log_cate_event(level = "info", event = "extraction.started", fields =
   list(connection_details = "secret"))` -> error
   `event and fields must be valid operational metadata.`

The first message and second condition were machine-generated with independent
base-R sorting/formatting and allowlist-predicate expressions before the
pseudocode below was written.

**Pseudocode — internal `log_cate_event()`**

Internal helper:

```r
validate_operational_fields <- function(
  fields
)
```

1. Keep the existing dotted snake-case event-name predicate.
2. Define one explicit metadata schema containing the existing six keys plus
   `outcome_count`; do not admit arbitrary names merely because values are
   scalar.
3. Require count fields, including `outcome_count`, to be finite,
   nonmissing, nonnegative whole-number scalar numeric values. Retain precise
   scalar domains for the existing character, identifier, and elapsed-time
   fields so list payloads cannot bypass the non-sensitive boundary.
4. Return the existing generic metadata error for any invalid key or value,
   without rendering the rejected value into the error or a log message.
5. Sort accepted fields by name and retain the existing stable message format.
6. Dispatch through the existing level-specific `ParallelLogger::log*()`
   function. Keep logger errors isolated and do not configure ParallelLogger.
7. Glance-check the extraction example: `outcome_count = 2L` follows the count
   branch, sorts before `stage`, and reaches the info logger.

### `tests/testthat/test-validation-logging.R` — Modify

**Responsibility**: Lock the corrected metadata contract at its direct unit
boundary, independently of extraction mocks.

**Pseudocode — logging contract tests**

1. Extend the existing `log_cate_event()` test with a mocked
   `ParallelLogger::logInfo()` and the exact extraction start input from the
   worked example.
2. Assert invisible `NULL` and the exact sorted message, proving
   `outcome_count` passes validation before dispatch.
3. Add table-driven invalid-value checks for missing, negative, fractional,
   non-finite, and nonscalar `outcome_count` values.
4. Assert a representative sensitive/unknown key such as
   `connection_details` is rejected with the exact generic metadata error and
   is never sent to ParallelLogger.
5. Retain the existing event-name, level dispatch, wrapper value/error
   preservation, and no-reconfiguration assertions.

### `tests/testthat/test-get-db-cate-data.R` — Modify Tests Only

**Responsibility**: Verify the public extraction boundary emits the corrected
metadata without weakening the three scenarios that previously aborted at
event start.

**Pseudocode — extraction integration tests**

1. Extend the lifecycle-event mock to capture `level`, `event`, and `fields`,
   not only event names.
2. Assert `extraction.started` receives exactly `stage = "database"` and
   `outcome_count = 2L`; assert completion retains both fields and adds one
   finite, nonnegative `elapsed_seconds` value.
3. Do not add `log_cate_event()` mocks to the integration-arguments,
   ID/cleanup, or extraction-failure scenarios formerly at lines 138, 216, and
   257. Their passage through the real metadata validator is required
   regression coverage.
4. In the failure scenario, continue to assert the original
   `population extraction failed` condition and source disconnection, proving
   logging neither masks the error nor bypasses cleanup.

## Data Flow

```text
getDbCateData()
  -> fields(stage = "database", outcome_count = length(outcomeIds))
  -> with_cate_event("extraction", fields, extraction code)
  -> log_cate_event("extraction.started", fields)
  -> explicit non-sensitive metadata schema accepts outcome_count
  -> caller-configured ParallelLogger::logInfo(stable message)
  -> unchanged extraction and cleanup
  -> completed event adds elapsed_seconds, or failed event preserves error
```

The direct logging test identifies the source contract independently. The
integration test verifies field construction, while the three unchanged
formerly failing extraction scenarios verify that neither a test mock nor a
different extraction path conceals the regression.

## Execution Checklist

### Phase 1 — Implementation

1. [x] [IMPL] `R/validation-logging.R`: add `outcome_count` to the explicit
   non-sensitive operational metadata schema as a finite, nonnegative,
   whole-number scalar count.
2. [x] [IMPL] `R/validation-logging.R`: centralize per-field scalar/domain
   validation without changing event formatting, ParallelLogger dispatch,
   logger-failure isolation, or global logger state.
3. [x] [IMPL] `R/get-db-cate-data.R`: inspect only and confirm the existing
   `stage` plus `outcome_count` construction remains unchanged; do not alter
   extraction, validation, ownership, or cleanup code.

### Phase 2 — Write tests

4. [x] [TEST] `test-validation-logging.R`: test `log_cate_event()` accepts and
   deterministically formats extraction `outcome_count` metadata.
5. [x] [TEST] `test-validation-logging.R`: test `log_cate_event()` rejects
   invalid counts and sensitive or unknown metadata before logger dispatch.
6. [x] [TEST] `test-get-db-cate-data.R`: test `getDbCateData()` supplies exact
   start/completion extraction fields while preserving caller logger ownership.
7. [x] [TEST] `test-get-db-cate-data.R`: test `getDbCateData()` retains the
   three formerly failing real-validator scenarios and preserves extraction
   errors and cleanup without metadata mocks.

### Phase 3 — Verify tests

8. [x] [TEST] `test-validation-logging.R`: run `testthat::test_file()` and
   verify all pass.
9. [x] [TEST] `test-get-db-cate-data.R`: run `testthat::test_file()` and verify
   all pass, including the three prior event-start failures.
10. [x] [TEST] `tests/testthat.R`: run the full package suite and verify the
    previously fixed settings, validator, learner-shell, and extraction tests
    remain green with no new classification required.

### Phase 4 — Documentation

11. [x] [DOCS] `README.md`: Setup: document that extraction lifecycle events
    use caller-configured ParallelLogger and include only coarse `stage`,
    configured outcome count, and elapsed-time metadata—never connection,
    credential, subject, row, date, or model payload data.
12. [x] [DOCS] build gate: render everything this task touched and verify it
     builds cleanly.

## Test Results

### Cycle 1 (of 3)
#### Coverage
`log_cate_event()` — `test-validation-logging.R`, "event logging formats
extraction counts deterministically" and "event logging rejects unsafe outcome
count metadata before dispatch".
`getDbCateData()` — `test-get-db-cate-data.R`, "getDbCateData emits sanitized
extraction lifecycle events"; real-validator integration, ID/cleanup, and
failure scenarios passed.

#### Code Bugs
None.

#### Test Bugs (self-fixed)
`test-get-db-cate-data.R`:139, 218, 277 — changed mocked `connect()` argument
from `connection_details` to `connectionDetails`; the public call uses the
camel-case argument, so the old mocks rejected it before their assertions.

#### Spec Example Conflicts
None. The worked extraction-start message independently matched the stated
sorted value.

#### Pre-existing Failures
None. Baseline mock-signature failures were self-fixed above.
