# Code Implementation Plan

## Overview

Continue only the unfinished `PlceData` construction and extraction work from
`01-foundation-catedata.md`; the completed package foundation, settings, SQL,
and prior fixes remain unchanged. Cycle 3 deadlocked because its fix correctly
switched to supported Andromeda `$`/`[[` table access and assignment, but left
an incompatible `integer64` validator and `bit64` fixtures in place.
FeatureExtraction 3.14.0 creates `CovariateData` identifier columns as DuckDB
`DOUBLE`, while DatabaseConnector 8.0.0 returns database integers as base-R
numeric values by default. Writing a `bit64::integer64` vector into those
tables does not merely drop its class: DuckDB receives the vector's underlying
double bit pattern, producing tiny non-ID values. The corrected contract uses
finite, whole-valued base-R numeric IDs throughout, preserves uniqueness and
foreign-key checks, and removes `bit64` coercion from fixtures.

The continuation also corrects API mismatches that the Cycle 3 mocks had not
reached: the installed FeatureExtraction API requires exactly one of
`connection` and `connectionDetails`, recognizes class `covariateSettings`,
and needs `cohortTableIsTemp = TRUE`, `cohortIds = -1`, and the physical
`row_id` field for the snake-case temporary table. Public camelCase names and
signatures remain unchanged. Scope remains `Docs: readme-only`; no vignette
directory exists, and no vignette will be created.

## Language and Stack

- **Language**: R >= 4.3.
- **Runtime APIs**: FeatureExtraction 3.14.0, Andromeda 1.2.1,
  DatabaseConnector 8.0.0, DuckDB, dplyr, methods, rlang, and withr.
- **Testing**: testthat edition 3 with mocked source-database boundaries and
  real temporary Andromeda stores.
- **Conventions**: retain camelCase for the existing public HADES API;
  use `snake_case` internally, explicit namespaces, native `|>`, named
  arguments on separate lines, and an 80-character line limit.

## File Layout

```text
PatientLevelCausalEffect/
├── R/
│   ├── cate-data-class.R                    (modify)
│   └── get-db-cate-data.R                   (modify)
├── tests/
│   └── testthat/
│       ├── helper-load.R                    (modify)
│       ├── test-plce-data.R                 (modify)
│       └── test-get-db-cate-data.R          (modify)
└── README.md                                (new)
```

No package-foundation, study-settings, SQL, namespace, or dependency file is
part of this continuation.

## Module Specs

### `R/cate-data-class.R` — Modify

**Responsibility**: Align the existing `PlceData` identifier representation
with FeatureExtraction/Andromeda while retaining all semantic key checks.

**Interface Contract — exported S4 `PlceData` class**

- `PlceData` continues to extend `FeatureExtraction::CovariateData` and to add
  `population`, `outcomes`, and `studySettings` slots.
- `population$rowId`, `population$subjectId`,
  `population$cohortDefinitionId`, `outcomes$rowId`, `outcomes$outcomeId`,
  `covariates$rowId`, and `covariates$covariateId` are base-R `numeric`
  vectors containing only finite, nonmissing whole numbers. This is the
  in-memory form of the FeatureExtraction/Andromeda `DOUBLE` schema, not an
  `integer64` requirement.
- `population$rowId` remains unique. Outcome and covariate row IDs must belong
  to `population$rowId`, and outcome IDs must belong to
  `studySettings$outcomeIds`.
- All other existing table columns, treatment coding, S4 inheritance, and
  caller-owned Andromeda lifecycle requirements remain unchanged.

**Pseudocode — internal validation and construction**

Internal helper:

```r
check_id_column <- function(
  values,
  column_name,
  table_name
)
```

1. Collect each lazy table exactly once in `check_plce_data_contract()`.
2. For each identifier column, pass the collected vector to
   `check_id_column()`.
3. Require an unclassed base-R double vector; explicitly reject
   `bit64::integer64` so its backing bits cannot be mistaken for numeric IDs.
4. Reject missing, infinite, `NaN`, or fractional values with
   `<table>$<column> must contain nonmissing finite whole-number numeric
   values.`
5. Run the existing uniqueness, treatment-domain, row foreign-key, and
   outcome-ID-domain checks against the validated numeric vectors.
6. Leave `collect_table()`, supported Andromeda `$` access, S4 promotion, and
   failed-construction cleanup behavior intact.

Internal constructor:

```r
new_plce_data <- function(
  covariate_data,
  population,
  outcomes,
  study_settings
)
```

1. Validate the revised numeric-ID contract before S4 promotion.
2. Promote the same open `CovariateData` store to `PlceData` and attach the
   existing lazy population/outcome tables and settings.
3. Close the local store and preserve the original condition if validation or
   promotion fails.

### `R/get-db-cate-data.R` — Modify

**Responsibility**: Use the installed DatabaseConnector and
FeatureExtraction APIs correctly while preserving extraction ownership and
cleanup.

**Interface Contract — `getDbCateData()`**

Function:

```r
getDbCateData <- function(
  connectionDetails,
  cdmDatabaseSchema,
  cohortDatabaseSchema,
  cohortTable,
  cateStudySettings,
  covariateSettings,
  outcomeDatabaseSchema = cohortDatabaseSchema,
  outcomeTable = cohortTable,
  tempEmulationSchema = NULL
)
```

Args:

- `connectionDetails` (`DatabaseConnector::ConnectionDetails`): opens the one
  source connection shared by treatment, outcome, and covariate extraction.
- `cdmDatabaseSchema` (`character(1)`): identifies the OMOP CDM v5 schema used
  by FeatureExtraction and population SQL.
- `cohortDatabaseSchema` (`character(1)`): identifies the schema containing
  the pre-instantiated target and comparator cohorts.
- `cohortTable` (`character(1)`): identifies the standard source cohort table
  containing treatment episodes.
- `cateStudySettings` (`CateStudySettings`): controls treatment IDs, outcome
  IDs, washout, episode selection, and retained outcome history.
- `covariateSettings` (`FeatureExtraction` `covariateSettings`): controls the
  baseline sparse covariates extracted for every temporary-population row.
- `outcomeDatabaseSchema` (`character(1)`, defaults to cohort schema):
  identifies the schema containing pre-instantiated outcome cohorts.
- `outcomeTable` (`character(1)`, defaults to cohort table): identifies the
  standard cohort table containing configured outcome episodes.
- `tempEmulationSchema` (`character(1)` or `NULL`): supplies the schema used by
  SqlRender and DatabaseConnector when a dialect emulates temporary tables.

Returns:

- `PlceData` (S4): one open caller-owned Andromeda store whose population,
  outcome, and sparse-covariate identifiers are aligned finite whole-valued
  numerics; the source connection and temporary source table are closed.

Errors:

- Abort before connecting for invalid scalar schema/table arguments, a
  non-`CateStudySettings` object, a value not inheriting the actual
  FeatureExtraction class `covariateSettings`, or invalid connection details.
- Propagate connection, SQL, FeatureExtraction, numeric-ID contract, and S4
  construction errors after attempting temporary-table, source-connection,
  and untransferred-local-store cleanup.

Worked Examples:

1. `getDbCateData(connectionDetails = list(), cdmDatabaseSchema = "cdm",
   cohortDatabaseSchema = "results", cohortTable = "cohort",
   cateStudySettings = list(), covariateSettings = list())` -> error
   `cateStudySettings must inherit from CateStudySettings.`

The exact condition was machine-verified with an independent base-R
`inherits()` contract guard and `conditionMessage()`.

**Pseudocode — extraction integration**

1. Update argument validation to require class `covariateSettings`, matching
   objects returned by FeatureExtraction's public settings constructors.
2. Extend `insert_source_table()` to receive `temp_emulation_schema`; call
   `DatabaseConnector::insertTable()` with `tempTable = TRUE`,
   `camelCaseToSnakeCase = TRUE`, and the supplied emulation schema. This
   creates physical `cohort_definition_id` and `row_id` names expected by
   FeatureExtraction SQL.
3. Keep the already-open source `connection` as the sole connection argument
   to `FeatureExtraction::getDbCovariateData()`; do not also pass
   `connectionDetails`.
4. Mark the population table temporary with `cohortTableIsTemp = TRUE`, select
   all treatment cohort IDs with `cohortIds = -1`, and set
   `rowIdField = "row_id"`. Do not use deprecated `cohortId = 0L`, which both
   warns and filters out the target/comparator rows.
5. Pass the CDM schema, covariate settings, and temporary-emulation schema as
   before; allow FeatureExtraction to return its actual numeric-keyed
   `CovariateData` store.
6. Assign numeric population and outcome data frames through the supported
   Andromeda `$<-` API, retrieve their lazy handles through `$`, and construct
   `PlceData` with `new_plce_data()`.
7. Preserve the existing deferred source-table drop, disconnect, local-store
   cleanup, and ownership-transfer sequence.

### `tests/testthat/*.R` — Modify

**Responsibility**: Replace corrupting fixtures and verify the precise
FeatureExtraction integration arguments that Cycle 3 did not exercise.

- In `helper-load.R`, build all ID columns with ordinary whole-valued numeric
  vectors, not `bit64::as.integer64()`. Add a covariate-settings fixture with
  the real `covariateSettings` class.
- In `test-plce-data.R`, verify successful construction preserves exact IDs
  after Andromeda round trips; cover missing, fractional, non-finite, and
  explicitly `integer64` IDs as contract failures; retain uniqueness,
  treatment, foreign-key, S4 inheritance, and cleanup assertions.
- In `test-get-db-cate-data.R`, use the lowercase settings class and capture
  mocked call arguments. Assert snake-case temporary insertion, propagation of
  `tempEmulationSchema`, exactly one FeatureExtraction connection source,
  `cohortTableIsTemp = TRUE`, `cohortIds = -1`, and
  `rowIdField = "row_id"`.
- Keep SQL-rendering and source-disconnect tests as regression coverage. Do not
  weaken expectations merely to accept denormal values produced from a
  `bit64` backing representation.

## Data Flow

```text
DatabaseConnector::querySql()
  -> base-R numeric population/outcome IDs (default integer conversion)
  -> insert_source_table(camelCaseToSnakeCase = TRUE)
  -> temporary source columns cohort_definition_id + row_id
       |
       +-> FeatureExtraction::getDbCovariateData(
             connection only,
             cohortTableIsTemp = TRUE,
             cohortIds = -1,
             rowIdField = "row_id"
           )
           -> numeric-keyed CovariateData / Andromeda store
       |
       +-> outcome SQL -> numeric-keyed outcome data frame
  -> supported Andromeda assignment of population and outcomes
  -> numeric whole-value, uniqueness, and foreign-key validation
  -> PlceData sharing the CovariateData store
  -> source temporary table dropped and source connection disconnected
```

The behavioral row-ID contract is unchanged: IDs must be exact, unique where
required, and aligned across all tables. Only the incompatible R storage-class
claim changes from `integer64` to the numeric representation supplied and
stored by the pinned HADES APIs.

## Execution Checklist

### Phase 1 — Implementation

1. [x] [IMPL] `R/cate-data-class.R`: replace the `integer64` class check with
   finite, nonmissing, whole-valued base-R numeric ID validation.
2. [x] [IMPL] `R/cate-data-class.R`: collect each table once and retain all
   uniqueness, treatment, foreign-key, construction, and cleanup checks.
3. [x] [IMPL] `R/get-db-cate-data.R`: validate the actual lowercase
   FeatureExtraction `covariateSettings` class.
4. [x] [IMPL] `R/get-db-cate-data.R`: insert the temporary population with
   snake-case columns and propagate `tempEmulationSchema`.
5. [x] [IMPL] `R/get-db-cate-data.R`: call FeatureExtraction with only the open
   connection, temporary-table mode, all cohort IDs, and `row_id`.
6. [x] [IMPL] `R/cate-data-class.R` and `R/get-db-cate-data.R`: update roxygen2
   data-contract wording without changing exports or public signatures.
7. [x] [IMPL] `NAMESPACE`: run `devtools::document()` and verify no public API
   or generated namespace entry changes.

### Phase 2 — Write tests

8. [x] [TEST] `test-plce-data.R`: test `new_plce_data()` accepts exact numeric
   fixtures and preserves IDs through Andromeda storage.
9. [x] [TEST] `test-plce-data.R`: test `new_plce_data()` rejects missing,
   fractional, non-finite, integer64, duplicate, and out-of-domain IDs.
10. [x] [TEST] `test-plce-data.R`: test `new_plce_data()` retains S4 inheritance
    and closes an owned partial store after failure.
11. [x] [TEST] `test-get-db-cate-data.R`: test `getDbCateData()` validates the
    actual `covariateSettings` class before connecting.
12. [x] [TEST] `test-get-db-cate-data.R`: test `getDbCateData()` supplies the
    exact temporary-table, connection, cohort-selection, row-field, and
    emulation-schema arguments required by FeatureExtraction.
13. [x] [TEST] `test-get-db-cate-data.R`: test `getDbCateData()` returns aligned
    numeric IDs and preserves success/failure resource cleanup.

### Phase 3 — Verify tests

14. [x] [TEST] `test-plce-data.R`: run `testthat::test_file()` and verify all
    pass.
15. [x] [TEST] `test-get-db-cate-data.R`: run `testthat::test_file()` and verify
    all pass.
16. [x] [TEST] `tests/testthat.R`: run `devtools::test()` and verify the full
    suite passes without warnings or leaked DatabaseConnector/Andromeda
    resources.

### Phase 4 — Documentation

17. [x] [DOCS] `README.md`: Usage: document the unchanged camelCase
    `getDbCateData()` call, caller-owned Andromeda lifecycle, and temporary
    source-table flow.
18. [x] [DOCS] `README.md`: Data Contract: document whole-valued numeric IDs,
    uniqueness, and population/outcome/covariate row-key relationships.
19. [x] [DOCS] build gate: render everything this task touched and verify it
    builds cleanly.

## Test Results

### Cycle 1 (of 3)
#### Code Bugs
test-plce-data.R:8 — new_plce_data() expected a PlceData, got an invalid S4
object because the CateStudySettings value cannot occupy the list studySettings
slot.
test-get-db-cate-data.R:84 — getDbCateData() expected a PlceData, got the same
invalid S4 studySettings-slot error.
test-get-db-cate-data.R:162 — getDbCateData() expected aligned numeric IDs, got
the same invalid S4 studySettings-slot error before return.

#### Pre-existing Failures
None.

### Cycle 2 (of 3)
#### Code Bugs
None.

#### Test Bugs (self-fixed)
None.

#### Spec Example Conflicts
None.

#### Pre-existing Failures
None.

## Code Bug Fixes (Cycle 1)
1. [x] Fix: make the `PlceData` S4 `studySettings` slot accept the contracted
   `CateStudySettings` value (`test-plce-data.R:8`).
2. [x] Fix: make `getDbCateData()` construct `PlceData` without the invalid
   `studySettings` slot error (`test-get-db-cate-data.R:84`).
3. [x] Fix: allow `getDbCateData()` to return aligned numeric IDs after valid
    construction (`test-get-db-cate-data.R:162`).
