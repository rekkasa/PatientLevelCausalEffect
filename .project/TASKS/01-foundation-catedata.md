# Code Implementation Plan

## Overview

Build the reproducible R-package foundation and the first two runtime modules:
study settings plus database extraction into an outcome-neutral, DuckDB-backed
S4 `PlceData` object. `PlceData` extends
`FeatureExtraction::CovariateData`, keeps treatment episodes separate from
outcome events, and owns the local Andromeda data needed by later learner
tasks. Settings/Validation/Logging and CATE Learners/PLP Outcome Models are
deferred to later task files; this task performs only the argument and data
contract checks needed to construct valid extraction objects. Package metadata
uses development version `0.0.0.9000` and an MIT license as source-package
defaults because release policy and licensing were not otherwise selected.
This revision resolves the open naming blocker by using HADES-style
`camelCase` for exported APIs, their arguments, and public data fields while
retaining `snake_case` for internal helpers and variables.

## Language and Stack

- **Language**: R >= 4.3.
- **Package system**: roxygen2-generated `NAMESPACE`, testthat edition 3, and
  `renv` lockfile-based development reproducibility.
- **Runtime packages**: `Andromeda`, `DatabaseConnector`,
  `FeatureExtraction`, `SqlRender`, `dplyr`, `methods`, `rlang`, `tibble`, and
  `withr`.
- **Development packages**: `devtools`, `renv`, `roxygen2`, and `testthat`.
- **Storage**: temporary local DuckDB storage owned by an Andromeda-backed
  `PlceData`; source data remains in an OMOP CDM v5 database.
- **Conventions**: HADES-style `camelCase` public R identifiers,
  `snake_case` internal helpers and variables, PascalCase S4 class names,
  native `|>`, tidyverse operations, explicit package namespaces, named
  arguments one per line, and an 80-character line limit.

## File Layout

```text
PatientLevelCausalEffect/
├── DESCRIPTION                                      (new)
├── LICENSE                                          (new)
├── LICENSE.md                                       (new)
├── NAMESPACE                                        (generated)
├── README.md                                        (new)
├── .Rbuildignore                                    (new)
├── .gitignore                                       (new)
├── renv.lock                                        (new)
├── renv/
│   ├── activate.R                                   (new)
│   └── settings.json                                (new)
├── R/
│   ├── package.R                                    (new)
│   ├── study-settings.R                             (new)
│   ├── cate-data-class.R                            (new)
│   └── get-db-cate-data.R                           (new)
├── inst/
│   └── sql/
│       └── sql_server/
│           ├── CreateCatePopulation.sql             (new)
│           └── GetCateOutcomes.sql                  (new)
└── tests/
    ├── testthat.R                                   (new)
    └── testthat/
        ├── test-study-settings.R                    (new)
        ├── test-plce-data.R                         (new)
        └── test-get-db-cate-data.R                  (new)
```

## Module Specs

### `DESCRIPTION`, reproducibility files, and `R/package.R` — New

**Responsibility**: Establish an installable, reproducible HADES-style source
package without implementing learner, logging, or release tooling.

- Set package name `PatientLevelCausalEffect`, type `Package`, version `0.0.0.9000`, UTF-8
  encoding, MIT license, R >= 4.3, testthat edition 3, and roxygen markdown.
- Put runtime packages listed above in `Imports`; put development-only packages
  in `Suggests`. Do not attach packages in `.onLoad()` or call `library()`.
- Declare `FeatureExtraction::CovariateData` as an S4 dependency through
  `methods` imports and roxygen class imports.
- Add package-level roxygen documentation in `R/package.R`; let
  `devtools::document()` generate `NAMESPACE`.
- Initialize bare `renv`, snapshot both runtime and development dependencies,
  and commit `renv.lock`, `renv/activate.R`, and `renv/settings.json`. Do not
  commit the private `renv/library`, staging, or sandbox contents.
- Ignore `.Rproj.user`, R history/session files, test output, and local
  Andromeda/DuckDB files in `.gitignore`; list non-package project files and
  `renv` infrastructure as appropriate in `.Rbuildignore`.

### `R/study-settings.R` — New

**Responsibility**: Construct the immutable extraction/study rule record that
is stored with `PlceData` and consumed by later outcome-specific learners.

**Interface Contract**

#### `createCateStudySettings()`

Signature:

```r
createCateStudySettings <- function(
  targetId,
  comparatorId,
  outcomeIds,
  riskWindowStart = 1L,
  riskWindowEnd = 365L,
  washoutPeriod = 0L,
  firstExposureOnly = TRUE,
  includeAllOutcomes = TRUE,
  requireTimeAtRisk = TRUE,
  minTimeAtRisk = 1L,
  removeSubjectsWithPriorOutcome = TRUE,
  priorOutcomeLookback = 99999L
)
```

Args:

- `targetId` (`integer(1)`): cohort definition ID encoded as treatment `1`.
- `comparatorId` (`integer(1)`): distinct cohort definition ID encoded as
  treatment `0`.
- `outcomeIds` (`integer`): nonempty, unique outcome cohort IDs retained for
  later outcome selection.
- `riskWindowStart` (`integer(1)`, default `1L`): first eligible outcome day
  relative to treatment index day.
- `riskWindowEnd` (`integer(1)`, default `365L`): last eligible outcome day
  relative to treatment index day.
- `washoutPeriod` (`integer(1)`, default `0L`): prior days required without
  either study treatment before an index episode.
- `firstExposureOnly` (`logical(1)`, default `TRUE`): whether extraction keeps
  only each subject's earliest qualifying target/comparator episode.
- `includeAllOutcomes` (`logical(1)`, default `TRUE`): whether a later learner
  may count all in-window outcome episodes rather than only the first.
- `requireTimeAtRisk` (`logical(1)`, default `TRUE`): whether a later learner
  requires observation through the configured risk-window start.
- `minTimeAtRisk` (`integer(1)`, default `1L`): minimum observed follow-up
  days required by a later learner.
- `removeSubjectsWithPriorOutcome` (`logical(1)`, default `TRUE`): whether a
  later learner excludes rows with the selected outcome before index.
- `priorOutcomeLookback` (`integer(1)`, default `99999L`): maximum pre-index
  days searched when applying the selected outcome's prior-outcome exclusion.

Returns:

- `CateStudySettings` (`list` with S3 class): named scalar/vector fields in
  signature order, with IDs and day counts normalized to integer and no
  database connection state.

Errors:

- Abort when IDs/day counts are missing, non-finite, non-whole-number, or out
  of range; IDs must be positive and `outcomeIds` must be nonempty/unique.
- Abort with `targetId and comparatorId must differ.` when treatment IDs are
  equal.
- Abort when `riskWindowEnd < riskWindowStart`, any duration is negative,
  or any flag is not a nonmissing scalar logical.

Worked Examples:

1. `createCateStudySettings(targetId = 10L, comparatorId = 20L,
   outcomeIds = c(30L, 40L))` ->
   `structure(list(targetId = 10L, comparatorId = 20L, outcomeIds =
   c(30L, 40L), riskWindowStart = 1L, riskWindowEnd = 365L,
   washoutPeriod = 0L, firstExposureOnly = TRUE,
   includeAllOutcomes = TRUE, requireTimeAtRisk = TRUE,
   minTimeAtRisk = 1L, removeSubjectsWithPriorOutcome = TRUE,
   priorOutcomeLookback = 99999L), class = "CateStudySettings")`
2. `createCateStudySettings(targetId = 10L, comparatorId = 10L,
   outcomeIds = 30L)` -> error
   `targetId and comparatorId must differ.`

The first expected value was generated with an independent base-R
`structure()` plus `dput()` expression; the second condition was generated by
executing the contract's equality guard with `tryCatch()`.

**Pseudocode**

Internal helpers:

- `assert_integerish(name, value, length = NULL, minimum = NULL)` -> normalized
  integer vector or an `rlang::abort()` condition naming the invalid field.
- `assert_flag(name, value)` -> unchanged scalar logical or an
  `rlang::abort()` condition naming the invalid field.

Steps:

1. Normalize and check treatment and outcome IDs with `assert_integerish()`.
2. Reject equal treatment IDs and duplicate outcome IDs.
3. Normalize all day offsets/counts; enforce nonnegative duration fields and
   ensure the risk-window end is not before its start.
4. Check each behavioral flag with `assert_flag()`.
5. Build a named list in signature order and assign only the
   `CateStudySettings` S3 class.
6. Return the classed settings without opening resources or mutating options.

### `R/cate-data-class.R` — New

**Responsibility**: Define the outcome-neutral S4 data contract and centralize
construction/cleanup of its Andromeda-backed tables.

**Interface Contract — S4 `PlceData`**

- Define exported S4 class `PlceData` containing
  `FeatureExtraction::CovariateData` and adding `population`, `outcomes`, and
  `studySettings` slots. The first two slots are lazy table handles owned by
  the same inherited Andromeda store; `studySettings` is a
  `CateStudySettings` list.
- Inherited `covariates` has columns `rowId` (`integer64`), `covariateId`
  (`integer64`), and `covariateValue` (`numeric`). Inherited `covariateRef`
  has one row per `covariateId` and preserves FeatureExtraction metadata.
- `population` has one row per treatment episode and columns:
  `rowId` (`integer64`, unique/nonmissing), `subjectId` (`integer64`),
  `treatment` (`integer`, exactly `0L` or `1L`), `cohortDefinitionId`
  (`integer64`), `indexDate` (`Date`), `cohortEndDate` (`Date`),
  `observationPeriodStartDate` (`Date`),
  `observationPeriodEndDate` (`Date`), and `followUpEndDate` (`Date`).
  `followUpEndDate` is the earlier of treatment cohort end and observation
  period end; extraction does not create an outcome label.
- `outcomes` has zero or more rows with `rowId` (`integer64`), `outcomeId`
  (`integer64`), `outcomeDate` (`Date`), and `daysToEvent` (`integer`,
  `outcomeDate - indexDate`). Negative values preserve prior outcomes;
  repeated outcome episodes remain auditable.
- Every covariate and outcome `rowId` must reference `population$rowId`.
  Every extracted `outcomeId` must occur in `studySettings$outcomeIds`.
- The object owns its local Andromeda store. Inherited
  `Andromeda::close()`/save lifecycle behavior remains authoritative; failed
  construction must close partial local stores without masking the root error.

**Pseudocode**

Internal helpers:

```r
new_plce_data <- function(
  covariate_data,
  population,
  outcomes,
  study_settings
)

check_plce_data_contract <- function(
  population,
  outcomes,
  covariate_data,
  study_settings
)
```

1. `check_plce_data_contract()` compares exact required names and storage
   types, then checks population key/treatment rules and foreign-key domains.
2. It verifies that inherited covariates and reference metadata use the same
   Andromeda store and that settings inherit from `CateStudySettings`.
3. `new_plce_data()` runs the check before promoting the inherited
   `CovariateData` object to `PlceData` and attaching the three added slots.
4. If promotion or slot attachment fails, close only resources created by the
   current extraction call and rethrow the original condition.

### `R/get-db-cate-data.R` and `inst/sql/sql_server/*.sql` — New

**Responsibility**: Query pre-existing OMOP CDM v5 cohorts with translated
HADES SQL, extract sparse covariates, and return a closed-source-connection,
locally backed `PlceData` object.

**Interface Contract**

#### `getDbCateData()`

Signature:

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

- `connectionDetails` (`DatabaseConnector::ConnectionDetails`): credentials
  and dialect used to open the source CDM connection for this extraction.
- `cdmDatabaseSchema` (`character(1)`): qualified schema containing OMOP CDM
  v5 person and observation-period tables.
- `cohortDatabaseSchema` (`character(1)`): qualified schema containing the
  instantiated target and comparator cohort table.
- `cohortTable` (`character(1)`): table with standard cohort definition ID,
  subject ID, start date, and end date fields for treatment cohorts.
- `cateStudySettings` (`CateStudySettings`): treatment IDs, outcome IDs, and
  eligibility rules controlling the extracted auditable data.
- `covariateSettings` (`FeatureExtraction::CovariateSettings`): sparse
  baseline covariates and lookback windows to extract for each `rowId`.
- `outcomeDatabaseSchema` (`character(1)`, defaults to cohort schema):
  qualified schema containing instantiated outcome cohorts.
- `outcomeTable` (`character(1)`, defaults to cohort table): standard cohort
  table from which all configured outcome IDs are read.
- `tempEmulationSchema` (`character(1)` or `NULL`, default `NULL`): schema
  supplied to SqlRender when the dialect emulates temporary tables.

Returns:

- `PlceData` (S4): an open local Andromeda-backed object satisfying the data
  contract above. The source database connection is disconnected before
  return; the caller must close or save the returned local object.

Errors:

- Abort before connecting when schemas/table names are empty scalars,
  `cateStudySettings` does not inherit `CateStudySettings`, or
  `covariateSettings` is not a FeatureExtraction covariate-settings object.
- Abort on connection, SQL translation/execution, covariate extraction,
  duplicate/missing `rowId`, ambiguous same-day cross-arm treatment, missing
  observation period, or any `PlceData` contract violation. Always disconnect
  the source connection and close partial local storage.

Worked Examples:

1. `getDbCateData(connectionDetails = list(),
   cdmDatabaseSchema = "cdm", cohortDatabaseSchema = "results",
   cohortTable = "cohort", cateStudySettings = list(),
   covariateSettings = list())` -> error
   `cateStudySettings must inherit from CateStudySettings.`

The exact condition was generated by executing the contract's base-R
`inherits()` guard and recording `conditionMessage()`.

**Pseudocode**

Internal helpers:

```r
validate_extraction_args <- function(
  connection_details,
  cdm_database_schema,
  cohort_database_schema,
  cohort_table,
  cate_study_settings,
  covariate_settings,
  outcome_database_schema,
  outcome_table,
  temp_emulation_schema
)

render_cate_sql <- function(
  file_name,
  connection,
  parameters,
  temp_emulation_schema
)

extract_cate_population <- function(
  connection,
  source,
  study_settings,
  temp_emulation_schema
)

extract_cate_outcomes <- function(
  connection,
  source,
  population_table,
  study_settings,
  temp_emulation_schema
)
```

1. Validate class and scalar-shape arguments without making a connection.
2. Open one source connection with `DatabaseConnector::connect()` and
   immediately register a guaranteed `DatabaseConnector::disconnect()` cleanup
   using `withr::defer()` in the function scope.
3. `CreateCatePopulation.sql` unions configured target/comparator episodes,
   assigns treatment `1L`/`0L`, joins the containing OMOP observation period,
   applies washout, and optionally keeps the earliest qualifying episode.
   Reject same-subject, same-index-date cross-arm assignments rather than
   choosing an arm. Order by subject, index date, and treatment, then assign a
   stable unique `rowId`.
4. Materialize that keyed population as a session temporary cohort table so
   the same keys feed both FeatureExtraction and outcome SQL. No source schema
   table is created or modified.
5. Call `FeatureExtraction::getDbCovariateData()` with the temporary cohort,
   `rowId` key, CDM schema, connection details/connection as supported by the
   pinned API, and supplied covariate settings. Keep the returned Andromeda
   store as the sole local store for the result.
6. `GetCateOutcomes.sql` joins each population row to configured outcome IDs
   for dates from `priorOutcomeLookback` days before index through
   `followUpEndDate`; calculate signed `daysToEvent`. Do not apply
   outcome-specific exclusion, risk-window labeling, or aggregation here.
7. Copy `population` and `outcomes` into the same local Andromeda store as the
   sparse covariates. Check row counts, keys, treatment coding, foreign keys,
   outcome-ID domain, and required column types.
8. Build the S4 object with `new_plce_data()`. Transfer local-store ownership
   to the returned object only after successful construction.
9. Drop the source temporary table, disconnect the source connection, and
   return `PlceData`. On any failure, attempt temporary-table cleanup,
   disconnect, close partial local storage, and rethrow the original error.
10. Keep SQL in SQL Server syntax with SqlRender parameter markers and use
    `SqlRender::render()` followed by `SqlRender::translate()` for the source
    dialect; never interpolate identifiers or IDs manually.

## Data Flow

```text
createCateStudySettings()
        -> CateStudySettings (IDs, windows, eligibility intent)
                         |
connection details -----+---------------- covariate settings
                         v
getDbCateData()
  -> translated CreateCatePopulation.sql
  -> source temporary keyed treatment population
       |                     |
       |                     +-> translated GetCateOutcomes.sql
       |                           -> all relevant outcome events
       +-> FeatureExtraction
             -> sparse covariates + covariate reference
                         |
                         v
single local Andromeda/DuckDB store
  -> population + outcomes + covariates + covariateRef
                         |
                         v
PlceData (open local object; source DB connection already closed)
                         |
                         v
later learner task selects one outcome and derives labels/exclusions
```

Extraction applies only treatment-episode eligibility (`washoutPeriod` and
`firstExposureOnly`). It deliberately preserves prior and follow-up outcome
events; later learners apply `outcomeIds`, risk-window, time-at-risk, and
prior-outcome rules for their selected outcome. This separation keeps one
`PlceData` reusable and auditable across outcomes.

## Execution Checklist

### Phase 1 — Implementation

1. [x] [IMPL] `DESCRIPTION`: add package metadata, R version, runtime imports,
   development suggests, testthat edition, and roxygen configuration.
2. [x] [IMPL] `LICENSE`, `LICENSE.md`, `.Rbuildignore`, and `.gitignore`: add
   MIT/source-package metadata and exclude local R, renv, and DuckDB artifacts.
3. [x] [IMPL] `renv.lock` and `renv/`: initialize bare renv, restore package
   dependencies, and snapshot the reproducible development environment.
4. [x] [IMPL] `R/package.R`: add package-level roxygen documentation and S4
   import declarations.
5. [x] [IMPL] `R/study-settings.R`: implement typed helper guards and
   `createCateStudySettings()` exactly as contracted.
6. [x] [IMPL] `R/study-settings.R`: add complete roxygen2 docs, return schema,
   errors, and executable tiny examples for the exported constructor.
7. [x] [IMPL] `R/cate-data-class.R`: define exported S4 `PlceData` extending
   `FeatureExtraction::CovariateData` with `population`, `outcomes`, and
   `studySettings`.
8. [x] [IMPL] `R/cate-data-class.R`: implement internal contract checks,
   construction, ownership transfer, and failure cleanup.
9. [x] [IMPL] `inst/sql/sql_server/CreateCatePopulation.sql`: implement
   translated treatment union, observation-period, washout, first-episode,
   ambiguity detection support, and stable row-key extraction SQL.
10. [x] [IMPL] `inst/sql/sql_server/GetCateOutcomes.sql`: implement configured
    outcome-event extraction across prior lookback and observed follow-up.
11. [x] [IMPL] `R/get-db-cate-data.R`: implement argument checks, SQL
    rendering, source connection/temp-table lifecycle, and population/outcome
    extraction helpers.
12. [x] [IMPL] `R/get-db-cate-data.R`: integrate FeatureExtraction, copy all
    tables into one Andromeda store, construct `PlceData`, and guarantee cleanup.
13. [x] [IMPL] `R/get-db-cate-data.R`: add complete roxygen2 docs, lifecycle
    warning, return contract, errors, and non-running database usage example.
14. [x] [IMPL] `NAMESPACE`: run `devtools::document()` and verify only intended
    exports/imports and S4 class metadata are generated.

### Phase 2 — Write tests

15. [ ] [TEST] `test-study-settings.R`: test
    `createCateStudySettings()` exact defaults, normalization, class, custom
    values, and every contracted invalid-input branch.
16. [ ] [TEST] `test-plce-data.R`: test `new_plce_data()` accepted table schema,
    S4 inheritance, row-key domains, treatment coding, slot contents, and
    partial-store cleanup on contract failure.
17. [ ] [TEST] `test-get-db-cate-data.R`: test `getDbCateData()` validation,
    translated SQL parameters, treatment mapping, row/data alignment, returned
    contract, and success/failure resource cleanup with mocked HADES boundaries.

### Phase 3 — Verify tests

18. [ ] [TEST] `test-study-settings.R`: run `testthat::test_file()` and verify
    all pass.
19. [ ] [TEST] `test-plce-data.R`: run `testthat::test_file()` and verify all
    pass.
20. [ ] [TEST] `test-get-db-cate-data.R`: run `testthat::test_file()` and verify
    all pass.
21. [ ] [TEST] `tests/testthat.R`: run `devtools::test()` and verify the full
    package suite passes without leaked database or Andromeda resources.

### Phase 4 — Documentation

22. [ ] [DOCS] `README.md`: Setup: document source installation, R >= 4.3,
    `renv::restore()`, pre-instantiated OMOP CDM v5 cohorts, and caller-owned
    database credentials.
23. [ ] [DOCS] `README.md`: Usage: document
    `createCateStudySettings()` and `getDbCateData()`, including the
    target/comparator encoding and explicit `Andromeda::close()` lifecycle.
24. [ ] [DOCS] `README.md`: Configuration: derive every study key's shape from
    `createCateStudySettings()` and its meaning from the same consumer
    contract; explain outcome-neutral extraction and deferred per-outcome use.
25. [ ] [DOCS] `README.md`: Data Contract: document the `PlceData` population,
    outcomes, sparse covariate, and reference-table schemas and their row-key
    relationships from the Interface Contracts and Data Flow.
26. [ ] [DOCS] `README.md`: Project Structure: identify package foundation,
    extraction SQL, study settings, and the S4/Andromeda data-contract modules.
27. [ ] [DOCS] `README.md`: Scope and assumptions: state adverse-outcome CATE
    direction, causal-identification assumptions, and that extraction does not
    establish causality or fit a learner.
28. [ ] [DOCS] build gate: render everything this task touched and verify it
    builds cleanly.

## Test Results

### Cycle 1 (of 3)
#### Coverage
- Not written or executed: `testthat` is unavailable in the active R environment.

#### Code Bugs
- None assessed: test execution could not start.

#### Test Bugs (self-fixed)
- None.

#### Pre-existing Failures
- Environment failure: `Rscript` could not load the `testthat` package.

### Cycle 2 (of 3)
#### Code Bugs
- `test-study-settings.R:108` — `createCateStudySettings()` accepted empty
  `outcomeIds`; expected an error for a nonempty contract.
- `test-study-settings.R:135` — `createCateStudySettings()` accepted negative
  `riskWindowStart`; expected nonnegative day counts.
- `test-plce-data.R:4` — `new_plce_data()` expected accepted tables, got no
  `covariates` slot on `CovariateData`.
- `test-get-db-cate-data.R:58` — `render_cate_sql()` expected rendered target
  ID `10`, got unresolved `@target_id`.
- `test-get-db-cate-data.R:139` — `getDbCateData()` expected a `PlceData`, got
  `Andromeda::insertTable` not exported.

#### Test Bugs (self-fixed)
- `helper-load.R:1` — removed recursive `devtools::load_all()`; package is
  loaded by each execution command.
- `helper-load.R:39` — replaced unavailable `Andromeda::insertTable()` fixture
  call with Andromeda table assignment.
- `test-plce-data.R:3` — replaced unavailable `testthat::defer()` with
  `withr::defer()` for fixture cleanup.
- `test-study-settings.R:43` — changed the custom fixture from a negative to a
  nonnegative risk-window start after applying the duration contract.

#### Pre-existing Failures
- None.

## Code Bug Fixes (Cycle 2)
1. [x] Fix: `createCateStudySettings()` rejects empty `outcomeIds` as required
   by the contract (`test-study-settings.R:108`).
2. [x] Fix: `createCateStudySettings()` rejects negative `riskWindowStart`
   (`test-study-settings.R:135`).
3. [ ] Fix: `new_plce_data()` accepts valid tables without assuming an
   unavailable `CovariateData` slot (`test-plce-data.R:4`).
4. [x] Fix: `render_cate_sql()` substitutes target ID instead of leaving
   `@target_id` unresolved (`test-get-db-cate-data.R:58`).
5. [ ] Fix: `getDbCateData()` avoids unavailable `Andromeda::insertTable()` and
    returns `PlceData` (`test-get-db-cate-data.R:139`).

### Cycle 3 (of 3)
#### Code Bugs
- `test-plce-data.R:4` — `new_plce_data()` expected a `PlceData` for valid
  fixture tables, got `covariates$rowId must be nonmissing integer64.`
- `test-get-db-cate-data.R:139` — `getDbCateData()` expected a `PlceData`, got
  `population$rowId must be nonmissing integer64.`

#### Test Bugs (self-fixed)
- None.

#### Spec Example Conflicts
- None.

#### Pre-existing Failures
- None.
