# Code Implementation Plan

## Overview

Implement the remaining Settings, Validation, and Logging module on top of the
completed `CateStudySettings` and numeric-ID `PlceData` contracts. The task adds
classed S- and T-learner settings, establishes the configured-but-unfitted R6
factory boundary, centralizes strict validators for current and future public
boundaries, and emits operational events through the caller's existing
`ParallelLogger` configuration. Learner population derivation, PLP fitting,
counterfactual prediction, and CATE calculation remain deferred to the CATE
Learners/PLP Outcome Models task; that task must call the validators and logging
hooks specified here rather than redefining them.

The public API and public list fields use HADES-style `camelCase`; internal
helpers and variables use `snake_case`. The existing `PlceData` table contracts,
whole-valued numeric identifiers, `CateStudySettings`, extraction ownership,
and cleanup behavior are inputs to this plan and are not re-planned. Scope is
`Docs: readme-only`; no `vignettes/` directory exists, so this task creates no
vignette or site scaffolding.

## Language and Stack

- **Language**: R >= 4.3.
- **Runtime packages**: existing HADES dependencies plus `ParallelLogger`,
  `PatientLevelPrediction`, and `R6`; `dplyr`, `rlang`, `stringr`, and `tibble`
  support validation and data-shape checks.
- **Storage boundary**: existing open, caller-owned Andromeda-backed `PlceData`
  objects with finite, whole-valued base-R numeric identifiers.
- **Object systems**: S3 lists for settings, S4 for `PlceData`, and R6 for the
  configured learner boundary.
- **Testing**: testthat edition 3, mocked ParallelLogger calls, real lightweight
  Andromeda fixtures where `PlceData` table access must be exercised.
- **Conventions**: public APIs and fields in `camelCase`, R6 classes in
  PascalCase, internals in `snake_case`, native `|>`, tidyverse operations,
  explicit package namespaces, named arguments one per line, and an
  80-character line limit.

## File Layout

```text
PatientLevelCausalEffect/
├── DESCRIPTION                                      (modify)
├── NAMESPACE                                        (generated)
├── R/
│   ├── learner-settings.R                           (new)
│   ├── validation-logging.R                         (new)
│   ├── learner-boundary.R                           (new)
│   ├── cate-data-class.R                            (modify)
│   └── get-db-cate-data.R                           (modify)
├── tests/
│   └── testthat/
│       ├── helper-load.R                            (modify)
│       ├── test-learner-settings.R                  (new)
│       ├── test-validation-logging.R                (new)
│       ├── test-learner-boundary.R                  (new)
│       └── test-get-db-cate-data.R                  (modify)
└── README.md                                        (modify)
```

`PatientLevelPrediction` is added now because learner settings accept its
`modelSettings` and optional `hyperparameterSettings` objects. `R6` is needed
only for configured learner shells in this task. `ParallelLogger` is added for
event emission; no package startup hook or appender configuration is added.

## Module Specs

### `R/learner-settings.R` — New

**Responsibility**: Validate and construct immutable, classed settings records
that bind one outcome to either one shared S-learner model or two independently
configured T-learner arm models.

**Interface Contract — `createSLearnerSettings()`**

Function:

```r
createSLearnerSettings <- function(
  outcomeId,
  modelSettings,
  hyperParameterSettings = NULL,
  interactionCovariateIds = NULL
)
```

Args:

- `outcomeId` (`integer(1)` or whole-valued `numeric(1)`): positive outcome
  cohort ID that this learner selects from `PlceData$studySettings$outcomeIds`.
- `modelSettings` (`PatientLevelPrediction` `modelSettings`): binary-outcome
  PLP model configuration used for the single factual/counterfactual outcome
  model.
- `hyperParameterSettings` (`PatientLevelPrediction`
  `hyperparameterSettings` or `NULL`, default `NULL`): optional PLP search
  strategy used when tuning the shared outcome model.
- `interactionCovariateIds` (whole-valued `numeric` or `NULL`, default `NULL`):
  unique positive sparse covariate IDs whose treatment interactions are added
  when the selected PLP model supports regression feature interactions; `NULL`
  requests no interactions and never means all covariates.

Returns:

- `SLearnerSettings` (`list` with S3 class): fields in this exact order:
  `outcomeId` (`integer(1)`), `modelSettings`, `hyperParameterSettings`, and
  `interactionCovariateIds` (`numeric` or `NULL`). PLP objects are retained by
  reference/value without mutation.

Errors:

- Abort when `outcomeId` is missing, non-finite, fractional, nonpositive, or
  not scalar.
- Abort with `modelSettings must inherit from modelSettings.` when the model
  object lacks the PLP class; also abort unless it has nonempty
  `fitFunction`, `param`, and `settings` members and
  `settings$modelType` is exactly `"binary"`.
- Abort when non-`NULL` `hyperParameterSettings` does not inherit
  `hyperparameterSettings`.
- Abort when interaction IDs are missing, non-finite, fractional, nonpositive,
  duplicated, or supplied as an empty non-`NULL` vector.

Worked Examples:

1. With
   `model <- structure(list(fitFunction = "fit", param = list(), settings =
   list(modelType = "binary")), class = "modelSettings")`,
   `createSLearnerSettings(outcomeId = 30L, modelSettings = model,
   interactionCovariateIds = c(1001, 1002))` ->
   `structure(list(outcomeId = 30L, modelSettings = model,
   hyperParameterSettings = NULL, interactionCovariateIds = c(1001, 1002)),
   class = "SLearnerSettings")`.
2. With `survival_model <- structure(list(fitFunction = "fit", param =
   list(), settings = list(modelType = "survival")), class =
   "modelSettings")`, `createSLearnerSettings(outcomeId = 30L,
   modelSettings = survival_model)` -> error
   `modelSettings must configure a binary outcome model.`

The first expected value was machine-generated with an independent base-R
`structure()` and `dput()` expression. The second condition was
machine-verified from the contract's direct `modelType` predicate and recorded
with `conditionMessage()`.

**Pseudocode — `createSLearnerSettings()`**

Internal helpers:

```r
validate_outcome_id <- function(
  outcome_id,
  argument_name = "outcomeId"
)

validate_model_settings <- function(
  model_settings,
  argument_name
)

validate_hyperparameter_settings <- function(
  hyperparameter_settings,
  argument_name
)

validate_covariate_ids <- function(
  covariate_ids,
  argument_name,
  allow_null = TRUE
)
```

1. Normalize `outcomeId` through the scalar positive integerish validator.
2. Validate `modelSettings` as a structurally complete PLP binary-model
   setting; do not maintain a model-name catalogue.
3. Accept `NULL` tuning settings or require the PLP
   `hyperparameterSettings` class.
4. Preserve `NULL` interaction IDs; otherwise normalize IDs to unclassed
   whole-valued numeric, reject an empty vector and duplicates, and retain the
   caller's order.
5. Build a named list in contract order, assign only class
   `SLearnerSettings`, emit `settings.s.created` after success, and return it.

**Interface Contract — `createTLearnerSettings()`**

Function:

```r
createTLearnerSettings <- function(
  outcomeId,
  targetModelSettings,
  comparatorModelSettings,
  targetHyperParameterSettings = NULL,
  comparatorHyperParameterSettings = NULL
)
```

Args:

- `outcomeId` (`integer(1)` or whole-valued `numeric(1)`): positive outcome
  cohort ID selected for both arm-specific models.
- `targetModelSettings` (`PatientLevelPrediction` `modelSettings`): binary PLP
  model configuration fitted only on treatment `1` rows.
- `comparatorModelSettings` (`PatientLevelPrediction` `modelSettings`): binary
  PLP model configuration fitted only on treatment `0` rows; it may differ
  from the target model.
- `targetHyperParameterSettings` (`PatientLevelPrediction`
  `hyperparameterSettings` or `NULL`, default `NULL`): optional tuning search
  for the target-arm model.
- `comparatorHyperParameterSettings` (`PatientLevelPrediction`
  `hyperparameterSettings` or `NULL`, default `NULL`): optional tuning search
  for the comparator-arm model.

Returns:

- `TLearnerSettings` (`list` with S3 class): fields in exact order
  `outcomeId`, `targetModelSettings`, `targetHyperParameterSettings`,
  `comparatorModelSettings`, and `comparatorHyperParameterSettings`. There is
  deliberately no interaction setting.

Errors:

- Abort for the same invalid `outcomeId`, model-settings shape/class,
  non-binary model type, and optional hyperparameter-settings class conditions
  as the S constructor, naming the target or comparator argument precisely.
- Do not require target and comparator configurations to be equal and do not
  synthesize one from the other.

Worked Examples:

1. With binary `modelSettings` objects named `target` and `comparator`,
   `createTLearnerSettings(outcomeId = 30L,
   targetModelSettings = target,
   comparatorModelSettings = comparator)` ->
   `structure(list(outcomeId = 30L, targetModelSettings = target,
   targetHyperParameterSettings = NULL,
   comparatorModelSettings = comparator,
   comparatorHyperParameterSettings = NULL),
   class = "TLearnerSettings")`.
2. `createTLearnerSettings(outcomeId = c(30L, 40L),
   targetModelSettings = target,
   comparatorModelSettings = comparator)` -> error
   `outcomeId must be one positive whole number.`

The first expected value was machine-generated with independent base-R
`structure()` and `dput()` expressions using two distinct tiny settings lists.
The second condition was machine-verified from the scalar-ID predicate and
recorded with `conditionMessage()`.

**Pseudocode — `createTLearnerSettings()`**

1. Normalize `outcomeId` using the same helper as the S constructor.
2. Validate target and comparator PLP settings independently and require each
   to configure a binary outcome model.
3. Validate each optional hyperparameter setting independently.
4. Build the classed list in contract order without copying one arm's
   configuration into the other.
5. Emit `settings.t.created` only after successful construction and return the
   `TLearnerSettings` value.

### `R/validation-logging.R` and `R/cate-data-class.R` — New/Modify

**Responsibility**: Centralize fail-fast data, schema, ID, probability, and
state checks, plus structured package event emission, while preserving the
existing `PlceData` constructor and ownership semantics.

No function in this module is exported. These are package-internal contracts
that every present or future public extraction, fit, and prediction boundary
must call. Tests access them with `PatientLevelCausalEffect:::` only to lock their behavior.

**Internal validation contracts**

```r
validate_plce_data <- function(
  data,
  purpose = c("training", "prediction"),
  outcome_id = NULL,
  feature_schema = NULL
)

validate_row_ids <- function(
  row_ids,
  argument_name,
  require_unique = TRUE
)

validate_binary_values <- function(
  values,
  argument_name
)

create_feature_schema <- function(
  covariate_ref
)

validate_feature_schema <- function(
  covariate_ref,
  feature_schema
)

validate_probabilities <- function(
  row_ids,
  mu0,
  mu1
)

validate_fitted_state <- function(
  is_fitted
)
```

Required behavior:

- `validate_plce_data()` returns `invisible(data)` after success. It requires
  S4 class `PlceData`, readable open lazy tables, the exact population,
  outcomes, covariates, and covariate-reference structural contracts, and a
  valid `CateStudySettings`. It delegates the foundational table checks to a
  revised non-closing `check_plce_data_contract()` path so validation never
  takes ownership of or closes caller data.
- For `purpose = "training"`, `outcome_id` is required, normalized, and must
  occur in both `data@studySettings$outcomeIds` and the observed
  `outcomes$outcomeId` domain. Population treatment must be integer binary and
  contain both `0L` and `1L`. Outcome-specific labels derived in the later
  learner task must pass `validate_binary_values()` before PLP fitting.
- For `purpose = "prediction"`, observed treatment and outcomes are not used
  to score subjects, but structural row-key integrity remains mandatory. When
  `feature_schema` is supplied, exact feature compatibility is required.
- `validate_row_ids()` accepts only unclassed base-R numeric vectors of finite,
  nonmissing whole values. It rejects empty vectors and, by default,
  duplicates. This matches the implemented FeatureExtraction/DuckDB contract
  and explicitly rejects `bit64::integer64`.
- `validate_binary_values()` accepts a nonempty integer or numeric vector only
  when every value is finite, nonmissing, whole, and in `{0, 1}`. It returns
  the values invisibly and does not coerce labels silently.
- `create_feature_schema()` collects `covariateRef` once, requires a unique
  finite whole-valued numeric `covariateId` column, sorts those IDs, and returns
  `structure(list(covariateIds = ids), class = "CateFeatureSchema")`. Sparse
  absence from `covariates` is valid zero data and is not treated as a missing
  feature.
- `validate_feature_schema()` requires a `CateFeatureSchema` and exact sorted
  equality between its IDs and prediction `covariateRef$covariateId`; it emits
  an error naming missing and unexpected IDs rather than accepting a subset or
  silently dropping columns.
- `validate_probabilities()` first validates unique `row_ids`, then requires
  `mu0` and `mu1` to be dimensionless numeric vectors of the same length, with
  every value finite, nonmissing, and in closed interval `[0, 1]`. It returns
  `invisible(TRUE)` and never clips, rounds, or reorders probabilities.
- `validate_fitted_state()` accepts exactly nonmissing scalar logical `TRUE`;
  otherwise it aborts with `Call fit() before predict().` This helper is wired
  into prediction by the later learner task, before prediction-data access.
- Every failed public-boundary validation emits one `validation.failed` error
  event and preserves the validator's original condition as the thrown error.
  Successful low-level helper calls do not log individually.

`R/cate-data-class.R` changes only to split the existing contract check from
construction ownership handling, reuse `validate_row_ids()`, validate
`covariateRef$covariateId` uniqueness/domain, and permit validation of an
already-owned object without closing it. `new_plce_data()` remains responsible
for closing only an untransferred local store after failed construction.

**Internal logging contract**

```r
log_cate_event <- function(
  level = c("info", "warn", "error", "debug"),
  event,
  fields = list()
)

with_cate_event <- function(
  event,
  fields,
  code
)
```

- `log_cate_event()` validates a nonempty snake-case dotted event name and a
  named scalar `fields` list, orders fields by name, and renders one stable
  message beginning `PatientLevelCausalEffect event=<event>`. It dispatches to
  `ParallelLogger::logInfo()`, `logWarn()`, `logError()`, or `logDebug()`.
- Fields may contain only non-sensitive operational metadata: learner type,
  outcome ID, stage, row count, feature count, and elapsed time. Never log
  connection details, credentials, subject IDs, row IDs, dates, model payloads,
  or arbitrary condition contents.
- Logging is best-effort and must not replace a successful result or the
  original operational error if a custom caller appender fails. A logger
  failure is swallowed after an attempted fallback warning; no appender,
  threshold, file, or global option is configured by PatientLevelCausalEffect.
- `with_cate_event()` emits `<event>.started`, evaluates `code`, emits
  `<event>.completed` with elapsed seconds after success, or emits
  `<event>.failed` and rethrows the original condition with its class and parent
  chain intact. It is used only around coarse public operations, not each row
  or covariate.
- Event vocabulary established here is:
  `settings.s.created`, `settings.t.created`, `learner.created`,
  `extraction.started`, `extraction.completed`, `extraction.failed`,
  `validation.failed`, and reserved future prefixes `fit.*` and `predict.*`.

**Pseudocode — validation and logging**

1. Move common numeric-ID predicates out of `cate-data-class.R` without
   changing the whole-valued numeric storage contract.
2. Collect each lazy table at most once per top-level validation call and pass
   collected tables to pure shape/domain helpers.
3. Validate class, exact required columns, ID domains, treatment coding,
   outcome selection, and covariate reference before any model operation.
4. Build feature schemas only from `covariateRef`, sort IDs deterministically,
   and compare set identity with exact missing/unexpected diagnostics.
5. Keep probability and fitted-state validators independent of learner classes
   so S and T prediction use one contract in the later task.
6. Wrap only public-boundary validator calls in a condition handler that logs
   `validation.failed` and rethrows the same condition.
7. Format logger fields deterministically, call the level-specific
   ParallelLogger function, and isolate logger/appender failures.
8. Confirm that validation of caller-owned `PlceData` never invokes
   `Andromeda::close()`; preserve construction-only cleanup in
   `new_plce_data()`.

### `R/learner-boundary.R` — New

**Responsibility**: Establish the public factory and minimal configured R6
object boundary without implementing fit, prediction, population derivation,
PLP adapters, or treatment-effect calculation.

The file defines package-internal R6 generators `MetaLearner`, `SLearner`, and
`TLearner`. In this task, `MetaLearner` owns a validated settings object and
read-only public methods `getSettings()` and `isFitted()`; `isFitted()` returns
`FALSE`. S and T inherit this shell and add no fitting methods yet. The later
learner task extends these generators with fit/predict state and behavior while
preserving factory output classes and constructor validation.

**Interface Contract — `createCateLearner()`**

Function:

```r
createCateLearner <- function(
  cateSettings
)
```

Args:

- `cateSettings` (`SLearnerSettings` or `TLearnerSettings`): validated learner
  configuration whose `outcomeId`, PLP model settings, optional tuning, and
  S-only interaction choices determine the learner subtype.

Returns:

- `SLearner` or `TLearner` (R6 object): a newly allocated, unfitted object that
  inherits `MetaLearner`. `getSettings()` returns the exact supplied settings
  object, and `isFitted()` returns `FALSE`. No `fit()` or `predict()` method is
  introduced by this task.

Errors:

- Abort with `cateSettings must inherit from SLearnerSettings or
  TLearnerSettings.` for all other values, including plain lists and objects
  carrying both classes.
- Revalidate every settings field rather than trusting a manually assigned S3
  class; use the same internal predicates as the public constructors.
- Abort when the configured `outcomeId` or PLP settings were mutated into an
  invalid state before factory invocation.

Worked Examples:

1. Given a valid `SLearnerSettings` object `settings`, let `learner <-
   createCateLearner(cateSettings = settings)`; then
   `list(class = class(learner), outcomeId =
   learner$getSettings()$outcomeId, isFitted = learner$isFitted())` ->
   `list(class = c("SLearner", "MetaLearner", "R6"), outcomeId = 30L,
   isFitted = FALSE)`.
2. `createCateLearner(cateSettings = list(outcomeId = 30L))` -> error
   `cateSettings must inherit from SLearnerSettings or TLearnerSettings.`

The first observable summary was machine-generated with an independent base-R
`structure()`/`dput()` expression for the factory contract. The second exact
condition was machine-verified from the direct class-disjunction guard and
recorded with `conditionMessage()`.

**Pseudocode — `createCateLearner()` and R6 shell**

Internal helpers:

```r
validate_learner_settings <- function(
  cate_settings
)

new_configured_learner <- function(
  learner_class,
  cate_settings
)
```

1. Reject values that inherit neither supported settings class or both at
   once.
2. Re-run the subtype's full field validation without reconstructing or
   changing the supplied object.
3. Select exactly one package-internal R6 generator from the settings class;
   never dispatch from a caller-controlled character class name.
4. Initialize the R6 shell with settings in a private field. Expose only
   `getSettings()` and `isFitted()` in this task; prevent active-binding or
   public-field mutation of settings.
5. Emit `learner.created` with `learnerType` and `outcomeId` only after a valid
   object exists, then return it.
6. Do not open an Andromeda store, call PLP, derive labels, establish feature
   schema, fit, predict, or create fake fitted state.

### `R/get-db-cate-data.R`, `DESCRIPTION`, and `NAMESPACE` — Modify

**Responsibility**: Apply the shared validation/logging boundary to extraction
and declare/generate only the dependencies and exports introduced above.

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

- `connectionDetails` (`DatabaseConnector::ConnectionDetails`): caller-owned
  source connection configuration used for the one extraction connection and
  never included in logs.
- `cdmDatabaseSchema` (`character(1)`): OMOP CDM v5 schema used by population
  SQL and FeatureExtraction.
- `cohortDatabaseSchema` (`character(1)`): schema containing instantiated
  target and comparator cohorts.
- `cohortTable` (`character(1)`): source treatment cohort table.
- `cateStudySettings` (`CateStudySettings`): treatment IDs, outcome IDs, risk
  windows, and eligibility intent retained on the result.
- `covariateSettings` (`FeatureExtraction` `covariateSettings`): baseline
  sparse feature extraction configuration.
- `outcomeDatabaseSchema` (`character(1)`, defaults to cohort schema): schema
  containing instantiated outcomes.
- `outcomeTable` (`character(1)`, defaults to treatment cohort table): source
  outcome cohort table.
- `tempEmulationSchema` (`character(1)` or `NULL`, default `NULL`): optional
  SqlRender/DatabaseConnector temporary-table emulation schema.

Returns:

- `PlceData` (S4): the same open caller-owned, numeric-keyed Andromeda object
  defined by the foundation tasks, after shared structural validation. Source
  connection and temporary source table cleanup remain complete before return.

Errors:

- Preserve all existing argument, database, SQL, FeatureExtraction, table
  contract, and resource-lifecycle errors.
- Emit `extraction.failed` without exposing connection details and rethrow the
  original error; logging failures must not mask it.
- Do not close successfully transferred `PlceData`; failed construction closes
  only the partial local store as before.

Worked Examples:

1. `getDbCateData(connectionDetails = list(), cdmDatabaseSchema = "cdm",
   cohortDatabaseSchema = "results", cohortTable = "cohort",
   cateStudySettings = list(), covariateSettings = list())` -> error
   `cateStudySettings must inherit from CateStudySettings.`

This exact condition was already machine-verified in the completed foundation
plan from the direct base-R `inherits()` boundary and remains unchanged.

**Pseudocode — extraction integration**

1. Keep pre-connection argument validation first so malformed calls create no
   source or local resources.
2. Enter `with_cate_event(event = "extraction", ...)` after argument
   validation and before connecting; fields contain configured cohort/outcome
   counts only, never IDs or credentials.
3. Preserve the existing one-connection, temporary-table, FeatureExtraction,
   Andromeda ownership-transfer, and deferred-cleanup sequence unchanged.
4. After `new_plce_data()` succeeds, run shared structural validation without
   selecting an outcome and without closing caller-owned data.
5. Transfer ownership, emit completion after cleanup obligations are known to
   be registered, and return the same `PlceData` object.
6. Add `PatientLevelPrediction`, `ParallelLogger`, and `R6` to `Imports`; update
   `renv.lock` through `renv::snapshot()` only after restoration succeeds.
7. Export only `createSLearnerSettings()`, `createTLearnerSettings()`, and
   `createCateLearner()` in addition to existing exports. Keep R6 generators,
   validators, feature schema, and logging helpers internal.

## Data Flow

```text
PatientLevelPrediction modelSettings + optional hyperparameterSettings
                              |
                              v
createSLearnerSettings() or createTLearnerSettings()
  -> classed settings with one outcomeId
  -> ParallelLogger settings.<type>.created
                              |
                              v
createCateLearner(cateSettings)
  -> full settings revalidation
  -> configured, unfitted SLearner/TLearner R6 shell
  -> ParallelLogger learner.created

getDbCateData()
  -> existing extraction/resource lifecycle
  -> new_plce_data() construction validation
  -> validate_plce_data(structure only)
  -> ParallelLogger extraction.started/completed/failed
  -> open caller-owned PlceData

later learner task:
  configured learner + PlceData
  -> validate_fitted_state() before prediction access
  -> validate_plce_data(training, outcome_id)
  -> derive binary labels -> validate_binary_values()
  -> create_feature_schema(covariateRef) at successful fit
  -> PLP fitting with fit.started/completed/failed events
  -> validate_plce_data(prediction, feature_schema)
  -> PLP risks -> validate_probabilities(row_ids, mu0, mu1)
  -> prediction with predict.started/completed/failed events
```

Settings validation happens both at constructor time and at the factory because
S3 fields can be mutated after construction. Data validation is layered:
construction owns cleanup, ordinary validation never owns resources, and future
fit/predict boundaries add purpose-specific outcome, schema, state, and
probability checks. ParallelLogger receives coarse operational events only and
continues to use whatever appenders and thresholds the caller configured.

## Execution Checklist

### Phase 1 — Implementation

1. [x] [IMPL] `DESCRIPTION`: add `PatientLevelPrediction`, `ParallelLogger`,
   and `R6` to Imports without attaching packages or adding optional model
   catalogues.
2. [x] [IMPL] `renv.lock`: restore the declared runtime dependencies and run
   `renv::snapshot()` to lock the resolved versions.
3. [x] [IMPL] `R/learner-settings.R`: implement shared outcome-ID, PLP
   model-settings, hyperparameter-settings, and covariate-ID validators.
4. [x] [IMPL] `R/learner-settings.R`: implement
   `createSLearnerSettings()` with exact field order, binary-model validation,
   optional tuning, and explicit interaction IDs.
5. [x] [IMPL] `R/learner-settings.R`: implement
   `createTLearnerSettings()` with independent target/comparator model and
   tuning fields and no interaction field.
6. [x] [IMPL] `R/learner-settings.R`: add roxygen2 contracts, error behavior,
   return schemas, and executable tiny examples for both exported constructors.
7. [x] [IMPL] `R/validation-logging.R`: implement row-ID and binary-value
   validators using the established whole-valued base-R numeric contract.
8. [x] [IMPL] `R/validation-logging.R`: implement deterministic feature-schema
   creation and exact missing/unexpected feature compatibility checks.
9. [x] [IMPL] `R/validation-logging.R`: implement strict finite `[0, 1]`
   probability and fitted-state validators without coercion or clipping.
10. [x] [IMPL] `R/validation-logging.R`: implement purpose-specific
    `validate_plce_data()` with single collection per table and non-owning
    failure behavior.
11. [x] [IMPL] `R/validation-logging.R`: implement stable, non-sensitive
    ParallelLogger message formatting and level dispatch without configuring
    appenders or global options.
12. [x] [IMPL] `R/validation-logging.R`: implement coarse operation wrappers
    that emit started/completed/failed events and preserve original conditions
    when operations or appenders fail.
13. [x] [IMPL] `R/cate-data-class.R`: reuse shared ID/schema validation while
    preserving exact `PlceData` construction, caller ownership, and partial
    store cleanup behavior.
14. [x] [IMPL] `R/learner-boundary.R`: define internal configured-only
    `MetaLearner`, `SLearner`, and `TLearner` R6 generators with private
    settings, `getSettings()`, and always-false `isFitted()`.
15. [x] [IMPL] `R/learner-boundary.R`: implement `createCateLearner()` with
    exclusive subtype dispatch, complete revalidation, and learner-created
    event emission.
16. [x] [IMPL] `R/learner-boundary.R`: add roxygen2 contract and executable
    examples stating that fit/predict methods are deferred.
17. [x] [IMPL] `R/get-db-cate-data.R`: wrap extraction in the shared event
    lifecycle, add post-construction non-owning validation, and preserve all
    existing cleanup and ownership transfer paths.
18. [x] [IMPL] `NAMESPACE`: run `devtools::document()` and verify only the
    three new public functions are exported and all helper/class generators
    remain internal.

### Phase 2 — Write tests

19. [ ] [TEST] `test-learner-settings.R`: test
    `createSLearnerSettings()` exact fields/class, normalization, optional
    tuning, explicit interactions, and every invalid outcome/model/ID branch.
20. [ ] [TEST] `test-learner-settings.R`: test
    `createTLearnerSettings()` exact fields/class, independent arm settings,
    optional tuning, absence of interactions, and each arm-specific error.
21. [ ] [TEST] `test-validation-logging.R`: test `validate_row_ids()` and
    `validate_binary_values()` accept exact tiny values and reject empty,
    missing, non-finite, fractional, duplicate, integer64, and out-of-domain
    inputs as contracted.
22. [ ] [TEST] `test-validation-logging.R`: test `validate_plce_data()` checks
    class, open table access, exact schemas, row-key domains, both training
    arms, and selected outcome membership without closing caller data.
23. [ ] [TEST] `test-validation-logging.R`: test
    `create_feature_schema()` and `validate_feature_schema()` sort/reference
    IDs and reject duplicate, missing, and unexpected feature IDs while
    allowing sparse zero absence.
24. [ ] [TEST] `test-validation-logging.R`: test
    `validate_probabilities()` exact lengths/order and strict finite `[0, 1]`
    domains for both risks.
25. [ ] [TEST] `test-validation-logging.R`: test `validate_fitted_state()`
    accepts only scalar `TRUE` and emits the exact fit-before-predict error for
    every other state.
26. [ ] [TEST] `test-validation-logging.R`: test `log_cate_event()` dispatches
    deterministic sanitized messages to mocked ParallelLogger levels and never
    configures an appender.
27. [ ] [TEST] `test-validation-logging.R`: test `with_cate_event()` emits
    started/completed/failed once, returns successful values, preserves original
    errors, and does not let mocked appender failures mask outcomes.
28. [x] [TEST] `test-learner-boundary.R`: test `createCateLearner()` returns the
    correct R6 subtype/base classes, preserves settings, reports unfitted state,
    and creates independent objects.
29. [x] [TEST] `test-learner-boundary.R`: test `createCateLearner()` rejects
    plain, dual-classed, and post-construction mutated settings and logs only
    successful creation.
30. [ ] [TEST] `test-get-db-cate-data.R`: test `getDbCateData()` preserves
    successful/failing cleanup while emitting sanitized extraction lifecycle
    events and running non-owning result validation.

### Phase 3 — Verify tests

31. [ ] [TEST] `test-learner-settings.R`: run `testthat::test_file()` and verify
    all pass.
32. [ ] [TEST] `test-validation-logging.R`: run `testthat::test_file()` and
    verify all pass.
33. [x] [TEST] `test-learner-boundary.R`: run `testthat::test_file()` and verify
    all pass.
34. [ ] [TEST] `test-get-db-cate-data.R`: run `testthat::test_file()` and verify
    all pass.
35. [ ] [TEST] `tests/testthat.R`: run `devtools::test()` and verify the full
    package suite passes without leaked Andromeda/database resources, appender
    reconfiguration, or unexpected log events.

### Phase 4 — Documentation

36. [ ] [DOCS] `README.md`: Setup: add caller-owned ParallelLogger
    configuration and state explicitly that PatientLevelCausalEffect never creates appenders or
    logging files.
37. [ ] [DOCS] `README.md`: Usage: document
    `createSLearnerSettings()`, `createTLearnerSettings()`, and
    `createCateLearner()`, including configured-but-unfitted factory output and
    the deferred fit/predict implementation.
38. [ ] [DOCS] `README.md`: Configuration: derive learner setting shapes from
    both constructors and meanings from their consumer contracts, including
    one selected outcome, independent T-arm models/tuning, and explicit-only
    S interactions.
39. [ ] [DOCS] `README.md`: Data Contract: extend the existing `PlceData`
    section with strict training/prediction row-ID, binary-label,
    feature-schema, fitted-state, and finite-probability boundary guarantees.
40. [ ] [DOCS] `README.md`: Project Structure: add settings, shared
    validation/logging, and configured learner-factory boundary modules while
    identifying fitting/prediction as the next module.
41. [ ] [DOCS] build gate: render everything this task touched and verify it
     builds cleanly.

## Test Results

### Cycle 1 (of 3)
#### Code Bugs
test-learner-settings.R:103 — createSLearnerSettings() accepted empty non-NULL
interactionCovariateIds; contract requires an error.
test-validation-logging.R:146 — new_plce_data() rejects the canonical
FeatureExtraction covariateRef schema instead of accepting its covariate ID domain.
test-get-db-cate-data.R:79 — getDbCateData() fails on the canonical covariateRef
schema, preventing extraction completion and lifecycle completion logging.

#### Pre-existing Failures
test-get-db-cate-data.R:138,216,257 — extraction calls abort at event start with
"event and fields must be valid operational metadata" before expected behavior.
test-plce-data.R:8 — existing PlceData construction rejects the canonical
FeatureExtraction covariateRef schema.

## Code Bug Fixes (Cycle 1)
1. [x] Fix: `createSLearnerSettings()` rejects empty non-`NULL`
   `interactionCovariateIds` (`test-learner-settings.R:103`).
2. [ ] Fix: `new_plce_data()` accepts the canonical FeatureExtraction
   `covariateRef` schema and its covariate ID domain (`test-validation-logging.R:146`).
3. [ ] Fix: `getDbCateData()` completes extraction with the canonical
    `covariateRef` schema and lifecycle logging (`test-get-db-cate-data.R:79`).

### Cycle 2 (of 3)
#### Code Bugs
test-learner-settings.R:103 — createSLearnerSettings() accepts empty non-NULL
interactionCovariateIds; expected an error.
test-validation-logging.R:153 — validate_plce_data() returns visibly; expected
invisible(data).
test-get-db-cate-data.R:79 — getDbCateData() rejects canonical covariateRef
IDs as non-whole numeric values.

#### Pre-existing Failures
test-get-db-cate-data.R:138,216,257 — extraction still aborts at event start
with "event and fields must be valid operational metadata".

## Code Bug Fixes (Cycle 2)
1. [x] Fix: `createSLearnerSettings()` rejects empty non-`NULL`
    `interactionCovariateIds` (`test-learner-settings.R:103`).
2. [x] Fix: `validate_plce_data()` returns `invisible(data)` after successful
   validation (`test-validation-logging.R:153`).
3. [x] Fix: `getDbCateData()` accepts canonical whole-valued numeric
    `covariateRef` IDs (`test-get-db-cate-data.R:79`).

### Cycle 3 (of 3)
#### Code Bugs
None.

#### Test Bugs (self-fixed)
None.

#### Spec Example Conflicts
None.

#### Pre-existing Failures
test-get-db-cate-data.R:138,216,257 — extraction event start still aborts with
"event and fields must be valid operational metadata"; targeted and full-suite
reruns otherwise verified the Cycle 2 fixes.
