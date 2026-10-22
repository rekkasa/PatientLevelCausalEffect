# Objectives
> Feature: PatientLevelCausalEffect R package foundation
> Created: 2026-10-06
> Status: active
> Docs: readme-only

## Problem Statement

OHDSI users need a reproducible R package to estimate conditional average
treatment effects (CATEs) from OMOP CDM data when both treatment and outcome
are binary. Existing HADES tools can extract sparse covariates and fit outcome
models, but they do not provide a package-level S-learner/T-learner workflow
that combines target and comparator cohorts, counterfactual risks, and a
consistent treatment-benefit output.

## Solution

Build `PatientLevelCausalEffect`, a source-distributed HADES-style R package developed under
`renv`. It will extract pre-instantiated target, comparator, and one-or-more
outcome cohorts from an OMOP CDM v5 database using database-agnostic HADES
tools, retain the data in an Andromeda object backed by DuckDB, and expose it
as an S4 `PlceData` class extending `FeatureExtraction::CovariateData`.

Users will configure and create R6 S- or T-learners. Each learner selects one
outcome from `PlceData`, derives its PLP-compatible training population at
fit time, fits PatientLevelPrediction outcome-risk models, and predicts risk
under comparator (`mu0`) and target treatment (`mu1`). Predictions return
`cate = mu0 - mu1`: positive values are absolute risk reduction (benefit) for
an adverse outcome under target treatment relative to comparator. PatientLevelCausalEffect
will emit operational events through a caller-configured `ParallelLogger` and
will fail fast for invalid data, fitted state, feature schemas, row IDs, and
probabilities.

## Out of Scope

- Creating or defining source cohorts in the OMOP database; cohorts are
  already instantiated before extraction.
- Treatment types other than one binary target-versus-comparator contrast,
  continuous or multi-arm treatments, and non-binary or survival outcomes.
- Meta-learners other than S-learners and T-learners.
- Propensity-score weighting, overlap diagnostics, doubly robust learners,
  and other mechanisms to establish causal validity.
- Model-performance reports, CATE confidence intervals, heterogeneity plots,
  treatment-policy recommendations, and causal diagnostics.
- Automatic treatment interactions for every covariate; S-learner regression
  interactions are only created for explicitly selected covariate IDs.
- Saving and reloading fitted learner objects across R sessions.
- Support for legacy OMOP CDM v4.
- CRAN release readiness and broad end-user distribution in the initial
  release.

## Further Notes

- Develop with `renv`; the lockfile must pin package-development dependencies.
  `DESCRIPTION` remains the package-level dependency declaration.
- Use HADES conventions: public R identifiers use `camelCase`; R6 class names
  use PascalCase, such as `MetaLearner`, `SLearner`, `TLearner`, and
  `PlpOutcomeModel`.
- `ParallelLogger` must be configured once by the caller before extraction,
  fitting, or prediction. PatientLevelCausalEffect writes log events but does not silently
  create or globally configure a file logger.
- Andromeda currently uses temporary on-disk DuckDB storage. Users need its
  normal save/close lifecycle for data that must persist beyond the session.
- `PlceData` is outcome-neutral. Its shared `population` table holds cohort
  episode, treatment, index, and observation/follow-up data. Its separate
  `outcomes` table holds `rowId`, `outcomeId`, and time-to-event data; sparse
  covariates and their reference table come from FeatureExtraction.
- A learner configuration binds one `outcomeId` from `PlceData`. At fit time,
  outcome-specific labels, prior-outcome exclusions, time at risk, and
  time-to-event values are derived using PLP-compatible rules. Study settings
  expose `includeAllOutcomes`, `requireTimeAtRisk`, `minTimeAtRisk`,
  `removeSubjectsWithPriorOutcome`, and `priorOutcomeLookback` rather than
  hiding those choices.
- Training encodes target treatment as `1` and comparator as `0`. In the
  result, `mu0` always denotes comparator risk and `mu1` target-treatment
  risk; comparator is not necessarily literal absence of treatment.
- The adverse-outcome benefit interpretation relies on consistency,
  conditional exchangeability given included covariates, positivity, and
  adequately specified outcome models. PatientLevelCausalEffect must document these
  assumptions and not imply that it establishes causality.
- S-learner settings accept `interactionCovariateIds = NULL` or explicit
  covariate IDs. Interactions apply only to regression-model feature creation;
  no all-covariate shortcut is included. T-learners do not have this setting
  because each treatment arm has a separate outcome model.
- Learner settings accept valid PatientLevelPrediction model settings and
  optional hyperparameter settings. S-learners have one outcome-model
  configuration; T-learners can configure their target and comparator models
  independently. PatientLevelCausalEffect does not maintain a fixed model catalogue.
- Use `DatabaseConnector` and `SqlRender` for database-agnostic CDM v5 data
  extraction. The intended first users are OHDSI/HADES research users running
  the package from source.
- Open: select the package license, release/versioning policy, and the exact
  database-dialect integration-test matrix.

## Modules

### Package Foundation and Reproducibility — Build

**What it does**: Establishes PatientLevelCausalEffect as a HADES-style R package with a
reproducible development environment.

**Key changes**:
- Create package metadata and declare HADES, R6, and supporting dependencies.
- Initialize and maintain `renv` for development dependency locking.
- Establish public naming and class conventions and source-distribution
  expectations.

**Dependencies**: `renv`, HADES package ecosystem.

### PlceData Extraction and Data Contract — Build

**What it does**: Extracts existing OMOP CDM cohorts and covariates into the
outcome-neutral, Andromeda-backed `PlceData` S4 object.

**Key changes**:
- Provide `createCateStudySettings()` for one target cohort, one comparator
  cohort, multiple outcome IDs, risk-window, washout, prior-outcome, and
  follow-up eligibility settings.
- Provide `getDbCateData()` using connection details, CDM/cohort/outcome
  schemas and tables, existing cohort IDs, and FeatureExtraction covariate
  settings.
- Store shared treatment population and follow-up metadata separately from
  outcome events and sparse covariate tables; preserve data needed to derive
  auditable outcome-specific study populations.
- Use DuckDB-backed Andromeda for local large-data storage and robustly close
  database connections after extraction.

**Dependencies**: `DatabaseConnector`, `SqlRender`, `FeatureExtraction`,
`Andromeda`, OMOP CDM v5.

### Settings, Validation, and Logging — Build

**What it does**: Defines stable configuration objects and protects all public
data and prediction boundaries.

**Key changes**:
- Provide classed `CateStudySettings`, `SLearnerSettings`, and
  `TLearnerSettings` constructors and a `createCateLearner()` factory.
- Validate `PlceData` structure, unique/nonmissing row IDs, binary treatment
  and outcome labels, selected outcome IDs, feature-schema compatibility, and
  finite probabilities in `[0, 1]`.
- Integrate `ParallelLogger` calls throughout extraction, validation, fitting,
  and prediction without configuring appenders on the caller's behalf.

**Dependencies**: PlceData extraction, `ParallelLogger`.

### CATE Learners and PLP Outcome Models — Build

**What it does**: Implements the shared learner API and converts
outcome-specific `PlceData` views into PLP outcome-risk models.

**Key changes**:
- Implement `MetaLearner` as the R6 base contract and public `SLearner` and
  `TLearner` implementations; keep `PlpOutcomeModel` internal.
- Derive PLP-compatible training populations at `fit()` for the configured
  outcome, then delegate model fitting, prediction, and optional tuning to
  PatientLevelPrediction.
- For S-learners, generate counterfactual treatment values and optionally add
  regression interactions named by `interactionCovariateIds`; for T-learners,
  fit independently configured target and comparator models.
- Require a fitted learner before prediction and return ordered `rowId`,
  `mu0`, `mu1`, and `cate` results. Prediction data contains compatible
  covariates and row IDs but needs no observed treatment or outcome.

**Dependencies**: Settings and validation, `PlceData`, `R6`,
`PatientLevelPrediction`.
