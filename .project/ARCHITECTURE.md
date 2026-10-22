# Architecture

## System Overview

PatientLevelCausalEffect is a greenfield HADES-style R package for conditional treatment
benefit estimation from OMOP CDM v5 data. Existing target, comparator, and
outcome cohorts are queried through DatabaseConnector and SqlRender;
FeatureExtraction supplies sparse covariates. The package stores the resulting
shared data locally in an Andromeda object backed by DuckDB and exposes that
data through an S4 `PlceData` class.

Configured R6 learners select one outcome from `PlceData`, derive an
outcome-specific training population, delegate outcome-risk modeling to
PatientLevelPrediction, and return comparator risk, target-treatment risk, and
their benefit difference. ParallelLogger is a caller-configured cross-cutting
service for operational events. `renv` locks the development environment.

## Modules

- **Package foundation**: package metadata, HADES conventions, and the `renv`
  development environment.
- **Data extraction and PlceData**: database-independent extraction of cohort,
  outcome, and sparse covariate data through one source connection and a
  temporary keyed cohort table; outcome-neutral storage in an
  Andromeda-backed S4 class with whole-valued numeric identifiers matching the
  FeatureExtraction/DuckDB representation.
- **Study and learner settings**: classed configuration objects for cohort
  study rules, selected outcome IDs, learner type, model settings, tuning, and
  explicitly selected S-learner interaction covariate IDs; the factory creates
  configured but unfitted learner shells.
- **Validation and logging**: strict non-owning public-boundary validation for
  data, schemas, labels, probabilities, and fitted state, plus sanitized
  caller-configured ParallelLogger event emission.
- **Learners**: `MetaLearner`, `SLearner`, and `TLearner` currently provide
  configured R6 shells; the later learner module adds fitting and prediction.
  Internal `PlpOutcomeModel` adapts PlceData-derived populations to
  PatientLevelPrediction fitting and risk prediction.

## Key Decisions

- `PlceData` supports multiple outcome cohorts but remains outcome-neutral;
  each learner binds exactly one outcome ID and derives its labels at fit time.
- The extraction boundary owns the temporary source cohort table and closes the
  source connection before returning an open, caller-owned Andromeda store;
  population, outcome, and covariate row identifiers remain aligned numeric
  keys rather than `bit64::integer64` values.
- Settings constructors validate their PLP model contracts, while
  `createCateLearner()` revalidates mutable S3 settings before selecting one
  configured learner shell; no fit or prediction state is fabricated.
- Shared validation never takes ownership of caller data or closes its
  Andromeda store. ParallelLogger receives only sanitized coarse lifecycle and
  validation events, including configured outcome counts and elapsed time but
  no sensitive identifiers; PatientLevelCausalEffect never configures appenders or global
  logger state.
- Target treatment is encoded as `1`, comparator as `0`; for adverse outcomes,
  `cate = mu0 - mu1` is positive when target treatment reduces risk.
- S-learners support only explicitly named treatment-covariate interactions;
  T-learners use separate arm-specific outcome models and no interaction
  setting.
- Underlying outcome model and tuning configuration come from
  PatientLevelPrediction rather than an PatientLevelCausalEffect model catalogue.
- The package assumes causal identification conditions but does not implement
  propensity methods, diagnostics, uncertainty estimation, or policy logic in
  the initial release.
- PatientLevelCausalEffect supports CDM v5 and HADES-supported database dialects, is initially
  distributed from source for research users, and does not persist fitted
  learners across R sessions.
