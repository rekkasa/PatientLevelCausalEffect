# OmopCate

## Overview

OmopCate is a HADES-style R package for estimating conditional average
treatment effects from OMOP CDM data when treatment and outcome are binary.
It combines existing target, comparator, and outcome cohorts with sparse
covariates, then provides a consistent treatment-benefit output.

## Setup

OmopCate is initially distributed from source for OHDSI and HADES research
users. Install the package dependencies declared in `DESCRIPTION` and use an
OMOP CDM v5 database with pre-instantiated cohorts.

Configure `ParallelLogger` once before extraction. Extraction lifecycle events
use that caller-configured logger and contain only coarse operational metadata:
the lifecycle stage, configured outcome count, and elapsed time. They never
include connection details, credentials, subject or row identifiers, dates, or
model payload data. OmopCate does not configure appenders or global logger
state on the caller's behalf.

## Usage

`getDbCateData()` extracts treatment, outcome, and covariate data using one
source connection:

```r
cate_data <- OmopCate::getDbCateData(
  connectionDetails = connection_details,
  cdmDatabaseSchema = "cdm",
  cohortDatabaseSchema = "results",
  cohortTable = "cohort",
  cateStudySettings = study_settings,
  covariateSettings = covariate_settings
)
```

The function returns an open, caller-owned Andromeda-backed `CateData` store.
The source connection and temporary source cohort table are closed before the
function returns. Close or save the returned Andromeda store using its normal
Andromeda lifecycle when the data must persist beyond the session.

Extraction creates a temporary source cohort table, passes it to
FeatureExtraction for sparse covariates, obtains outcome data, and combines
the resulting tables into `CateData`. The source temporary table is dropped
during cleanup.

## T-Learner

Create independent binary outcome models for the target and comparator arms,
then configure a T-learner for an outcome included in `cateStudySettings`:

```r
targetModelSettings <- PatientLevelPrediction::setLassoLogisticRegression()
comparatorModelSettings <- PatientLevelPrediction::setLassoLogisticRegression()

tLearnerSettings <- OmopCate::createTLearnerSettings(
	outcomeId = 30L,
	targetModelSettings = targetModelSettings,
	comparatorModelSettings = comparatorModelSettings
)

tLearner <- OmopCate::createCateLearner(cateSettings = tLearnerSettings)
```

`tLearner` is configured but unfitted. After `fit()` completes successfully,
`getModel()` returns a named list containing its raw target and comparator PLP
models. T-learner prediction remains unavailable.

## Configuration

The extraction settings and covariate settings are supplied through
`cateStudySettings` and `covariateSettings`; their accepted classes and
contents are validated at the public boundary.

## Project Structure

- `R/`: package implementation
- `tests/`: automated tests
- `DESCRIPTION`: package metadata and dependencies
- `renv.lock`: development dependency lockfile

## Data Contract

Identifier columns in `CateData` use finite, nonmissing, whole-valued base-R
numeric vectors, matching the numeric representation used by the pinned
FeatureExtraction and Andromeda APIs. This applies to:

- `population$rowId`, `population$subjectId`, and
  `population$cohortDefinitionId`;
- `outcomes$rowId` and `outcomes$outcomeId`; and
- `covariates$rowId` and `covariates$covariateId`.

Population row IDs are unique. Outcome and covariate row IDs must refer to a
population row ID, and outcome IDs must be included in
`studySettings$outcomeIds`. These checks preserve alignment between the
population, outcome, and covariate tables.
