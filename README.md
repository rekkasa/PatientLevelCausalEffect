# PatientLevelCausalEffect

## Overview

PatientLevelCausalEffect is a HADES-style R package for estimating conditional average
treatment effects from OMOP CDM data when treatment and outcome are binary.
It combines existing target, comparator, and outcome cohorts with sparse
covariates, then provides a consistent treatment-benefit output.

## Setup

PatientLevelCausalEffect is initially distributed from source for OHDSI and HADES research
users. Install the package dependencies declared in `DESCRIPTION` and use an
OMOP CDM v5 database with pre-instantiated cohorts.

Configure `ParallelLogger` once before extraction. Extraction lifecycle events
use that caller-configured logger and contain only coarse operational metadata:
the lifecycle stage, configured outcome count, and elapsed time. They never
include connection details, credentials, subject or row identifiers, dates, or
model payload data. PatientLevelCausalEffect does not configure appenders or global logger
state on the caller's behalf.

## Usage

`getDbPlceData()` extracts treatment, outcome, and covariate data using one
source connection:

```r
plceData <- PatientLevelCausalEffect::getDbPlceData(
	connectionDetails = connectionDetails,
	cdmDatabaseSchema = "cdm",
	cohortDatabaseSchema = "results",
	cohortTable = "cohort",
	plceStudySettings = studySettings,
	covariateSettings = covariateSettings
)
```

The function returns an open, caller-owned Andromeda-backed `PlceData` store.
The source connection and temporary source cohort table are closed before the
function returns. Close or save the returned Andromeda store using its normal
Andromeda lifecycle when the data must persist beyond the session.

Extraction creates a temporary source cohort table, passes it to
FeatureExtraction for sparse covariates, obtains outcome data, and combines
the resulting tables into `PlceData`. The source temporary table is dropped
during cleanup.

## Outcome Models

Outcome models use explicit backend-neutral specifications. Wrap any
PatientLevelPrediction `modelSettings` object, with optional
`hyperParameterSettings`, or configure the native sparse glmnet backend:

```r
plpSettings <- PatientLevelCausalEffect::createPlpOutcomeModelSettings(
	modelSettings = PatientLevelPrediction::setLassoLogisticRegression()
)
glmnetSettings <- PatientLevelCausalEffect::createGlmnetOutcomeModelSettings(
	outcomeType = "binary",
	alpha = 1,
	lambda = NULL,
	nfolds = 10L,
	seed = 1L
)

# Opt into the minimum-CV-error penalty; the default is "lambda.1se".
ridgeMinSettings <- PatientLevelCausalEffect::createGlmnetOutcomeModelSettings(
	outcomeType = "binary",
	alpha = 0,
	lambda = NULL,
	nfolds = 10L,
	seed = 1L,
	lambdaSelection = "lambda.min"
)
```

For glmnet, `lambda = NULL` uses deterministic cross-validation; `lambdaSelection`
chooses the CV rule: `"lambda.1se"` (the default) is the largest lambda within one
standard error of the minimum, while `"lambda.min"` minimizes mean CV error. Both use
the existing outcome-model CV loss and neither selects directly for CATE error. A
positive scalar `lambda` fits a fixed penalty and bypasses tuning; `lambdaSelection`
is still validated but unused. `alpha` ranges from zero (ridge) to one (lasso).
The internal outcome model adapter also supports `outcomeType = "continuous"`
with explicitly supplied responses, for future pseudo-outcome learners. S- and
T-learners still require binary outcomes; continuous clinical endpoints are not
extracted. PLP model settings are passed through to PatientLevelPrediction, with
the S-learner Ridge treatment exemption described below.

Binary tuning requires at least `nfolds` observations of each outcome class in
the model's training population (each arm for a T-learner). Lower `nfolds` or set
an explicit lambda for smaller populations. glmnet requires at least two feature
columns and standardizes covariates internally. Tuning folds are not causal
cross-fitting folds and do not group repeated episodes of the same subject.

For supported regularized S-learner fits, treatment covariate ID `999` is left
unpenalized by default. Native glmnet S-learners pass a column-aligned
`penalty.factor` of zero for `999` to both explicit-lambda and cross-validated
fits; baseline features remain penalized. Recognized PLP Ridge logistic models
created with `PatientLevelPrediction::setRidgeRegression()` add `999` to the
Cyclops prior exclusions in a fit-local copy, leaving caller settings unchanged
(the fitted artifact may record the effective exclusion).
Other PLP models are forwarded unchanged without this guarantee, and T- and
X-learner fits are unaffected. A nonempty PLP Ridge `param$includeCovariateIds`
selection must include `999`, or fitting fails rather than silently dropping
treatment. The exemption cannot be opted out of. glmnet rescales submitted
penalty factors internally, so effective baseline penalties need not match an
all-penalized fit; treatment exemption applies independently of the
`lambdaSelection` rule. Treatment may still be estimated as zero, and the
exemption does not address confounding or establish causal validity. Results of
the controlled selector comparison, which retains `lambda.1se` as the package
default, are documented in the
[glmnet CV selection benchmark](.project/validation/glmnet-cv-selection.md).

## Learners

Configure an S-learner with one outcome model, or a T-learner with independent
target and comparator specifications. Arms may use different backends:

```r
sLearnerSettings <- PatientLevelCausalEffect::createSLearnerSettings(
	outcomeId = 30L,
	outcomeModelSettings = glmnetSettings
)

tLearnerSettings <- PatientLevelCausalEffect::createTLearnerSettings(
	outcomeId = 30L,
	targetOutcomeModelSettings = plpSettings,
	comparatorOutcomeModelSettings = glmnetSettings
)

tLearner <- PatientLevelCausalEffect::createPlceLearner(plceSettings = tLearnerSettings)
tLearner$fit(data = plceData, outputDirectory = "t-learner-results")
models <- tLearner$getModel()
predictions <- tLearner$predict(
	data = plceData,
	population = data.frame(rowId = requestedRowIds)
)
```

`createPlceLearner()` returns a configured, unfitted learner. `fit()` requires
a new or empty output directory. Adapters save their fitted models there;
T-learner models are stored under separate `target` and `comparator` directories.
glmnet writes `model.rds`, containing the model, selected lambda, settings, and
feature schema; `settings$lambdaSelection` records the configured CV rule (a
fit-local `"lambda.1se"` for legacy settings that omit it), while the numeric
`selectedLambda` is the penalty actually used for prediction. For fixed-lambda
fits `selectedLambda` equals the configured `lambda` and the recorded selector
was unused. PLP retains its `model` directory format. Reloading a complete
fitted learner is not yet supported. Failed fits may leave partial artifacts;
use a fresh output directory when retrying.
After a successful fit, `getModel()` returns the raw backend model for an
S-learner, or a named `target`/`comparator` list for a T-learner.

Both learners return `rowId`, `mu0` (comparator risk), `mu1` (target risk), and
`plce = mu0 - mu1` in the requested row order. Adapters normalize binary
predictions as probabilities without applying a second inverse link to PLP output. Positive
PLCE indicates lower outcome risk under target treatment. S-learners add the
treatment covariate internally and exempt it from regularization for supported
backends (see Outcome Models). Explicit `interactionCovariateIds` are retained
but currently trigger a warning and are ignored during fitting; omit the
argument when no interactions are requested.

Prediction supports independently extracted cohorts that use compatible
covariate definitions. Prediction-only covariate IDs are dropped because the
fitted model has no coefficient for them. Fitted feature IDs absent from the
prediction reference contribute implicit zeros when the fitted analysis
metadata permits zero imputation; an absent fitted feature whose analysis
declares `missingMeansZero = "N"` causes an error. Conflicting metadata for
shared features or analyses also causes an error rather than silently
reinterpreting the fitted schema. Callers are responsible for using compatible
extraction settings and encodings: alignment can check schema compatibility,
but it cannot establish that a feature is available at another site.

This is a clean-break API: learner constructors no longer accept raw
`modelSettings` or separate hyperparameter arguments. Put these in
`createPlpOutcomeModelSettings()` and supply the resulting specification.

## Configuration

The extraction settings and covariate settings are supplied through
`plceStudySettings` and `covariateSettings`; their accepted classes and
contents are validated at the public boundary.

## Project Structure

- `R/`: package implementation
- `tests/`: automated tests
- `DESCRIPTION`: package metadata and dependencies
- `renv.lock`: development dependency lockfile

## Data Contract

Identifier columns in `PlceData` use finite, nonmissing, whole-valued base-R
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
