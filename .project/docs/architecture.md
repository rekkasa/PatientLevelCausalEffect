# PatientLevelCausalEffect: R-packge for fitting meta-learners

## Purpose
Fit meta-learners for the estimation of conditional average treatment effect
using data mapped to OMOP common data model (OMOP-CDM).

## Modules

### PlceData
An S4 object containg the data extracted from the database, formatted in a way
that can be used from the package.

### SLearner
- An R-6 object containing the settings for fitting an S-learner.
- The S-learner fits a single model on the entire dataset only using the
  treatment as one of the rest of the covariates.

### TLearner
- An R-6 object containing the settings for fitting a T-learner.
- The T-learner fits two separate models, one within each of the treatment
  arms.

## Architectural decisions
- The package is not responsible for generating the cohorts on the database. It
  only extracts and stores them in object of class PlceData.
- The package uses renv for the development phase.
