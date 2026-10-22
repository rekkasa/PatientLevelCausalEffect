# Prompt
This is an R-package named PatientLevelCausalEffect designed to work with data mapped to
OMOP-CDM. At the moment the package will be used to estimate conditional average
treatment effects (CATE) in the case of binary outcomes and binary treatments.
The estimation will be performed using meta-learners in general. For now, only
focus on S-learner and T-learners.

- The package uses R6 classes to generate the metalearner objects.
- Instantiates a logger that is constantly being written to.
- It assumes that the cohorts have been alread instantiated in the database.


# Classes
## MetaLearner
### Methods
- validateDataTrainingData: calls validatePlceData with purpose "training"
- validatePredictionData: calls validatePlceData with purpose "prediction"
- generatePredictions:
  - inputs: rowIds, mu0, mu1
  - outputs: data.frame with cols rowId, mu0, mu1, cate = mu0-mu1
  - before any calculations it runs validateRiskPredictions
### Outline
``` R
validatePlceData <- function(
  data,
  purpose = c("training", "prediction")
) {
  purpose <- match.arg(purpose)

  # Common structural checks
  validatePopulation(data$population)
  validateCovariates(
    covariates = data$covariates,
    population = data$population,
    covariateRef = data$covariateRef
  )

  if (purpose == "training") {
    validateTreatment(data$population$treatment)
    validateOutcome(
      outcome = data$population$outcome,
      observed = data$population$outcomeObserved
    )
    validateStudyMetadata(data$studySettings)
  }

  invisible(data)
}

validateRiskPredictions <- function(rowIds, mu0, mu1) {
  n <- length(rowIds)

  for (name in c("mu0", "mu1")) {
    values <- if (name == "mu0") mu0 else mu1

    if (!is.numeric(values) || !is.null(dim(values))) {
      stop(name, " must be a numeric vector.", call. = FALSE)
    }

    if (length(values) != n) {
      stop(name, " must contain one probability per rowId.",
           call. = FALSE)
    }

    if (any(!is.finite(values))) {
      stop(name, " contains missing or non-finite predictions.",
           call. = FALSE)
    }

    if (any(values < 0 | values > 1)) {
      stop(name, " contains probabilities outside [0, 1].",
           call. = FALSE)
    }
  }

  invisible(NULL)
}
```

## SLearner
### Inherits
- Inherits from `MetaLearner` class.
### Methods
- fit:
  - Validates training data with `validatePlceData`
  - Generates the specification required to train the Plp model
  - Defines the interactions to be included in the model. This is only relevant
    for regression models, not machine learning models.
  - Trains the model
- predict:
  - Ensures the model is actually fitted
  - Validates the prediction data with validatePlceData (purpose = "prediction")
## TLearner
## PlpOutcomeModel
### Outline

``` R
PlpOutcomeModel <- R6::R6Class(
  classname = "PlpOutcomeModel",

  public = list(
    initialize = function(settings) {
      private$settings <- settings
    },

    fit = function(data) {
      # Convert inputs, set up folds, and prepare preprocessing.
      prepared <- private$preparePlpTraining(data)

      model <- PatientLevelPrediction::fitPlp(
        trainData = prepared$trainData,
        modelSettings = private$settings$modelSettings,
        hyperparameterSettings =
          private$settings$hyperparameterSettings,
        analysisId = prepared$analysisId,
        analysisPath = prepared$analysisPath
      )

      # Replace fitted state only after successful training.
      private$plpModel <- model
      private$featureSchema <- prepared$featureSchema

      invisible(self)
    },

    predictRisk = function(newdata) {
      if (!self$isFitted()) {
        stop("Call fit() before predictRisk().", call. = FALSE)
      }

      prepared <- private$preparePlpPrediction(newdata)

      predictions <- PatientLevelPrediction::predictPlp(
        plpModel = private$plpModel,
        plpData = prepared$plpData,
        population = prepared$population
      )

      # Return probabilities in exactly the requested row order.
      private$alignPredictions(
        predictions = predictions,
        rowIds = prepared$population$rowId
      )
    },

    isFitted = function() {
      !is.null(private$plpModel)
    },

    getSettings = function() {
      private$settings
    },

    getTrainingDetails = function() {
      if (!self$isFitted()) {
        return(NULL)
      }

      private$plpModel$trainDetails
    }
  ),

  private = list(
    settings = NULL,
    plpModel = NULL,
    featureSchema = NULL,

    preparePlpTraining = function(data) {
      stop("PLP training conversion is not implemented.")
    },

    preparePlpPrediction = function(newdata) {
      stop("PLP prediction conversion is not implemented.")
    },

    alignPredictions = function(predictions, rowIds) {
      if (anyNA(rowIds) || anyDuplicated(rowIds)) {
        stop("Requested rowIds must be unique and nonmissing.")
      }

      if (anyNA(predictions$rowId) ||
          anyDuplicated(predictions$rowId)) {
        stop("PLP returned missing or duplicate rowIds.")
      }

      position <- match(rowIds, predictions$rowId)

      if (anyNA(position)) {
        stop("PLP did not return a prediction for every rowId.")
      }

      risk <- predictions$value[position]

      if (!is.numeric(risk) ||
          length(risk) != length(rowIds) ||
          any(!is.finite(risk)) ||
          any(risk < 0 | risk > 1)) {
        stop("PLP returned invalid outcome probabilities.")
      }

      risk
    }
  )
)
```

# Functions
## createCateStudySettings
### Inputs
- targetId
- comparatorId
- outcomeId
- riskWindowStart
- riskWindowEnd
- washoutPeriod
- firstExposureOnly
### Outputs
- list containing the inputs
### Description
Function that generates a list of settings to be fed into `getDbCateData`


## getDbCateData
### Inputs
- connectionDetails
- cdmDatabaseSchema
- cohortDatabaseSchema
- cohortTable
- outcomeDatabaseSchema (default same as `cohortDatabaseSchema`)
- outcomeTable
- cateStudySettings (generated from `createCateStudySettings`)
- covariateSettings

### Outputs
- An Andromeda object containing the cohorts.
> **Question**
> Is this using duckdb on the background? Verify during the interview (grill-me
> session).

### Contents
- Similar to `CohortMethod::getDbCohortMethodData`


## createSLearnerSettings

### Description
Generates the settings for creating a `SLearner` object


### Inputs
- modelSettings: the settings for the model to be fitted, generated with
  `createModelSettings`
- interactions: what covariate-treatment interactions will be modeled (How is
  this going to be implemented???)

### Outputs
- A list of settings to be fed to XXXX

### Contents

## createTLearnerSettings

### Description
Generates the settings for creating a `TLearner` R6-object

### Inputs
- treatmentModelSettings: the settings for the model to be fitted within the
  treatment arm, generated with `createModelSettings`
- comparatorModelSettings: the settings for the model to be fitted within the
  comparator arm, generated with `createModelSettings`
- interactions: what covariate-treatment interactions will be modeled (How is
  this going to be implemented???)

### Outputs

### Contents


## createCateLearner

### Description
Generates a learner object based on the settings. Currently it supports the
generation of an SLearner or a TLearner R6-object.

### Inputs
- cateSettings: either generated with `createSLearnerSettings` or
  `createTLearnerSettings`.

### Outputs
- An R6 SLearner or TLearner object.
