validatePlpOutputDirectory <- function(outputDirectory) {
  valid <- is.character(outputDirectory) && length(outputDirectory) == 1L &&
    !is.na(outputDirectory) && nzchar(outputDirectory)
  if (!valid) {
    rlang::abort("outputDirectory must be one nonempty character path.")
  }
  if (file.exists(outputDirectory) && !dir.exists(outputDirectory)) {
    rlang::abort("outputDirectory must be a directory path.")
  }
  if (dir.exists(outputDirectory)) {
    contents <- list.files(
      path = outputDirectory,
      all.files = TRUE,
      no.. = TRUE
    )
    if (length(contents) > 0L) {
      rlang::abort("outputDirectory must be empty before fitting.")
    }
  } else if (!dir.create(path = outputDirectory, recursive = TRUE)) {
    rlang::abort("outputDirectory could not be created.")
  }
  invisible(outputDirectory)
}

validatePlpPopulationRowIds <- function(data, population, argumentName) {
  validateRowIds(
    rowIds = population$rowId,
    argumentName = stringr::str_c(argumentName, "$rowId")
  )
  dataPopulation <- collectTable(data@population)
  if (any(!population$rowId %in% dataPopulation$rowId)) {
    rlang::abort(
      stringr::str_c(argumentName, "$rowId must reference rows in data.")
    )
  }
  invisible(population)
}

validatePlpPredictionPopulation <- function(data, population) {
  if (!is.data.frame(population) || !"rowId" %in% names(population)) {
    rlang::abort("population must be a data.frame containing rowId.")
  }
  validatePlpPopulationRowIds(
    data = data,
    population = population,
    argumentName = "population"
  )
  invisible(population)
}

createPlpPopulation <- function(population,
                                dataPopulation,
                                riskWindowStart,
                                riskWindowEnd) {
  plpPopulation <- as.data.frame(population, stringsAsFactors = FALSE)
  dataPopulation <- collectTable(dataPopulation)
  dataRows <- match(x = plpPopulation$rowId, table = dataPopulation$rowId)
  plpPopulation$subjectId <- dataPopulation$subjectId[dataRows]
  plpPopulation$cohortStartDate <- dataPopulation$indexDate[dataRows]
  attr(plpPopulation, "metaData") <- list(
    outcomeId = NA_integer_,
    targetId = NA_integer_,
    restrictPlpDataSettings = NULL,
    populationSettings =
      PatientLevelPrediction::createStudyPopulationSettings(
        riskWindowStart = riskWindowStart,
        riskWindowEnd = riskWindowEnd,
        requireTimeAtRisk = FALSE
      ),
    attrition = NULL
  )
  plpPopulation
}

createPlpData <- function(data) {
  covariateData <- Andromeda::copyAndromeda(andromeda = data)
  class(covariateData) <- "CovariateData"
  metaData <- attr(covariateData, "metaData")
  if (is.null(metaData)) {
    metaData <- list()
  }
  metaData$databaseDetails <- list(
    cdmDatabaseSchema = NA_character_,
    cdmDatabaseName = NA_character_,
    cdmDatabaseId = NA_character_
  )
  metaData$covariateSettings <- NULL
  attr(covariateData, "metaData") <- metaData
  plpData <- list(covariateData = covariateData, metaData = metaData)
  class(plpData) <- "plpData"
  plpData
}

closePlpCovariateData <- function(plpData) {
  if (is.null(plpData) || is.null(plpData$covariateData)) {
    return(invisible(NULL))
  }
  try(
    expr = Andromeda::close(plpData$covariateData),
    silent = TRUE
  )
  invisible(NULL)
}

validatePlpPredictions <- function(predictions, requestedRowIds) {
  if (!is.data.frame(predictions) ||
    !all(c("rowId", "value") %in% names(predictions))) {
    rlang::abort("PLP predictions must contain rowId and value columns.")
  }
  validateRowIds(
    rowIds = predictions$rowId,
    argumentName = "PLP predictions$rowId"
  )
  if (length(predictions$value) != length(predictions$rowId) ||
    !is.numeric(predictions$value) || !is.null(dim(predictions$value)) ||
    anyNA(predictions$value) || !all(is.finite(predictions$value)) ||
    any(predictions$value < 0 | predictions$value > 1)) {
    rlang::abort("PLP predictions must contain finite probabilities in [0, 1].")
  }
  positions <- match(x = requestedRowIds, table = predictions$rowId)
  if (anyNA(positions) || length(predictions$rowId) != length(requestedRowIds) ||
    any(!predictions$rowId %in% requestedRowIds)) {
    rlang::abort("PLP predictions must contain one result for every requested row.")
  }
  predictions$value[positions]
}

logPlpOutcomeModelEvent <- function(level, event, fields) {
  try(
    expr = logCateEvent(level = level, event = event, fields = fields),
    silent = TRUE
  )
  invisible(NULL)
}

getPlpPopulationRowCount <- function(population) {
  if (!is.data.frame(population)) {
    return(0L)
  }
  nrow(population)
}

PlpOutcomeModel <- R6::R6Class(
  classname = "PlpOutcomeModel",
  private = list(
    modelSettings = NULL,
    hyperParameterSettings = NULL,
    plpModel = NULL,
    featureSchema = NULL,
    riskWindowStart = NULL,
    riskWindowEnd = NULL
  ),
  public = list(
    initialize = function(modelSettings, hyperParameterSettings = NULL) {
      validateModelSettings(
        modelSettings = modelSettings,
        argumentName = "modelSettings"
      )
      validateHyperparameterSettings(
        hyperparameterSettings = hyperParameterSettings,
        argumentName = "hyperParameterSettings"
      )
      private$modelSettings <- modelSettings
      private$hyperParameterSettings <- hyperParameterSettings
    },
    fit = function(data, population, outputDirectory) {
      logPlpOutcomeModelEvent(
        level = "info",
        event = "outcome_model.fit.started",
        fields = list(row_count = getPlpPopulationRowCount(population))
      )
      startTime <- proc.time()[["elapsed"]]
      plpData <- NULL
      trainData <- NULL
      on.exit(closePlpCovariateData(plpData = trainData), add = TRUE)
      on.exit(closePlpCovariateData(plpData = plpData), add = TRUE)
      tryCatch(
        expr = {
          validateCateData(data = data, purpose = "prediction")
          validateTrainingPopulation(
            trainingPopulation = population,
            requireBothTreatmentArms = FALSE
          )
          validatePlpPopulationRowIds(
            data = data,
            population = population,
            argumentName = "population"
          )
          validatePlpOutputDirectory(outputDirectory = outputDirectory)
          featureSchema <- createFeatureSchema(covariateRef = data$covariateRef)
          riskWindowStart <- data@studySettings$riskWindowStart
          riskWindowEnd <- data@studySettings$riskWindowEnd
          plpData <- createPlpData(data = data)
          plpPopulation <- createPlpPopulation(
            population = population,
            dataPopulation = data@population,
            riskWindowStart = riskWindowStart,
            riskWindowEnd = riskWindowEnd
          )
          splitSettings <- PatientLevelPrediction::createDefaultSplitSetting(
            testFraction = 0,
            trainFraction = 1,
            splitSeed = 1L,
            nfold = 3L,
            type = "stratified"
          )
          trainData <- withr::with_seed(
            seed = 1L,
            code = PatientLevelPrediction::splitData(
              plpData = plpData,
              population = plpPopulation,
              splitSettings = splitSettings
            )
          )$Train
          hyperParameterSettings <- private$hyperParameterSettings
          if (is.null(hyperParameterSettings)) {
            hyperParameterSettings <-
              PatientLevelPrediction::createHyperparameterSettings()
          }
          fittedModel <- PatientLevelPrediction::fitPlp(
            trainData = trainData,
            modelSettings = private$modelSettings,
            hyperparameterSettings = hyperParameterSettings,
            analysisId = 1L,
            analysisPath = outputDirectory
          )
          if (!inherits(x = fittedModel, what = "plpModel")) {
            rlang::abort("PLP fitting did not return a plpModel.")
          }
          private$plpModel <- fittedModel
          private$featureSchema <- featureSchema
          private$riskWindowStart <- riskWindowStart
          private$riskWindowEnd <- riskWindowEnd
          logPlpOutcomeModelEvent(
            level = "info",
            event = "outcome_model.fit.completed",
            fields = list(
              row_count = nrow(population),
              elapsed_seconds = proc.time()[["elapsed"]] - startTime
            )
          )
          fittedModel
        },
        error = function(error) {
          logPlpOutcomeModelEvent(
            level = "error",
            event = "outcome_model.fit.failed",
            fields = list(
              row_count = getPlpPopulationRowCount(population)
            )
          )
          stop(error)
        }
      )
    },
    predictRisk = function(data, population) {
      logPlpOutcomeModelEvent(
        level = "info",
        event = "outcome_model.predict.started",
        fields = list(row_count = getPlpPopulationRowCount(population))
      )
      startTime <- proc.time()[["elapsed"]]
      plpData <- NULL
      on.exit(closePlpCovariateData(plpData = plpData), add = TRUE)
      tryCatch(
        expr = {
          validateFittedState(isFitted = self$isFitted())
          validateCateData(data = data, purpose = "prediction")
          validatePlpPredictionPopulation(data = data, population = population)
          validateFeatureSchema(
            covariateRef = data$covariateRef,
            featureSchema = private$featureSchema
          )
          plpData <- createPlpData(data = data)
          plpPopulation <- createPlpPopulation(
            population = population,
            dataPopulation = data@population,
            riskWindowStart = private$riskWindowStart,
            riskWindowEnd = private$riskWindowEnd
          )
          predictions <- PatientLevelPrediction::predictPlp(
            plpModel = private$plpModel,
            plpData = plpData,
            population = plpPopulation,
            timepoint = private$riskWindowEnd
          )
          risk <- validatePlpPredictions(
            predictions = predictions,
            requestedRowIds = population$rowId
          )
          logPlpOutcomeModelEvent(
            level = "info",
            event = "outcome_model.predict.completed",
            fields = list(
              row_count = nrow(population),
              elapsed_seconds = proc.time()[["elapsed"]] - startTime
            )
          )
          risk
        },
        error = function(error) {
          logPlpOutcomeModelEvent(
            level = "error",
            event = "outcome_model.predict.failed",
            fields = list(
              row_count = getPlpPopulationRowCount(population)
            )
          )
          stop(error)
        }
      )
    },
    isFitted = function() {
      !is.null(private$plpModel)
    },
    getSettings = function() {
      list(
        modelSettings = private$modelSettings,
        hyperParameterSettings = private$hyperParameterSettings
      )
    }
  )
)
