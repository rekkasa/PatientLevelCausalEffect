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
		populationSettings = PatientLevelPrediction::createStudyPopulationSettings(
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

projectPlpCovariates <- function(covariateData, fittedFeatures) {
	covariateData[["covariateRef"]] <- fittedFeatures$covariateRef
	if (!is.null(fittedFeatures$analysisRef)) {
		covariateData[["analysisRef"]] <- fittedFeatures$analysisRef
	}
	DBI::dbExecute(
		conn = covariateData,
		statement = paste(
			"DELETE FROM covariates WHERE NOT EXISTS (",
			"SELECT 1 FROM covariateRef",
			"WHERE covariateRef.covariateId = covariates.covariateId)"
		)
	)
	invisible(covariateData)
}

getPlpPopulationRowCount <- function(population) {
	if (!is.data.frame(population)) {
		return(0L)
	}
	nrow(population)
}

isPlpIdVector <- function(value) {
	is.atomic(value) && !is.object(value) && is.null(dim(value)) &&
		(is.numeric(value) || is.character(value)) && !anyNA(value)
}

validatePlpRidgeSelection <- function(includeCovariateIds, treatmentCovariateId) {
	if (is.null(includeCovariateIds)) {
		return(invisible(NULL))
	}
	valid <- is.atomic(includeCovariateIds) && !is.object(includeCovariateIds) &&
		is.null(dim(includeCovariateIds)) && !anyNA(includeCovariateIds)
	if (valid && length(includeCovariateIds) > 0L) {
		valid <- isPlpIdVector(value = includeCovariateIds) &&
			as.character(treatmentCovariateId) %in%
				as.character(includeCovariateIds)
	}
	if (!valid) {
		rlang::abort(
			"PLP Ridge includeCovariateIds must include the treatment covariate."
		)
	}
	invisible(NULL)
}

#' Prepare fit-local PLP Ridge settings that exempt treatment from shrinkage
#'
#' @param modelSettings A PatientLevelPrediction `modelSettings` list.
#' @param treatmentCovariateId Optional validated numeric treatment feature ID.
#' @returns The original settings, or a copy with treatment added to
#'   `param$priorParams$exclude` for recognized Ridge logistic models.
#' @keywords internal
#' @noRd
preparePlpTreatmentSettings <- function(modelSettings, treatmentCovariateId) {
	if (is.null(treatmentCovariateId) || !is.list(modelSettings) ||
		!is.list(modelSettings$settings) ||
		!identical(modelSettings$settings$modelName, "ridgeLogisticRegression")) {
		return(modelSettings)
	}
	validRidgeShape <- is.list(modelSettings$param) &&
		is.list(modelSettings$param$priorParams) &&
		identical(modelSettings$fitFunction, "fitCyclopsModel") &&
		identical(modelSettings$param$priorParams$priorType, "normal")
	exclude <- if (validRidgeShape) {
		modelSettings$param$priorParams$exclude
	} else {
		NULL
	}
	if (!validRidgeShape || (!is.null(exclude) && !isPlpIdVector(value = exclude))) {
		rlang::abort("Unsupported PLP Ridge settings for treatment exemption.")
	}
	validatePlpRidgeSelection(
		includeCovariateIds = modelSettings$param$includeCovariateIds,
		treatmentCovariateId = treatmentCovariateId
	)
	if (!is.null(exclude) &&
		as.character(treatmentCovariateId) %in% as.character(exclude)) {
		return(modelSettings)
	}
	modelSettings$param$priorParams$exclude <- if (is.character(exclude)) {
		c(exclude, as.character(treatmentCovariateId))
	} else {
		c(
			if (is.null(exclude)) numeric() else exclude,
			as.numeric(treatmentCovariateId)
		)
	}
	modelSettings
}

PlpOutcomeModel <- R6::R6Class(
	classname = "PlpOutcomeModel",
	private = list(
		settings = NULL,
		plpModel = NULL,
		featureSchema = NULL,
		fittedFeatures = NULL,
		riskWindowStart = NULL,
		riskWindowEnd = NULL,
		treatmentCovariateId = NULL
	),
	public = list(
		initialize = function(outcomeModelSettings, treatmentCovariateId = NULL) {
			validateOutcomeModelSettings(
				settings = outcomeModelSettings,
				argumentName = "outcomeModelSettings"
			)
			if (!inherits(x = outcomeModelSettings, what = "PlpOutcomeModelSettings") ||
				!identical(x = outcomeModelSettings$backend, y = "plp")) {
				rlang::abort("outcomeModelSettings must be a PlpOutcomeModelSettings spec with backend plp.")
			}
			private$settings <- outcomeModelSettings
			private$treatmentCovariateId <- validateTreatmentCovariateId(
				treatmentCovariateId = treatmentCovariateId
			)
		},
		fit = function(data, population, outputDirectory) {
			logOutcomeModelEvent(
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
					validatePlceData(data = data, purpose = "prediction")
					validateTrainingPopulation(
						trainingPopulation = population,
						requireBothTreatmentArms = FALSE
					)
					validateOutcomeModelPopulationRowIds(
						data = data,
						population = population,
						argumentName = "population"
					)
					validateOutcomeModelOutputDirectory(outputDirectory = outputDirectory)
					fittedFeatures <- captureOutcomeFeatures(
						covariateRef = data$covariateRef,
						analysisRef = data$analysisRef
					)
					featureSchema <- fittedFeatures$schema
					validateTreatmentCovariateFeature(
						featureSchema = featureSchema,
						treatmentCovariateId = private$treatmentCovariateId
					)
					modelSettings <- preparePlpTreatmentSettings(
						modelSettings = private$settings$modelSettings,
						treatmentCovariateId = private$treatmentCovariateId
					)
					riskWindowStart <- data@studySettings$riskWindowStart
					riskWindowEnd <- data@studySettings$riskWindowEnd
					plpData <- createPlpData(data = data)
					plpPopulation <- createPlpPopulation(
						population = population,
						dataPopulation = data@population,
						riskWindowStart = riskWindowStart,
						riskWindowEnd = riskWindowEnd
					)
					plpPopulation$outcomeCount <- as.numeric(plpPopulation$outcomeCount)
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
					hyperParameterSettings <- private$settings$hyperParameterSettings
					if (is.null(hyperParameterSettings)) {
						hyperParameterSettings <-
							PatientLevelPrediction::createHyperparameterSettings()
					}
					fittedModel <- PatientLevelPrediction::fitPlp(
						trainData = trainData,
						modelSettings = modelSettings,
						hyperparameterSettings = hyperParameterSettings,
						analysisId = 1L,
						analysisPath = outputDirectory
					)
					if (!inherits(x = fittedModel, what = "plpModel")) {
						rlang::abort("PLP fitting did not return a plpModel.")
					}
					PatientLevelPrediction::savePlpModel(
						plpModel = fittedModel,
						dirPath = file.path(outputDirectory, "model")
					)
					private$plpModel <- fittedModel
					private$featureSchema <- featureSchema
					private$fittedFeatures <- fittedFeatures
					private$riskWindowStart <- riskWindowStart
					private$riskWindowEnd <- riskWindowEnd
					logOutcomeModelEvent(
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
					logOutcomeModelEvent(
						level = "error",
						event = "outcome_model.fit.failed",
						fields = list(row_count = getPlpPopulationRowCount(population))
					)
					stop(error)
				}
			)
		},
		predict = function(data, population) {
			logOutcomeModelEvent(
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
					validatePlceData(data = data, purpose = "prediction")
					validateOutcomeModelPredictionPopulation(data = data, population = population)
					predictionFeatures <- captureOutcomeFeatures(
						covariateRef = data$covariateRef,
						analysisRef = data$analysisRef
					)
					alignment <- getPredictionFeatureAlignment(
						fittedFeatures = private$fittedFeatures,
						predictionFeatures = predictionFeatures
					)
					observationIds <- dplyr::pull(
						dplyr::distinct(data$covariates, covariateId),
						covariateId
					)
					if (any(
						!observationIds %in% predictionFeatures$schema$covariateIds
					)) {
						rlang::abort(
							"covariates$covariateId must occur in covariateRef$covariateId."
						)
					}
					plpData <- createPlpData(data = data)
					if (length(alignment$missingIds) > 0L ||
						length(alignment$unexpectedIds) > 0L) {
						projectPlpCovariates(
							covariateData = plpData$covariateData,
							fittedFeatures = private$fittedFeatures
						)
					}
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
						predictions = predictions, requestedRowIds = population$rowId
					)
					validateOutcomeModelPredictions(
						predictions = risk,
						rowIds = population$rowId,
						outcomeType = "binary"
					)
					logOutcomeModelEvent(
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
					logOutcomeModelEvent(
						level = "error",
						event = "outcome_model.predict.failed",
						fields = list(row_count = getPlpPopulationRowCount(population))
					)
					stop(error)
				}
			)
		},
		isFitted = function() {
			!is.null(private$plpModel) && !is.null(private$featureSchema) &&
				!is.null(private$fittedFeatures)
		},
		getSettings = function() {
			private$settings
		}
	)
)

validatePlpPredictions <- function(predictions, requestedRowIds) {
	if (!is.data.frame(predictions) ||
		!all(c("rowId", "value") %in% names(predictions))) {
		rlang::abort("PLP predictions must contain rowId and value columns.")
	}
	validateRowIds(rowIds = predictions$rowId, argumentName = "PLP predictions$rowId")
	if (!is.numeric(predictions$value) || !is.null(dim(predictions$value)) ||
		anyNA(predictions$value) || !all(is.finite(predictions$value))) {
		rlang::abort("PLP predictions must contain finite numeric values.")
	}
	positions <- match(x = requestedRowIds, table = predictions$rowId)
	if (anyNA(positions) || nrow(predictions) != length(requestedRowIds)) {
		rlang::abort("PLP predictions must contain one result for every requested row.")
	}
	predictions$value[positions]
}
