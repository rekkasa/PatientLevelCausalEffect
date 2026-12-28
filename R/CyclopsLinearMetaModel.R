getCyclopsPopulationRowCount <- function(population) {
	if (!is.data.frame(population)) {
		return(0L)
	}
	nrow(population)
}

#' Extract and validate sparse COO covariates for Cyclops
#'
#' @description Reads non-temporal, non-aggregated covariates from `data` for
#'   `population$rowId` without mutating caller-owned stores, sums duplicate
#'   `(rowId, covariateId)` entries, and drops zero values.
#' @param data An open, valid `PlceData` object.
#' @param population A data frame containing `rowId`.
#' @param featureSchema A `PlceFeatureSchema` describing valid covariate IDs.
#' @returns A data frame with numeric columns `rowId`, `covariateId`, and
#'   `covariateValue`.
#' @keywords internal
#' @noRd
extractCyclopsCovariates <- function(data, population, featureSchema) {
	if (FeatureExtraction::isTemporalCovariateData(data) ||
		FeatureExtraction::isAggregatedCovariateData(data)) {
		rlang::abort("data must contain non-temporal, non-aggregated covariates.")
	}
	covariates <- collectTable(data$covariates)
	covariateValues <- covariates$covariateValue
	validValues <- is.numeric(covariateValues) &&
		is.null(attributes(covariateValues)) &&
		length(covariateValues) == nrow(covariates) &&
		!anyNA(covariateValues) &&
		all(is.finite(covariateValues))
	if (!validValues) {
		rlang::abort("covariates$covariateValue must contain finite numeric values.")
	}
	if (any(!covariates$covariateId %in% featureSchema$covariateIds)) {
		rlang::abort(
			"covariates$covariateId must occur in covariateRef$covariateId."
		)
	}
	keepRows <- covariates$rowId %in% population$rowId
	rowId <- as.numeric(covariates$rowId[keepRows])
	covariateId <- as.numeric(covariates$covariateId[keepRows])
	covariateValue <- as.numeric(covariateValues[keepRows])
	if (length(rowId) > 1L) {
		ord <- order(rowId, covariateId)
		rowId <- rowId[ord]
		covariateId <- covariateId[ord]
		covariateValue <- covariateValue[ord]
		nRows <- length(rowId)
		isNew <- c(
			TRUE,
			(rowId[-1L] != rowId[-nRows]) | (covariateId[-1L] != covariateId[-nRows])
		)
		if (any(!isNew)) {
			groupId <- cumsum(isNew)
			covariateValue <- as.numeric(
				rowsum(x = covariateValue, group = groupId, reorder = FALSE)[, 1L]
			)
			if (anyNA(covariateValue) || !all(is.finite(covariateValue))) {
				rlang::abort("covariates$covariateValue must contain finite numeric values.")
			}
			rowId <- rowId[isNew]
			covariateId <- covariateId[isNew]
		}
	}
	nonZero <- covariateValue != 0
	data.frame(
		rowId = rowId[nonZero],
		covariateId = covariateId[nonZero],
		covariateValue = covariateValue[nonZero],
		stringsAsFactors = FALSE
	)
}

#' Validate that a fitted Cyclops model converged with finite coefficients
#'
#' @param fittedModel Object returned by `Cyclops::fitCyclopsModel()`.
#' @returns Invisibly returns `fittedModel`.
#' @keywords internal
#' @noRd
validateFittedCyclopsModel <- function(fittedModel) {
	if (!inherits(x = fittedModel, what = "cyclopsFit") ||
		!identical(x = fittedModel$return_flag, y = "SUCCESS")) {
		rlang::abort("Cyclops fitting did not return a converged model.")
	}
	coefficients <- stats::coef(fittedModel)
	validCoefficients <- is.numeric(coefficients) &&
		is.null(dim(coefficients)) &&
		length(coefficients) >= 1L &&
		!anyNA(coefficients) &&
		all(is.finite(coefficients))
	if (!validCoefficients) {
		rlang::abort("Cyclops fitting did not return a converged model.")
	}
	invisible(fittedModel)
}

#' Validate and reorder named Cyclops predictions to requested row order
#'
#' @param predictions Named numeric vector returned by
#'   `stats::predict(cyclopsFit, ...)`.
#' @param requestedRowIds Numeric vector of unique requested row IDs.
#' @returns Unnamed numeric vector aligned to `requestedRowIds`.
#' @keywords internal
#' @noRd
alignCyclopsPredictions <- function(predictions, requestedRowIds) {
	predictionNames <- names(predictions)
	validShape <- is.numeric(predictions) &&
		is.null(dim(predictions)) &&
		!inherits(x = predictions, what = "integer64") &&
		length(predictions) == length(requestedRowIds) &&
		!is.null(predictionNames) &&
		!anyNA(predictionNames)
	if (!validShape) {
		rlang::abort(
			"Cyclops predictions must contain one finite numeric result for every requested row."
		)
	}
	predictionRowIds <- suppressWarnings(as.numeric(predictionNames))
	validIds <- !anyNA(predictionRowIds) &&
		all(is.finite(predictionRowIds)) &&
		all(predictionRowIds == floor(predictionRowIds)) &&
		!anyDuplicated(predictionRowIds)
	if (!validIds) {
		rlang::abort(
			"Cyclops predictions must contain one finite numeric result for every requested row."
		)
	}
	positions <- match(x = requestedRowIds, table = predictionRowIds)
	if (anyNA(positions)) {
		rlang::abort(
			"Cyclops predictions must contain one finite numeric result for every requested row."
		)
	}
	aligned <- unname(as.numeric(predictions[positions]))
	if (anyNA(aligned) || !all(is.finite(aligned))) {
		rlang::abort(
			"Cyclops predictions must contain one finite numeric result for every requested row."
		)
	}
	aligned
}

CyclopsLinearMetaModel <- R6::R6Class(
	classname = "CyclopsLinearMetaModel",
	private = list(
		settings = NULL,
		cyclopsModel = NULL,
		featureSchema = NULL,
		fittedFeatures = NULL
	),
	public = list(
		initialize = function(metaModelSettings) {
			validateMetaModelSettings(
				settings = metaModelSettings,
				argumentName = "metaModelSettings"
			)
			if (!inherits(x = metaModelSettings, what = "LinearRegressionMetaModelSettings")) {
				rlang::abort(
					"metaModelSettings must inherit from LinearRegressionMetaModelSettings."
				)
			}
			private$settings <- metaModelSettings
		},
		fit = function(data, population, outputDirectory, response) {
			logOutcomeModelEvent(
				level = "info",
				event = "outcome_model.fit.started",
				fields = list(row_count = getCyclopsPopulationRowCount(population))
			)
			startTime <- proc.time()[["elapsed"]]
			tryCatch(
				expr = {
					validatePlceData(data = data, purpose = "prediction")
					validateOutcomeModelPredictionPopulation(
						data = data,
						population = population
					)
					y <- validateContinuousModelResponse(
						response = response,
						population = population
					)
					fittedFeatures <- captureOutcomeFeatures(
						covariateRef = data$covariateRef,
						analysisRef = data$analysisRef
					)
					covariates <- extractCyclopsCovariates(
						data = data,
						population = population,
						featureSchema = fittedFeatures$schema
					)
					settings <- private$settings
					if (isTRUE(settings$prior$useCrossValidation)) {
						if (nrow(population) < settings$control$fold) {
							rlang::abort(
								"population must contain at least control$fold rows for cross-validation."
							)
						}
						if (nrow(population) < settings$control$minCVData) {
							rlang::abort(
								"population must contain at least control$minCVData rows for cross-validation."
							)
						}
					}
					validateOutcomeModelOutputDirectory(outputDirectory = outputDirectory)
					outcomes <- data.frame(
						rowId = as.numeric(population$rowId),
						y = as.numeric(y),
						stringsAsFactors = FALSE
					)
					cyclopsData <- Cyclops::convertToCyclopsData(
						outcomes = outcomes,
						covariates = covariates,
						modelType = "ls",
						addIntercept = TRUE,
						checkRowIds = FALSE,
						normalize = NULL,
						quiet = TRUE
					)
					fittedModel <- Cyclops::fitCyclopsModel(
						cyclopsData = cyclopsData,
						prior = settings$prior,
						control = settings$control,
						forceNewObject = TRUE
					)
					validateFittedCyclopsModel(fittedModel = fittedModel)
					artifact <- list(
						model = fittedModel,
						outcomeType = "continuous",
						featureSchema = fittedFeatures$schema,
						settings = settings
					)
					saveRDS(
						object = artifact,
						file = file.path(outputDirectory, "model.rds")
					)
					private$cyclopsModel <- fittedModel
					private$featureSchema <- fittedFeatures$schema
					private$fittedFeatures <- fittedFeatures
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
						fields = list(row_count = getCyclopsPopulationRowCount(population))
					)
					stop(error)
				}
			)
		},
		predict = function(data, population) {
			logOutcomeModelEvent(
				level = "info",
				event = "outcome_model.predict.started",
				fields = list(row_count = getCyclopsPopulationRowCount(population))
			)
			startTime <- proc.time()[["elapsed"]]
			tryCatch(
				expr = {
					validateFittedState(isFitted = self$isFitted())
					validatePlceData(data = data, purpose = "prediction")
					validateOutcomeModelPredictionPopulation(
						data = data,
						population = population
					)
					predictionFeatures <- captureOutcomeFeatures(
						covariateRef = data$covariateRef,
						analysisRef = data$analysisRef
					)
					getPredictionFeatureAlignment(
						fittedFeatures = private$fittedFeatures,
						predictionFeatures = predictionFeatures
					)
					covariates <- extractCyclopsCovariates(
						data = data,
						population = population,
						featureSchema = predictionFeatures$schema
					)
					covariates <- covariates[
						covariates$covariateId %in% private$featureSchema$covariateIds,
						,
						drop = FALSE
					]
					rownames(covariates) <- NULL
					coefficients <- stats::coef(private$cyclopsModel)
					if (length(coefficients) == 1L) {
						validIntercept <- identical(names(coefficients), "(Intercept)") &&
							is.numeric(coefficients) &&
							is.null(dim(coefficients)) &&
							!anyNA(coefficients) &&
							all(is.finite(coefficients))
						if (!validIntercept) {
							rlang::abort(
								"Cyclops fitting did not return a valid intercept coefficient."
							)
						}
						predictions <- rep.int(
							x = as.numeric(coefficients[[1L]]),
							times = nrow(population)
						)
					} else {
						newOutcomes <- data.frame(
							rowId = as.numeric(population$rowId),
							stringsAsFactors = FALSE
						)
						rawPredictions <- stats::predict(
							object = private$cyclopsModel,
							newOutcomes = newOutcomes,
							newCovariates = covariates
						)
						predictions <- alignCyclopsPredictions(
							predictions = rawPredictions,
							requestedRowIds = population$rowId
						)
					}
					validateOutcomeModelPredictions(
						predictions = predictions,
						rowIds = population$rowId,
						outcomeType = "continuous"
					)
					logOutcomeModelEvent(
						level = "info",
						event = "outcome_model.predict.completed",
						fields = list(
							row_count = nrow(population),
							elapsed_seconds = proc.time()[["elapsed"]] - startTime
						)
					)
					predictions
				},
				error = function(error) {
					logOutcomeModelEvent(
						level = "error",
						event = "outcome_model.predict.failed",
						fields = list(row_count = getCyclopsPopulationRowCount(population))
					)
					stop(error)
				}
			)
		},
		isFitted = function() {
			!is.null(private$cyclopsModel) &&
				!is.null(private$featureSchema) &&
				!is.null(private$fittedFeatures)
		},
		getSettings = function() {
			private$settings
		}
	)
)

#' Create a Cyclops linear meta-model adapter
#'
#' @param metaModelSettings A `LinearRegressionMetaModelSettings` object.
#' @returns An unfitted `CyclopsLinearMetaModel` R6 instance.
#' @keywords internal
#' @noRd
createLinearMetaModel <- function(metaModelSettings) {
	CyclopsLinearMetaModel$new(metaModelSettings = metaModelSettings)
}
