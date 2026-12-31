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

#' Validate stored per-covariate feature scales
#'
#' @param featureScales Data frame with columns `covariateId` and `scale`.
#' @returns Invisibly returns `featureScales`.
#' @keywords internal
#' @noRd
validateCyclopsFeatureScales <- function(featureScales) {
	if (!is.data.frame(featureScales) ||
		!identical(x = names(featureScales), y = c("covariateId", "scale"))) {
		rlang::abort(
			"featureScales must contain unique covariateId values and positive finite scales."
		)
	}
	covariateIds <- featureScales$covariateId
	scales <- featureScales$scale
	validIds <- is.numeric(covariateIds) &&
		is.null(dim(covariateIds)) &&
		!is.object(covariateIds) &&
		length(covariateIds) == nrow(featureScales) &&
		!anyNA(covariateIds) &&
		all(is.finite(covariateIds)) &&
		all(covariateIds == floor(covariateIds)) &&
		!anyDuplicated(covariateIds)
	validScales <- is.numeric(scales) &&
		is.null(dim(scales)) &&
		!is.object(scales) &&
		length(scales) == nrow(featureScales) &&
		!anyNA(scales) &&
		all(is.finite(scales)) &&
		all(scales > 0)
	if (!validIds || !validScales) {
		rlang::abort(
			"featureScales must contain unique covariateId values and positive finite scales."
		)
	}
	invisible(featureScales)
}

#' Compute per-covariate scaling factors from sparse training covariates
#'
#' @param covariates Post-dedup data frame with numeric columns `rowId`,
#'   `covariateId`, and `covariateValue`.
#' @param populationRowCount Total number of rows in the training population.
#' @param normalize Scaling mode: `"max"`, `"stdev"`, or `"none"`.
#' @returns A data frame with columns `covariateId` and `scale`.
#' @keywords internal
#' @noRd
computeCyclopsFeatureScales <- function(covariates, populationRowCount, normalize) {
	validNormalize <- is.character(normalize) &&
		is.null(dim(normalize)) &&
		!is.object(normalize) &&
		length(normalize) == 1L &&
		!is.na(normalize) &&
		normalize %in% c("max", "stdev", "none")
	if (!validNormalize) {
		rlang::abort("normalize must be one of max, stdev, or none.")
	}
	validRowCount <- is.numeric(populationRowCount) &&
		is.null(dim(populationRowCount)) &&
		!is.object(populationRowCount) &&
		length(populationRowCount) == 1L &&
		!is.na(populationRowCount) &&
		is.finite(populationRowCount) &&
		populationRowCount >= 1 &&
		populationRowCount == floor(populationRowCount)
	if (!validRowCount) {
		rlang::abort("populationRowCount must be a positive whole number.")
	}
	if (!is.data.frame(covariates) ||
		!all(c("covariateId", "covariateValue") %in% names(covariates))) {
		rlang::abort("covariates must be a data.frame containing covariateId and covariateValue.")
	}
	covariateIds <- covariates$covariateId
	validIds <- is.numeric(covariateIds) &&
		is.null(dim(covariateIds)) &&
		!is.object(covariateIds) &&
		length(covariateIds) == nrow(covariates) &&
		!anyNA(covariateIds) &&
		all(is.finite(covariateIds)) &&
		all(covariateIds == floor(covariateIds))
	if (!validIds) {
		rlang::abort("covariates$covariateId must contain finite whole-number numeric values.")
	}
	covariateValues <- covariates$covariateValue
	validValues <- is.numeric(covariateValues) &&
		is.null(dim(covariateValues)) &&
		!is.object(covariateValues) &&
		length(covariateValues) == nrow(covariates) &&
		!anyNA(covariateValues) &&
		all(is.finite(covariateValues))
	if (!validValues) {
		rlang::abort("covariates$covariateValue must contain finite numeric values.")
	}
	emptyScales <- data.frame(
		covariateId = numeric(),
		scale = numeric(),
		stringsAsFactors = FALSE
	)
	if (identical(x = normalize, y = "none") || nrow(covariates) == 0L) {
		return(emptyScales)
	}
	# Sort numerically to avoid character coercion loss on large covariate IDs.
	ord <- order(covariateIds)
	sortedIds <- as.numeric(covariateIds[ord])
	sortedValues <- as.numeric(covariateValues[ord])
	nEntries <- length(sortedIds)
	runStarts <- which(c(TRUE, sortedIds[-1L] != sortedIds[-nEntries]))
	runEnds <- c(runStarts[-1L] - 1L, nEntries)
	uniqueIds <- sortedIds[runStarts]
	scales <- numeric(length(uniqueIds))
	nRows <- as.numeric(populationRowCount)
	for (k in seq_along(uniqueIds)) {
		vals <- sortedValues[runStarts[[k]]:runEnds[[k]]]
		if (length(vals) > nRows) {
			rlang::abort("Covariate entries exceed populationRowCount for a covariate.")
		}
		maxAbs <- max(abs(vals))
		if (identical(x = normalize, y = "max")) {
			if (maxAbs > 0) {
				scales[[k]] <- maxAbs
			} else {
				scales[[k]] <- 1
			}
		} else if (maxAbs == 0) {
			scales[[k]] <- 1
		} else if (all(vals == 1)) {
			# Keep sparse binary 0/1 indicators unscaled.
			scales[[k]] <- 1
		} else {
			# Rescale by maxAbs before squaring to prevent floating-point overflow.
			u <- vals / maxAbs
			meanU <- sum(u) / nRows
			nZero <- nRows - length(u)
			sumSqU <- sum((u - meanU)^2) + nZero * (meanU^2)
			sdVal <- maxAbs * sqrt(sumSqU / nRows)
			if (is.finite(sdVal) && sdVal > 0) {
				scales[[k]] <- sdVal
			} else {
				scales[[k]] <- maxAbs
			}
		}
	}
	if (anyNA(scales) || !all(is.finite(scales)) || !all(scales > 0)) {
		rlang::abort("Computed feature scales must be positive finite numeric values.")
	}
	data.frame(
		covariateId = uniqueIds,
		scale = scales,
		stringsAsFactors = FALSE
	)
}

#' Apply stored per-covariate scaling factors to sparse COO covariates
#'
#' @param covariates Sparse COO data frame with columns `rowId`, `covariateId`,
#'   and `covariateValue`.
#' @param featureScales Validated data frame with columns `covariateId` and
#'   `scale`.
#' @returns Scaled sparse COO data frame with finite non-zero values.
#' @keywords internal
#' @noRd
applyCyclopsFeatureScales <- function(covariates, featureScales) {
	validateCyclopsFeatureScales(featureScales = featureScales)
	if (!is.data.frame(covariates) ||
		!all(c("covariateId", "covariateValue") %in% names(covariates))) {
		rlang::abort("covariates must be a data.frame containing covariateId and covariateValue.")
	}
	covariateValues <- covariates$covariateValue
	validValues <- is.numeric(covariateValues) &&
		is.null(dim(covariateValues)) &&
		!is.object(covariateValues) &&
		length(covariateValues) == nrow(covariates) &&
		!anyNA(covariateValues) &&
		all(is.finite(covariateValues))
	if (!validValues) {
		rlang::abort("covariates$covariateValue must contain finite numeric values.")
	}
	if (nrow(covariates) == 0L || nrow(featureScales) == 0L) {
		rownames(covariates) <- NULL
		return(covariates)
	}
	positions <- match(x = covariates$covariateId, table = featureScales$covariateId)
	matched <- !is.na(positions)
	if (any(matched)) {
		matchedScales <- featureScales$scale[positions[matched]]
		needsDivision <- matchedScales != 1
		if (any(needsDivision)) {
			targetRows <- which(matched)[needsDivision]
			scaledValues <- covariates$covariateValue
			scaledValues[targetRows] <- scaledValues[targetRows] / matchedScales[needsDivision]
			if (anyNA(scaledValues) || !all(is.finite(scaledValues))) {
				rlang::abort(
					"Scaled covariates$covariateValue must contain finite numeric values."
				)
			}
			covariates$covariateValue <- scaledValues
			nonZero <- covariates$covariateValue != 0
			if (any(!nonZero)) {
				covariates <- covariates[nonZero, , drop = FALSE]
			}
		}
	}
	rownames(covariates) <- NULL
	covariates
}

CyclopsLinearMetaModel <- R6::R6Class(
	classname = "CyclopsLinearMetaModel",
	private = list(
		settings = NULL,
		cyclopsModel = NULL,
		featureSchema = NULL,
		fittedFeatures = NULL,
		featureScales = NULL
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
					featureScales <- computeCyclopsFeatureScales(
						covariates = covariates,
						populationRowCount = nrow(population),
						normalize = settings$normalize
					)
					scaledCovariates <- applyCyclopsFeatureScales(
						covariates = covariates,
						featureScales = featureScales
					)
					validateOutcomeModelOutputDirectory(outputDirectory = outputDirectory)
					outcomes <- data.frame(
						rowId = as.numeric(population$rowId),
						y = as.numeric(y),
						stringsAsFactors = FALSE
					)
					cyclopsData <- Cyclops::convertToCyclopsData(
						outcomes = outcomes,
						covariates = scaledCovariates,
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
						featureScales = featureScales,
						settings = settings
					)
					saveRDS(
						object = artifact,
						file = file.path(outputDirectory, "model.rds")
					)
					private$cyclopsModel <- fittedModel
					private$featureSchema <- fittedFeatures$schema
					private$fittedFeatures <- fittedFeatures
					private$featureScales <- featureScales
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
					covariates <- applyCyclopsFeatureScales(
						covariates = covariates,
						featureScales = private$featureScales
					)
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
				!is.null(private$fittedFeatures) &&
				!is.null(private$featureScales)
		},
		getSettings = function() {
			private$settings
		},
		getFeatureScales = function() {
			validateFittedState(isFitted = self$isFitted())
			private$featureScales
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
