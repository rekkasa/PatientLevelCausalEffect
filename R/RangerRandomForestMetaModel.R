getRangerPopulationRowCount <- function(population) {
	if (!is.data.frame(population)) {
		return(0L)
	}
	nrow(population)
}

#' Format numeric covariate IDs as canonical non-scientific column names
#'
#' @param covariateIds Numeric vector of covariate IDs.
#' @returns Character vector formatted without scientific notation.
#' @keywords internal
#' @noRd
formatRangerCovariateNames <- function(covariateIds) {
	sprintf("%.0f", as.numeric(covariateIds))
}

fitRangerForest <- function(args) {
	do.call(what = ranger::ranger, args = args)
}

predictRangerForest <- function(args) {
	do.call(what = stats::predict, args = args)
}

#' Check that optional dependency `ranger` is installed
#'
#' @returns Invisibly returns `NULL` when `ranger (>= 0.16.0)` is available;
#'   otherwise aborts via [rlang::check_installed()].
#' @keywords internal
#' @noRd
checkRangerInstalled <- function() {
	rlang::check_installed(pkg = "ranger", version = "0.16.0")
	invisible(NULL)
}

#' Expand tunable random-forest settings into a Cartesian candidate grid
#'
#' @param settings A validated `RandomForestMetaModelSettings` object.
#' @returns A data frame with the seven tunable hyperparameter columns and
#'   `rownames = NULL`. `NULL` optional fields are represented with typed `NA`
#'   values (`NA_integer_` or `NA_real_`).
#' @keywords internal
#' @noRd
expandRandomForestGrid <- function(settings) {
	mtryValues <- if (is.null(settings$numberOfVariablesToTry)) {
		NA_integer_
	} else {
		as.integer(settings$numberOfVariablesToTry)
	}
	maxDepthValues <- if (is.null(settings$maximumDepth)) {
		NA_integer_
	} else {
		as.integer(settings$maximumDepth)
	}
	sampleFractionValues <- if (is.null(settings$sampleFraction)) {
		NA_real_
	} else {
		as.numeric(settings$sampleFraction)
	}
	grid <- expand.grid(
		numberOfTrees = as.integer(settings$numberOfTrees),
		numberOfVariablesToTry = mtryValues,
		minimumNodeSize = as.integer(settings$minimumNodeSize),
		minimumTerminalNodeSize = as.integer(settings$minimumTerminalNodeSize),
		maximumDepth = maxDepthValues,
		sampleFraction = sampleFractionValues,
		regularizationFactor = as.numeric(settings$regularizationFactor),
		KEEP.OUT.ATTRS = FALSE,
		stringsAsFactors = FALSE
	)
	rownames(grid) <- NULL
	grid
}

#' Resolve covariate-ID based random-forest settings against fitted columns
#'
#' @param settings A validated `RandomForestMetaModelSettings` object.
#' @param fittedIds Ordered numeric fitted covariate IDs.
#' @param columnNames Character vector of column names matching `fittedIds`.
#' @returns A list containing `splitSelectWeights`, `alwaysSplitVariables`, and
#'   `alwaysSplitPositions`.
#' @keywords internal
#' @noRd
resolveRangerCovariateParameters <- function(settings, fittedIds, columnNames) {
	if (length(columnNames) != length(fittedIds) || anyDuplicated(columnNames)) {
		rlang::abort(
			"columnNames must be unique and match the length of fittedIds."
		)
	}
	splitSelectWeights <- NULL
	if (!is.null(settings$splitSelectionWeights)) {
		weightIds <- as.numeric(names(settings$splitSelectionWeights))
		positions <- match(x = weightIds, table = fittedIds)
		if (anyNA(positions)) {
			missingIds <- weightIds[is.na(positions)]
			rlang::abort(paste0(
				"splitSelectionWeights references unknown covariateId(s): ",
				paste(missingIds, collapse = ", "),
				"."
			))
		}
		splitSelectWeights <- rep.int(x = 1, times = length(fittedIds))
		splitSelectWeights[positions] <- as.numeric(settings$splitSelectionWeights)
	}

	alwaysSplitVariables <- NULL
	alwaysSplitPositions <- integer(0L)
	if (!is.null(settings$alwaysSplitCovariateIds)) {
		alwaysIds <- as.numeric(settings$alwaysSplitCovariateIds)
		positions <- match(x = alwaysIds, table = fittedIds)
		if (anyNA(positions)) {
			missingIds <- alwaysIds[is.na(positions)]
			rlang::abort(paste0(
				"alwaysSplitCovariateIds references unknown covariateId(s): ",
				paste(missingIds, collapse = ", "),
				"."
			))
		}
		alwaysSplitPositions <- as.integer(positions)
		alwaysSplitVariables <- columnNames[alwaysSplitPositions]
	}

	list(
		splitSelectWeights = splitSelectWeights,
		alwaysSplitVariables = alwaysSplitVariables,
		alwaysSplitPositions = alwaysSplitPositions
	)
}

#' Validate feature-count, `mtry`, always-split, and split-weight bounds
#'
#' @param grid Candidate grid data frame from `expandRandomForestGrid()`.
#' @param columnCount Integer count of fitted covariate columns.
#' @param splitSelectWeights Full-length numeric split-select weight vector or
#'   `NULL`.
#' @param alwaysSplitPositions Integer column positions always considered for
#'   splitting.
#' @returns Invisibly returns `TRUE` when all candidates are feasible.
#' @keywords internal
#' @noRd
validateRangerFeatureBounds <- function(
	grid,
	columnCount,
	splitSelectWeights = NULL,
	alwaysSplitPositions = integer(0L)
) {
	if (!is.numeric(columnCount) || length(columnCount) != 1L ||
		is.na(columnCount) || columnCount < 1L) {
		rlang::abort(
			"Random forest meta-model requires at least one covariate column."
		)
	}
	columnCount <- as.integer(columnCount)
	alwaysSplitCount <- length(alwaysSplitPositions)
	nonAlwaysPositions <- if (alwaysSplitCount == 0L) {
		seq_len(columnCount)
	} else {
		setdiff(x = seq_len(columnCount), y = alwaysSplitPositions)
	}
	positiveWeightCount <- if (is.null(splitSelectWeights)) {
		length(nonAlwaysPositions)
	} else {
		sum(splitSelectWeights[nonAlwaysPositions] > 0)
	}
	defaultMtry <- max(1L, as.integer(floor(sqrt(columnCount))))

	for (i in seq_len(nrow(grid))) {
		candidateMtry <- grid$numberOfVariablesToTry[[i]]
		isExplicitMtry <- !is.na(candidateMtry)
		effectiveMtry <- if (isExplicitMtry) {
			as.integer(candidateMtry)
		} else {
			defaultMtry
		}
		if (isExplicitMtry && effectiveMtry > columnCount) {
			rlang::abort(paste0(
				"numberOfVariablesToTry (",
				effectiveMtry,
				") cannot exceed the number of fitted covariates (",
				columnCount,
				")."
			))
		}
		if (effectiveMtry + alwaysSplitCount > columnCount) {
			rlang::abort(paste0(
				"numberOfVariablesToTry (",
				effectiveMtry,
				") plus alwaysSplitCovariateIds count (",
				alwaysSplitCount,
				") cannot exceed the number of fitted covariates (",
				columnCount,
				")."
			))
		}
		if (!is.null(splitSelectWeights) && effectiveMtry > positiveWeightCount) {
			rlang::abort(paste0(
				"Too many zero splitSelectionWeights: need at least ",
				effectiveMtry,
				" non-always-split covariates with strictly positive weight, but found ",
				positiveWeightCount,
				"."
			))
		}
	}
	invisible(TRUE)
}

#' Build named arguments for `ranger::ranger()`
#'
#' @param x Sparse `Matrix::dgCMatrix` predictor matrix.
#' @param y Numeric continuous response vector.
#' @param settings A validated `RandomForestMetaModelSettings` object.
#' @param candidate Single-row data frame from `expandRandomForestGrid()`.
#' @param splitSelectWeights Full-length numeric weight vector or `NULL`.
#' @param alwaysSplitVariables Character vector of column names or `NULL`.
#' @param overrideImportanceNone Logical; when `TRUE`, disables importance,
#'   scaled permutation importance, and local importance during grid search.
#' @returns Named argument list suitable for `do.call(ranger::ranger, args)`.
#' @keywords internal
#' @noRd
buildRangerFitArguments <- function(
	x,
	y,
	settings,
	candidate,
	splitSelectWeights = NULL,
	alwaysSplitVariables = NULL,
	overrideImportanceNone = FALSE
) {
	importanceMap <- c(
		none = "none",
		impurity = "impurity",
		impurityCorrected = "impurity_corrected",
		permutation = "permutation"
	)
	splitRuleMap <- c(
		variance = "variance",
		extraTrees = "extratrees",
		maxStat = "maxstat"
	)
	if (isTRUE(overrideImportanceNone)) {
		importanceValue <- "none"
		scalePermutationValue <- FALSE
		localImportanceValue <- FALSE
	} else {
		importanceValue <- unname(importanceMap[[settings$importance]])
		scalePermutationValue <- isTRUE(settings$scalePermutationImportance)
		localImportanceValue <- isTRUE(settings$calculateLocalImportance)
	}

	args <- list(
		x = x,
		y = as.numeric(y),
		num.trees = as.integer(candidate$numberOfTrees[[1L]]),
		importance = importanceValue,
		write.forest = TRUE,
		min.node.size = as.integer(candidate$minimumNodeSize[[1L]]),
		min.bucket = as.integer(candidate$minimumTerminalNodeSize[[1L]]),
		replace = isTRUE(settings$sampleWithReplacement),
		splitrule = unname(splitRuleMap[[settings$splitRule]]),
		num.random.splits = as.integer(settings$numberOfRandomSplits),
		alpha = as.numeric(settings$maximumStatisticAlpha),
		minprop = as.numeric(settings$minimumStatisticProportion),
		scale.permutation.importance = scalePermutationValue,
		local.importance = localImportanceValue,
		regularization.factor = as.numeric(candidate$regularizationFactor[[1L]]),
		regularization.usedepth = isTRUE(settings$regularizationUsesDepth),
		oob.error = isTRUE(settings$calculateOutOfBagError),
		classification = FALSE,
		verbose = FALSE,
		seed = as.integer(settings$seed)
	)
	if (!is.na(candidate$numberOfVariablesToTry[[1L]])) {
		args$mtry <- as.integer(candidate$numberOfVariablesToTry[[1L]])
	}
	if (!is.na(candidate$maximumDepth[[1L]]) &&
		as.integer(candidate$maximumDepth[[1L]]) != 0L) {
		args$max.depth <- as.integer(candidate$maximumDepth[[1L]])
	}
	if (!is.na(candidate$sampleFraction[[1L]])) {
		args$sample.fraction <- as.numeric(candidate$sampleFraction[[1L]])
	}
	if (!is.null(splitSelectWeights)) {
		args$split.select.weights <- splitSelectWeights
	}
	if (!is.null(alwaysSplitVariables)) {
		args$always.split.variables <- alwaysSplitVariables
	}
	if (!is.null(settings$numberOfThreads)) {
		args$num.threads <- as.integer(settings$numberOfThreads)
	}
	args
}

#' Validate that a fitted object is a regression `ranger` forest
#'
#' @param fittedModel Object returned by `ranger::ranger()`.
#' @returns Invisibly returns `fittedModel`.
#' @keywords internal
#' @noRd
validateFittedRangerModel <- function(fittedModel) {
	if (!inherits(x = fittedModel, what = "ranger") ||
		!identical(x = fittedModel$treetype, y = "Regression") ||
		is.null(fittedModel$forest)) {
		rlang::abort(
			"ranger fitting did not return a regression forest with a stored forest object."
		)
	}
	invisible(fittedModel)
}

#' Extract out-of-bag MSE from a fitted regression `ranger` model
#'
#' @param fittedModel Object returned by `ranger::ranger()`.
#' @param requireFinite Logical scalar; when `TRUE`, aborts if `prediction.error`
#'   is missing or non-finite.
#' @returns Numeric scalar OOB MSE, or `NA_real_` when `!requireFinite` and OOB
#'   error is unavailable.
#' @keywords internal
#' @noRd
extractRangerOobMse <- function(fittedModel, requireFinite) {
	oobError <- fittedModel$prediction.error
	isValidFinite <- is.numeric(oobError) &&
		is.null(dim(oobError)) &&
		!is.object(oobError) &&
		length(oobError) == 1L &&
		!is.na(oobError) &&
		is.finite(oobError)
	if (isValidFinite) {
		return(unname(as.numeric(oobError)))
	}
	if (isTRUE(requireFinite)) {
		rlang::abort(
			"ranger candidate fit did not produce a finite out-of-bag prediction.error."
		)
	}
	NA_real_
}

RangerRandomForestMetaModel <- R6::R6Class(
	classname = "RangerRandomForestMetaModel",
	private = list(
		settings = NULL,
		rangerModel = NULL,
		featureSchema = NULL,
		fittedFeatures = NULL,
		fittedColumnNames = NULL,
		tuningResults = NULL
	),
	public = list(
		initialize = function(metaModelSettings) {
			validateMetaModelSettings(
				settings = metaModelSettings,
				argumentName = "metaModelSettings"
			)
			if (!inherits(x = metaModelSettings, what = "RandomForestMetaModelSettings")) {
				rlang::abort(
					"metaModelSettings must inherit from RandomForestMetaModelSettings."
				)
			}
			private$settings <- metaModelSettings
		},
		fit = function(data, population, outputDirectory, response) {
			logOutcomeModelEvent(
				level = "info",
				event = "outcome_model.fit.started",
				fields = list(row_count = getRangerPopulationRowCount(population))
			)
			startTime <- proc.time()[["elapsed"]]
			tryCatch(
				expr = {
					checkRangerInstalled()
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
					sparseData <- toSparseMatrix(data = data, population = population)
					x <- sparseData$dataMatrix
					fittedIds <- fittedFeatures$schema$covariateIds
					if (ncol(x) < 1L || length(fittedIds) < 1L) {
						rlang::abort(
							"Random forest meta-model requires at least one covariate column."
						)
					}
					columnNames <- formatRangerCovariateNames(covariateIds = fittedIds)
					if (anyDuplicated(columnNames)) {
						rlang::abort(
							"Fitted covariate IDs produce duplicate character column names."
						)
					}
					colnames(x) <- columnNames
					settings <- private$settings
					covariateParams <- resolveRangerCovariateParameters(
						settings = settings,
						fittedIds = fittedIds,
						columnNames = columnNames
					)
					grid <- expandRandomForestGrid(settings = settings)
					validateRangerFeatureBounds(
						grid = grid,
						columnCount = ncol(x),
						splitSelectWeights = covariateParams$splitSelectWeights,
						alwaysSplitPositions = covariateParams$alwaysSplitPositions
					)
					validateOutcomeModelOutputDirectory(outputDirectory = outputDirectory)

					nCandidates <- nrow(grid)
					isTuning <- nCandidates > 1L
					needsImportanceRefit <- isTuning &&
						!identical(x = settings$importance, y = "none")
					oobMses <- rep.int(x = NA_real_, times = nCandidates)
					bestIndex <- 1L
					bestOobMse <- Inf
					bestModel <- NULL

					for (i in seq_len(nCandidates)) {
						candidate <- grid[i, , drop = FALSE]
						args <- buildRangerFitArguments(
							x = x,
							y = y,
							settings = settings,
							candidate = candidate,
							splitSelectWeights = covariateParams$splitSelectWeights,
							alwaysSplitVariables = covariateParams$alwaysSplitVariables,
							overrideImportanceNone = needsImportanceRefit
						)
						candidateModel <- fitRangerForest(args = args)
						validateFittedRangerModel(fittedModel = candidateModel)
						candidateOobMse <- extractRangerOobMse(
							fittedModel = candidateModel,
							requireFinite = isTuning
						)
						oobMses[[i]] <- candidateOobMse
						if (!isTuning) {
							bestIndex <- 1L
							bestOobMse <- candidateOobMse
							bestModel <- candidateModel
						} else if (candidateOobMse < bestOobMse) {
							bestIndex <- i
							bestOobMse <- candidateOobMse
							if (!needsImportanceRefit) {
								bestModel <- candidateModel
							}
						}
					}

					if (needsImportanceRefit) {
						winningCandidate <- grid[bestIndex, , drop = FALSE]
						refitArgs <- buildRangerFitArguments(
							x = x,
							y = y,
							settings = settings,
							candidate = winningCandidate,
							splitSelectWeights = covariateParams$splitSelectWeights,
							alwaysSplitVariables = covariateParams$alwaysSplitVariables,
							overrideImportanceNone = FALSE
						)
						bestModel <- fitRangerForest(args = refitArgs)
						validateFittedRangerModel(fittedModel = bestModel)
					}

					selected <- rep.int(x = FALSE, times = nCandidates)
					selected[[bestIndex]] <- TRUE
					gridResult <- grid
					gridResult$oobMse <- oobMses
					gridResult$selected <- selected
					selectedConfig <- grid[bestIndex, , drop = FALSE]
					rownames(selectedConfig) <- NULL
					tuningResults <- list(
						grid = gridResult,
						selectedIndex = as.integer(bestIndex),
						selectedConfig = selectedConfig,
						bestOobMse = as.numeric(bestOobMse)
					)
					artifact <- list(
						model = bestModel,
						outcomeType = "continuous",
						featureSchema = fittedFeatures$schema,
						settings = settings,
						tuningResults = tuningResults
					)
					saveRDS(
						object = artifact,
						file = file.path(outputDirectory, "model.rds")
					)
					private$rangerModel <- bestModel
					private$featureSchema <- fittedFeatures$schema
					private$fittedFeatures <- fittedFeatures
					private$fittedColumnNames <- columnNames
					private$tuningResults <- tuningResults
					logOutcomeModelEvent(
						level = "info",
						event = "outcome_model.fit.completed",
						fields = list(
							row_count = nrow(population),
							elapsed_seconds = proc.time()[["elapsed"]] - startTime
						)
					)
					bestModel
				},
				error = function(error) {
					logOutcomeModelEvent(
						level = "error",
						event = "outcome_model.fit.failed",
						fields = list(row_count = getRangerPopulationRowCount(population))
					)
					stop(error)
				}
			)
		},
		predict = function(data, population) {
			logOutcomeModelEvent(
				level = "info",
				event = "outcome_model.predict.started",
				fields = list(row_count = getRangerPopulationRowCount(population))
			)
			startTime <- proc.time()[["elapsed"]]
			tryCatch(
				expr = {
					validateFittedState(isFitted = self$isFitted())
					checkRangerInstalled()
					validatePlceData(data = data, purpose = "prediction")
					validateOutcomeModelPredictionPopulation(
						data = data,
						population = population
					)
					predictionFeatures <- captureOutcomeFeatures(
						covariateRef = data$covariateRef,
						analysisRef = data$analysisRef
					)
					alignment <- getPredictionFeatureAlignment(
						fittedFeatures = private$fittedFeatures,
						predictionFeatures = predictionFeatures
					)
					sparseData <- toSparseMatrix(data = data, population = population)
					alignedMatrix <- alignSparsePredictionMatrix(
						dataMatrix = sparseData$dataMatrix,
						fittedIds = private$featureSchema$covariateIds,
						alignment = alignment
					)
					colnames(alignedMatrix) <- private$fittedColumnNames
					predictArgs <- list(
						object = private$rangerModel,
						data = alignedMatrix,
						verbose = FALSE
					)
					if (!is.null(private$settings$numberOfThreads)) {
						predictArgs$num.threads <- as.integer(private$settings$numberOfThreads)
					}
					predictionObject <- predictRangerForest(args = predictArgs)
					if (!is.list(predictionObject) || !"predictions" %in% names(predictionObject)) {
						rlang::abort(
							"ranger predict() did not return a valid prediction object with a numeric prediction vector."
						)
					}
					rawPredictions <- predictionObject$predictions
					if (!is.numeric(rawPredictions) || !is.null(dim(rawPredictions))) {
						rlang::abort(
							"ranger predict() did not return a numeric prediction vector."
						)
					}
					predictions <- unname(as.numeric(rawPredictions))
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
						fields = list(row_count = getRangerPopulationRowCount(population))
					)
					stop(error)
				}
			)
		},
		isFitted = function() {
			!is.null(private$rangerModel) &&
				!is.null(private$featureSchema) &&
				!is.null(private$fittedFeatures) &&
				!is.null(private$fittedColumnNames) &&
				!is.null(private$tuningResults)
		},
		getSettings = function() {
			private$settings
		},
		getTuningResults = function() {
			validateFittedState(isFitted = self$isFitted())
			private$tuningResults
		}
	)
)

#' Create a ranger random-forest meta-model adapter
#'
#' @param metaModelSettings A `RandomForestMetaModelSettings` object.
#' @returns An unfitted `RangerRandomForestMetaModel` R6 instance.
#' @keywords internal
#' @noRd
createRandomForestMetaModel <- function(metaModelSettings) {
	RangerRandomForestMetaModel$new(metaModelSettings = metaModelSettings)
}
