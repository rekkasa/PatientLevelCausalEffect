#' Internal sparse binomial and Gaussian outcome-model adapter
#'
#' @description Accepts learner-prepared covariates without deriving outcomes or
#'   selecting treatment arms. Continuous responses are explicitly keyed by rowId.
#' @keywords internal
#' @importFrom glmnet glmnet cv.glmnet
#' @param outcomeModelSettings A `GlmnetOutcomeModelSettings` specification.
#' @param data Open learner-prepared `PlceData`.
#' @param population Ordered data frame containing unique rowId values. Binary
#'   fitting additionally requires the derived training-population columns.
#' @param outputDirectory New or empty directory receiving model.rds.
#' @param response Continuous response data frame with exactly rowId and value.
GlmnetOutcomeModel <- R6::R6Class(
	classname = "GlmnetOutcomeModel",
	private = list(
		settings = NULL,
		glmnetModel = NULL,
		featureSchema = NULL,
		fittedFeatures = NULL,
		selectedLambda = NULL
	),
	public = list(
		#' @description Create an unfitted adapter with validated settings.
		initialize = function(outcomeModelSettings) {
			validateOutcomeModelSettings(settings = outcomeModelSettings)
			if (!inherits(x = outcomeModelSettings, what = "GlmnetOutcomeModelSettings")) {
				rlang::abort("outcomeModelSettings must inherit from GlmnetOutcomeModelSettings.")
			}
			private$settings <- outcomeModelSettings
		},
		#' @description Fit and save a model, returning the raw glmnet fit.
		fit = function(data, population, outputDirectory, response = NULL) {
			rowCount <- if (is.data.frame(population)) {
				nrow(population)
			} else {
				0L
			}
			startTime <- proc.time()[["elapsed"]]
			logOutcomeModelEvent(
				level = "info", event = "outcome_model.fit.started",
				fields = list(row_count = rowCount)
			)
			tryCatch(
				expr = {
					validatePlceData(data = data, purpose = "prediction")
					validateOutcomeModelPredictionPopulation(data = data, population = population)
					settings <- private$settings
					if (identical(settings$outcomeType, "binary")) {
						if (!is.null(response)) {
							rlang::abort("response must be NULL for binary models; use outcomeCount.")
						}
						validateTrainingPopulation(
							trainingPopulation = population, requireBothTreatmentArms = FALSE
						)
						y <- as.numeric(population$outcomeCount)
						family <- "binomial"
					} else {
						y <- validateContinuousModelResponse(response = response, population = population)
						family <- "gaussian"
					}
					sparseData <- toSparseMatrix(data = data, population = population)
					x <- sparseData$dataMatrix
					if (ncol(x) < 2L) {
						rlang::abort("glmnet requires at least two covariate columns.")
					}
					fittedFeatures <- captureOutcomeFeatures(
						covariateRef = sparseData$covariateRef,
						analysisRef = data$analysisRef
					)
					featureSchema <- fittedFeatures$schema
					colnames(x) <- as.character(featureSchema$covariateIds)
					selectedLambda <- settings$lambda
					foldid <- NULL
					if (is.null(selectedLambda)) {
						foldid <- createGlmnetFolds(y = y, settings = settings)
					}
					validateOutcomeModelOutputDirectory(outputDirectory = outputDirectory)
					if (is.null(selectedLambda)) {
						fittedModel <- glmnet::cv.glmnet(
							x = x, y = y, family = family, alpha = settings$alpha,
							foldid = foldid, nfolds = settings$nfolds,
							type.measure = "deviance", standardize = TRUE
						)
						selectedLambda <- fittedModel$lambda.1se
					} else {
						fittedModel <- glmnet::glmnet(
							x = x, y = y, family = family, alpha = settings$alpha,
							lambda = selectedLambda, standardize = TRUE
						)
					}
					if (!inherits(x = fittedModel, what = c("glmnet", "cv.glmnet")) ||
						length(selectedLambda) != 1L || !is.numeric(selectedLambda) ||
						!is.finite(selectedLambda) || selectedLambda <= 0) {
						rlang::abort("glmnet fitting did not return a valid model and selected lambda.")
					}
					saveRDS(
						object = list(
							model = fittedModel, selectedLambda = selectedLambda,
							outcomeType = settings$outcomeType, featureSchema = featureSchema,
							settings = settings
						),
						file = file.path(outputDirectory, "model.rds")
					)
					private$glmnetModel <- fittedModel
					private$featureSchema <- featureSchema
					private$fittedFeatures <- fittedFeatures
					private$selectedLambda <- selectedLambda
					logOutcomeModelEvent(
						level = "info", event = "outcome_model.fit.completed",
						fields = list(
							row_count = rowCount,
							elapsed_seconds = proc.time()[["elapsed"]] - startTime
						)
					)
					fittedModel
				},
				error = function(error) {
					logOutcomeModelEvent(
						level = "error", event = "outcome_model.fit.failed",
						fields = list(row_count = rowCount)
					)
					stop(error)
				}
			)
		},
		#' @description Return ordered probabilities or continuous conditional means.
		predict = function(data, population) {
			rowCount <- if (is.data.frame(population)) {
					nrow(population)
			} else {
					0L
			}
			startTime <- proc.time()[["elapsed"]]
			logOutcomeModelEvent(
				level = "info", event = "outcome_model.predict.started",
				fields = list(row_count = rowCount)
			)
			tryCatch(
				expr = {
					validateFittedState(isFitted = self$isFitted())
					validatePlceData(data = data, purpose = "prediction")
					validateOutcomeModelPredictionPopulation(data = data, population = population)
					sparseData <- toSparseMatrix(data = data, population = population)
					predictionFeatures <- captureOutcomeFeatures(
						covariateRef = sparseData$covariateRef,
						analysisRef = data$analysisRef
					)
					alignment <- getPredictionFeatureAlignment(
						fittedFeatures = private$fittedFeatures,
						predictionFeatures = predictionFeatures
					)
					x <- alignSparsePredictionMatrix(
						dataMatrix = sparseData$dataMatrix,
						fittedIds = private$fittedFeatures$schema$covariateIds,
						alignment = alignment
					)
					predictions <- stats::predict(
						object = private$glmnetModel, newx = x,
						s = private$selectedLambda, type = "response"
					)
					if (!is.numeric(predictions) || !identical(dim(predictions), c(nrow(x), 1L))) {
						rlang::abort("glmnet predictions must be a numeric matrix with one column.")
					}
					predictions <- as.numeric(predictions)
					validateOutcomeModelPredictions(
						predictions = predictions, rowIds = population$rowId,
						outcomeType = private$settings$outcomeType
					)
					logOutcomeModelEvent(
						level = "info", event = "outcome_model.predict.completed",
						fields = list(
							row_count = rowCount,
							elapsed_seconds = proc.time()[["elapsed"]] - startTime
						)
					)
					predictions
				},
				error = function(error) {
					logOutcomeModelEvent(
						level = "error", event = "outcome_model.predict.failed",
						fields = list(row_count = rowCount)
					)
					stop(error)
				}
			)
		},
		#' @description Report whether a complete successful fit is retained.
		isFitted = function() {
			!is.null(private$glmnetModel) && !is.null(private$featureSchema) &&
				!is.null(private$fittedFeatures) && !is.null(private$selectedLambda)
		},
		#' @description Return the configured model specification.
		getSettings = function() {
			private$settings
		}
	)
)

createGlmnetFolds <- function(y, settings) {
	groups <- if (identical(settings$outcomeType, "binary")) {
		y
	} else {
		rep.int(1L, length(y))
	}
	if (any(table(groups) < settings$nfolds)) {
		rlang::abort("Insufficient rows for nfolds; lower nfolds or supply an explicit lambda.")
	}
	withr::with_seed(
		seed = settings$seed,
		code = {
			foldid <- integer(length(y))
			for (group in unique(groups)) {
				positions <- which(groups == group)
				foldid[positions] <- sample(rep_len(seq_len(settings$nfolds), length(positions)))
			}
			foldid
		}
	)
}
