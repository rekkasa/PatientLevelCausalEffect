MetaLearner <- R6::R6Class(
	classname = "MetaLearner",
	private = list(settings = NULL),
	public = list(
		initialize = function(cateSettings) {
			private$settings <- cateSettings
		},
		getSettings = function() {
			private$settings
		},
		isFitted = function() {
			FALSE
		}
	)
)

SLearner <- R6::R6Class(
	classname = "SLearner",
	inherit = MetaLearner,
	private = list(
		outcomeModel = NULL,
		fittedModel = NULL
	),
	public = list(
		fit = function(data, outputDirectory) {
			preparedData <- NULL
			startTime <- proc.time()[["elapsed"]]
			logSLearnerEvent(
				level = "info",
				event = "s_learner.fit.started",
				fields = list(learner_type = "S")
			)
			on.exit(
				if (!is.null(preparedData)) {
					closeLocalStore(covariateData = preparedData)
				},
				add = TRUE
			)
			tryCatch(
				expr = {
					settings <- self$getSettings()
					validateLearnerSettings(cateSettings = settings)
					validateCateData(
						data = data,
						purpose = "training",
						outcomeId = settings$outcomeId
					)
					validateOutcomeModelOutputDirectory(outputDirectory = outputDirectory)
					if (!is.null(settings$interactionCovariateIds)) {
						warning(
							"Treatment-covariate interactions are not yet supported and will be ignored.",
							call. = FALSE
						)
					}
					trainingPopulation <- deriveTrainingPopulation(
						data = data,
						outcomeId = settings$outcomeId
					)
					preparedData <- addTreatmentAsCovariate(data = data)
					outcomeModel <- createOutcomeModel(
						outcomeModelSettings = settings$outcomeModelSettings
					)
					fittedModel <- outcomeModel$fit(
						data = preparedData,
						population = trainingPopulation,
						outputDirectory = outputDirectory
					)
					private$outcomeModel <- outcomeModel
					private$fittedModel <- fittedModel
					logSLearnerEvent(
						level = "info",
						event = "s_learner.fit.completed",
						fields = list(
							learner_type = "S",
							outcome_id = settings$outcomeId,
							row_count = nrow(trainingPopulation),
							elapsed_seconds = proc.time()[["elapsed"]] - startTime
						)
					)
					invisible(self)
				},
				error = function(error) {
					logSLearnerEvent(
						level = "error",
						event = "s_learner.fit.failed",
						fields = list(learner_type = "S")
					)
					stop(error)
				}
			)
		},
		predict = function(data, population) {
			preparedData <- NULL
			comparatorData <- NULL
			targetData <- NULL
			startTime <- proc.time()[["elapsed"]]
			logSLearnerEvent(
				level = "info",
				event = "s_learner.predict.started",
				fields = list(learner_type = "S")
			)
			on.exit(
				if (!is.null(preparedData)) {
					closeLocalStore(covariateData = preparedData)
				},
				add = TRUE
			)
			on.exit(
				if (!is.null(comparatorData)) {
					closeLocalStore(covariateData = comparatorData)
				},
				add = TRUE
			)
			on.exit(
				if (!is.null(targetData)) {
					closeLocalStore(covariateData = targetData)
				},
				add = TRUE
			)
			tryCatch(
				expr = {
					validateFittedState(isFitted = self$isFitted())
					validateCateData(data = data, purpose = "prediction")
					validateOutcomeModelPredictionPopulation(
						data = data,
						population = population
					)
					preparedData <- addTreatmentAsCovariate(data = data)
					comparatorData <- setTreatment(
						data = preparedData,
						setTo = 0L
					)
					targetData <- setTreatment(
						data = preparedData,
						setTo = 1L
					)
					mu0 <- private$outcomeModel$predict(
						data = comparatorData,
						population = population
					)
					mu1 <- private$outcomeModel$predict(
						data = targetData,
						population = population
					)
					validateProbabilities(
						rowIds = population$rowId,
						mu0 = mu0,
						mu1 = mu1
					)
					cate <- mu0 - mu1
					if (anyNA(cate) || !all(is.finite(cate)) ||
						any(cate < -1 | cate > 1)) {
						rlang::abort("cate must contain finite values in [-1, 1].")
					}
					result <- data.frame(
						rowId = population$rowId,
						mu0 = mu0,
						mu1 = mu1,
						cate = cate,
						stringsAsFactors = FALSE
					)
					logSLearnerEvent(
						level = "info",
						event = "s_learner.predict.completed",
						fields = list(
							learner_type = "S",
							row_count = nrow(result),
							elapsed_seconds = proc.time()[["elapsed"]] - startTime
						)
					)
					result
				},
				error = function(error) {
					logSLearnerEvent(
						level = "error",
						event = "s_learner.predict.failed",
						fields = list(learner_type = "S")
					)
					stop(error)
				}
			)
		},
		getModel = function() {
			validateFittedState(isFitted = self$isFitted())
			private$fittedModel
		},
		isFitted = function() {
			!is.null(private$outcomeModel) && !is.null(private$fittedModel)
		}
	)
)

TLearner <- R6::R6Class(
	classname = "TLearner",
	inherit = MetaLearner,
	private = list(
		targetOutcomeModel = NULL,
		comparatorOutcomeModel = NULL,
		targetFittedModel = NULL,
		comparatorFittedModel = NULL
	),
	public = list(
		fit = function(data, outputDirectory) {
			startTime <- proc.time()[["elapsed"]]
			logSLearnerEvent(
				level = "info",
				event = "t_learner.fit.started",
				fields = list(learner_type = "T")
			)
			tryCatch(
				expr = {
					settings <- self$getSettings()
					validateLearnerSettings(cateSettings = settings)
					validateCateData(
						data = data,
						purpose = "training",
						outcomeId = settings$outcomeId
					)
					validateNoTreatmentCovariate(data = data)
					validateOutcomeModelOutputDirectory(outputDirectory = outputDirectory)
					trainingPopulation <- deriveTrainingPopulation(
						data = data,
						outcomeId = settings$outcomeId
					)
					validateTreatmentArmOutcomes(
						trainingPopulation = trainingPopulation
					)
					targetPopulation <- trainingPopulation[
						trainingPopulation$treatment == 1L,
						,
						drop = FALSE
					]
					comparatorPopulation <- trainingPopulation[
						trainingPopulation$treatment == 0L,
						,
						drop = FALSE
					]
					targetOutcomeModel <- createOutcomeModel(
						outcomeModelSettings = settings$targetOutcomeModelSettings
					)
					comparatorOutcomeModel <- createOutcomeModel(
						outcomeModelSettings = settings$comparatorOutcomeModelSettings
					)
					targetFittedModel <- targetOutcomeModel$fit(
						data = data,
						population = targetPopulation,
						outputDirectory = file.path(outputDirectory, "target")
					)
					comparatorFittedModel <- comparatorOutcomeModel$fit(
						data = data,
						population = comparatorPopulation,
						outputDirectory = file.path(outputDirectory, "comparator")
					)
					private$targetOutcomeModel <- targetOutcomeModel
					private$comparatorOutcomeModel <- comparatorOutcomeModel
					private$targetFittedModel <- targetFittedModel
					private$comparatorFittedModel <- comparatorFittedModel
					logSLearnerEvent(
						level = "info",
						event = "t_learner.fit.completed",
						fields = list(
							learner_type = "T",
							outcome_id = settings$outcomeId,
							row_count = nrow(trainingPopulation),
							elapsed_seconds = proc.time()[["elapsed"]] - startTime
						)
					)
					invisible(self)
				},
				error = function(error) {
					logSLearnerEvent(
						level = "error",
						event = "t_learner.fit.failed",
						fields = list(learner_type = "T")
					)
					stop(error)
				}
			)
		},
		predict = function(data, population) {
			startTime <- proc.time()[["elapsed"]]
			logSLearnerEvent(
				level = "info",
				event = "t_learner.predict.started",
				fields = list(learner_type = "T")
			)
			tryCatch(
				expr = {
					validateFittedState(isFitted = self$isFitted())
					validateCateData(data = data, purpose = "prediction")
					validateOutcomeModelPredictionPopulation(
						data = data,
						population = population
					)
					mu0 <- private$comparatorOutcomeModel$predict(
						data = data,
						population = population
					)
					mu1 <- private$targetOutcomeModel$predict(
						data = data,
						population = population
					)
					validateProbabilities(
						rowIds = population$rowId,
						mu0 = mu0,
						mu1 = mu1
					)
					cate <- mu0 - mu1
					if (anyNA(cate) || !all(is.finite(cate)) ||
						any(cate < -1 | cate > 1)) {
						rlang::abort("cate must contain finite values in [-1, 1].")
					}
					result <- data.frame(
						rowId = population$rowId,
						mu0 = mu0,
						mu1 = mu1,
						cate = cate,
						stringsAsFactors = FALSE
					)
					logSLearnerEvent(
						level = "info",
						event = "t_learner.predict.completed",
						fields = list(
							learner_type = "T",
							row_count = nrow(result),
							elapsed_seconds = proc.time()[["elapsed"]] - startTime
						)
					)
					result
				},
				error = function(error) {
					logSLearnerEvent(
						level = "error",
						event = "t_learner.predict.failed",
						fields = list(learner_type = "T")
					)
					stop(error)
				}
			)
		},
		getModel = function() {
			validateFittedState(isFitted = self$isFitted())
			list(
				target = private$targetFittedModel,
				comparator = private$comparatorFittedModel
			)
		},
		isFitted = function() {
			!is.null(private$targetOutcomeModel) &&
				!is.null(private$comparatorOutcomeModel) &&
				!is.null(private$targetFittedModel) &&
				!is.null(private$comparatorFittedModel)
		}
	)
)

validateLearnerSettings <- function(cateSettings) {
	isS <- inherits(x = cateSettings, what = "SLearnerSettings")
	isT <- inherits(x = cateSettings, what = "TLearnerSettings")
	if (!is.list(cateSettings) || isS == isT) {
		rlang::abort(
			stringr::str_c(
				"cateSettings must inherit from SLearnerSettings or ",
				"TLearnerSettings."
			)
		)
	}
	requiredFields <- if (isS) {
		c("outcomeId", "outcomeModelSettings", "interactionCovariateIds")
	} else {
		c("outcomeId", "targetOutcomeModelSettings", "comparatorOutcomeModelSettings")
	}
	if (!all(requiredFields %in% names(cateSettings)) || anyDuplicated(names(cateSettings))) {
		rlang::abort("cateSettings must contain all required fields without duplicate names.")
	}
	if (isS) {
		validateOutcomeId(outcomeId = cateSettings$outcomeId)
		validateBinaryOutcomeModelSettings(
			settings = cateSettings$outcomeModelSettings,
			argumentName = "outcomeModelSettings"
		)
		validateCovariateIds(
			covariateIds = cateSettings$interactionCovariateIds,
			argumentName = "interactionCovariateIds"
		)
	} else {
		validateOutcomeId(outcomeId = cateSettings$outcomeId)
		validateBinaryOutcomeModelSettings(
			settings = cateSettings$targetOutcomeModelSettings,
			argumentName = "targetOutcomeModelSettings"
		)
		validateBinaryOutcomeModelSettings(
			settings = cateSettings$comparatorOutcomeModelSettings,
			argumentName = "comparatorOutcomeModelSettings"
		)
	}
	invisible(cateSettings)
}

logSLearnerEvent <- function(level, event, fields) {
	try(
		expr = logCateEvent(level = level, event = event, fields = fields),
		silent = TRUE
	)
	invisible(NULL)
}

newConfiguredLearner <- function(learnerClass, cateSettings) {
	learnerClass$new(cateSettings = cateSettings)
}

#' Create an unfitted configured CATE learner
#'
#' @param cateSettings An `SLearnerSettings` or `TLearnerSettings` object.
#' @returns A configured, unfitted `SLearner` or `TLearner` R6 object.
#' @details S-learners fit one model with a treatment covariate; T-learners fit
#'   separate target and comparator models. Adapters save fitted models and
#'   normalize predictions to probabilities. `getModel()` returns the raw fitted
#'   backend model for S-learners, or a named target/comparator list for T-learners.
#'   Prediction returns comparator risk, target-treatment risk, and CATE.
#' @examples
#' settings <- createSLearnerSettings(
#' 	outcomeId = 30L,
#' 	outcomeModelSettings = createGlmnetOutcomeModelSettings()
#' )
#' learner <- createCateLearner(cateSettings = settings)
#' stopifnot(!learner$isFitted())
#' @export
createCateLearner <- function(cateSettings) {
	result <- tryCatch(
		expr = {
			validateLearnerSettings(cateSettings = cateSettings)
			learnerClass <- if (inherits(
				x = cateSettings,
				what = "SLearnerSettings"
			)) {
				SLearner
			} else {
				TLearner
			}
			newConfiguredLearner(
				learnerClass = learnerClass,
				cateSettings = cateSettings
			)
		},
		error = function(error) {
			logCateEvent(
				level = "error",
				event = "validation.failed",
				fields = list(stage = "learner")
			)
			stop(error = error)
		}
	)
	learnerType <- if (inherits(
		x = cateSettings,
		what = "SLearnerSettings"
	)) {
		"S"
	} else {
		"T"
	}
	logCateEvent(
		level = "info",
		event = "learner.created",
		fields = list(
			learner_type = learnerType,
			outcome_id = result$getSettings()$outcomeId
		)
	)
	result
}
