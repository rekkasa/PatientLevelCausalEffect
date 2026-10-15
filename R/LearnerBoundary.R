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
		plpModel = NULL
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
					validatePlpOutputDirectory(outputDirectory = outputDirectory)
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
					outcomeModel <- PlpOutcomeModel$new(
						modelSettings = settings$modelSettings,
						hyperParameterSettings = settings$hyperParameterSettings
					)
					plpModel <- outcomeModel$fit(
						data = preparedData,
						population = trainingPopulation,
						outputDirectory = outputDirectory
					)
					PatientLevelPrediction::savePlpModel(
						plpModel = plpModel,
						dirPath = file.path(outputDirectory, "model")
					)
					private$outcomeModel <- outcomeModel
					private$plpModel <- plpModel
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
					settings <- self$getSettings()
					validateCateData(data = data, purpose = "prediction")
					validatePlpPredictionPopulation(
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
					mu0 <- private$outcomeModel$predictRisk(
						data = comparatorData,
						population = population
					)
					mu1 <- private$outcomeModel$predictRisk(
						data = targetData,
						population = population
					)
					isLogistic <- identical(
						x = settings$modelSettings$settings$modelType,
						y = "binary"
					) && identical(
						x = settings$modelSettings$settings$cyclopsModelType,
						y = "logistic"
					)
					if (isLogistic) {
						mu0 <- stats::plogis(q = mu0)
						mu1 <- stats::plogis(q = mu1)
					}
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
			private$plpModel
		},
		isFitted = function() {
			!is.null(private$outcomeModel) && !is.null(private$plpModel)
		}
	)
)

TLearner <- R6::R6Class(
	classname = "TLearner",
	inherit = MetaLearner
)

validateLearnerSettings <- function(cateSettings) {
	isS <- inherits(x = cateSettings, what = "SLearnerSettings")
	isT <- inherits(x = cateSettings, what = "TLearnerSettings")
	if (isS == isT) {
		rlang::abort(
			stringr::str_c(
				"cateSettings must inherit from SLearnerSettings or ",
				"TLearnerSettings."
			)
		)
	}
	if (isS) {
		validateOutcomeId(outcomeId = cateSettings$outcomeId)
		validateModelSettings(
			modelSettings = cateSettings$modelSettings,
			argumentName = "modelSettings"
		)
		validateHyperparameterSettings(
			hyperparameterSettings = cateSettings$hyperParameterSettings,
			argumentName = "hyperParameterSettings"
		)
		validateCovariateIds(
			covariateIds = cateSettings$interactionCovariateIds,
			argumentName = "interactionCovariateIds"
		)
	} else {
		validateOutcomeId(outcomeId = cateSettings$outcomeId)
		validateModelSettings(
			modelSettings = cateSettings$targetModelSettings,
			argumentName = "targetModelSettings"
		)
		validateModelSettings(
			modelSettings = cateSettings$comparatorModelSettings,
			argumentName = "comparatorModelSettings"
		)
		validateHyperparameterSettings(
			hyperparameterSettings = cateSettings$targetHyperParameterSettings,
			argumentName = "targetHyperParameterSettings"
		)
		validateHyperparameterSettings(
			hyperparameterSettings = cateSettings$comparatorHyperParameterSettings,
			argumentName = "comparatorHyperParameterSettings"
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
#' @details S-learners support fitting and counterfactual prediction. For binary
#'   Cyclops logistic models, counterfactual logits are converted to
#'   probabilities before calculating CATE. T-learner fitting and prediction
#'   remain unavailable.
#' @examples
#' model <- structure(
#'   .Data = list(fitFunction = "fit", param = list(),
#'        settings = list(modelType = "binary")),
#'   class = "modelSettings"
#' )
#' settings <- createSLearnerSettings(
#'   outcomeId = 30L,
#'   modelSettings = model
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
