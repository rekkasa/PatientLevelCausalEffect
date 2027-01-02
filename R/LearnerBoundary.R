MetaLearner <- R6::R6Class(
	classname = "MetaLearner",
	private = list(settings = NULL),
	public = list(
		initialize = function(plceSettings) {
			private$settings <- plceSettings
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
					validateLearnerSettings(plceSettings = settings)
					validatePlceData(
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
						outcomeModelSettings = settings$outcomeModelSettings,
						treatmentCovariateId = 999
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
					validatePlceData(data = data, purpose = "prediction")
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
					plce <- mu0 - mu1
					if (anyNA(plce) || !all(is.finite(plce)) ||
						any(plce < -1 | plce > 1)) {
						rlang::abort("plce must contain finite values in [-1, 1].")
					}
					result <- data.frame(
						rowId = population$rowId,
						mu0 = mu0,
						mu1 = mu1,
						plce = plce,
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
					validateLearnerSettings(plceSettings = settings)
					validatePlceData(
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
					validatePlceData(data = data, purpose = "prediction")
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
					plce <- mu0 - mu1
					if (anyNA(plce) || !all(is.finite(plce)) ||
						any(plce < -1 | plce > 1)) {
						rlang::abort("plce must contain finite values in [-1, 1].")
					}
					result <- data.frame(
						rowId = population$rowId,
						mu0 = mu0,
						mu1 = mu1,
						plce = plce,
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

XLearner <- R6::R6Class(
	classname = "XLearner",
	inherit = MetaLearner,
	private = list(
		targetOutcomeModel = NULL,
		comparatorOutcomeModel = NULL,
		weightsModel = NULL,
		targetMetaModel = NULL,
		comparatorMetaModel = NULL,
		targetFittedModel = NULL,
		comparatorFittedModel = NULL,
		weightsFittedModel = NULL,
		targetMetaFittedModel = NULL,
		comparatorMetaFittedModel = NULL
	),
	public = list(
		initialize = function(plceSettings) {
			validateLearnerSettings(plceSettings = plceSettings)
			if (!inherits(x = plceSettings, what = "XLearnerSettings")) {
				rlang::abort("plceSettings must inherit from XLearnerSettings.")
			}
			super$initialize(plceSettings = plceSettings)
		},
		fit = function(data, outputDirectory) {
			startTime <- proc.time()[["elapsed"]]
			logSLearnerEvent(
				level = "info",
				event = "x_learner.fit.started",
				fields = list(learner_type = "X")
			)
			tryCatch(
				expr = {
					settings <- self$getSettings()
					validateLearnerSettings(plceSettings = settings)
					metaModelSettingNames <- c(
						"targetMetaModelSettings",
						"comparatorMetaModelSettings"
					)
					usesRandomForest <- FALSE
					for (settingName in metaModelSettingNames) {
						metaSettings <- settings[[settingName]]
						isLinear <- inherits(
							x = metaSettings,
							what = "LinearRegressionMetaModelSettings"
						)
						isRandomForest <- inherits(
							x = metaSettings,
							what = "RandomForestMetaModelSettings"
						)
						if (!isLinear && !isRandomForest) {
							rlang::abort(paste0(
								settingName,
								" must inherit from LinearRegressionMetaModelSettings or ",
								"RandomForestMetaModelSettings."
							))
						}
						if (isRandomForest) {
							usesRandomForest <- TRUE
						}
					}
					for (settingName in c(
						"targetOutcomeModelSettings",
						"comparatorOutcomeModelSettings",
						"weightsModelSettings"
					)) {
						outcomeModelSettings <- settings[[settingName]]
						validateBinaryOutcomeModelSettings(
							settings = outcomeModelSettings,
							argumentName = settingName
						)
						if (identical(outcomeModelSettings$backend, "plp")) {
							modelSettings <- outcomeModelSettings$modelSettings
							modelType <- if (is.list(modelSettings) &&
								is.list(modelSettings$settings)) {
								modelSettings$settings$modelType
							} else {
								NULL
							}
							if (!identical(modelType, "binary")) {
								rlang::abort(paste0(
									settingName,
									" must configure a binary PLP outcome model."
								))
							}
						}
					}
					if (usesRandomForest) {
						checkRangerInstalled()
					}
					validatePlceData(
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
					validateTreatmentArmOutcomes(trainingPopulation = trainingPopulation)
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
					weightsResult <- fitWeightsModel(
						data = data,
						settings = settings$weightsModelSettings,
						population = trainingPopulation,
						outputDirectory = file.path(outputDirectory, "weights")
					)
					pseudoPopulation <- generatePseudoPopulation(
						data = data,
						outcomeId = settings$outcomeId,
						targetOutcomeModel = targetOutcomeModel,
						comparatorOutcomeModel = comparatorOutcomeModel
					)
					targetMetaPopulation <- pseudoPopulation[
						pseudoPopulation$treatment == 1L,
						,
						drop = FALSE
					]
					comparatorMetaPopulation <- pseudoPopulation[
						pseudoPopulation$treatment == 0L,
						,
						drop = FALSE
					]
					targetMetaResult <- fitMetaModel(
						data = data,
						settings = settings$targetMetaModelSettings,
						population = targetMetaPopulation,
						outputDirectory = file.path(outputDirectory, "target-meta")
					)
					comparatorMetaResult <- fitMetaModel(
						data = data,
						settings = settings$comparatorMetaModelSettings,
						population = comparatorMetaPopulation,
						outputDirectory = file.path(outputDirectory, "comparator-meta")
					)
					adapters <- list(
						targetOutcomeModel,
						comparatorOutcomeModel,
						weightsResult$weightsModel,
						targetMetaResult$metaModel,
						comparatorMetaResult$metaModel
					)
					if (!all(vapply(
						X = adapters,
						FUN = function(adapter) {
							!is.null(adapter) && is.function(adapter$isFitted) &&
								isTRUE(adapter$isFitted())
						},
						FUN.VALUE = logical(1L)
					))) {
						rlang::abort("X-learner model adapters must retain fitted models.")
					}
					fittedModels <- list(
						targetFittedModel,
						comparatorFittedModel,
						weightsResult$fittedModel,
						targetMetaResult$fittedModel,
						comparatorMetaResult$fittedModel
					)
					if (any(vapply(
						X = fittedModels,
						FUN = is.null,
						FUN.VALUE = logical(1L)
					))) {
						rlang::abort("X-learner fitting did not return all raw backend models.")
					}
					private$targetOutcomeModel <- targetOutcomeModel
					private$comparatorOutcomeModel <- comparatorOutcomeModel
					private$weightsModel <- weightsResult$weightsModel
					private$targetMetaModel <- targetMetaResult$metaModel
					private$comparatorMetaModel <- comparatorMetaResult$metaModel
					private$targetFittedModel <- targetFittedModel
					private$comparatorFittedModel <- comparatorFittedModel
					private$weightsFittedModel <- weightsResult$fittedModel
					private$targetMetaFittedModel <- targetMetaResult$fittedModel
					private$comparatorMetaFittedModel <- comparatorMetaResult$fittedModel
					logSLearnerEvent(
						level = "info",
						event = "x_learner.fit.completed",
						fields = list(
							learner_type = "X",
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
						event = "x_learner.fit.failed",
						fields = list(learner_type = "X")
					)
					stop(error)
				}
			)
		},
		predict = function(data, population) {
			startTime <- proc.time()[["elapsed"]]
			logSLearnerEvent(
				level = "info",
				event = "x_learner.predict.started",
				fields = list(learner_type = "X")
			)
			tryCatch(
				expr = {
					validateFittedState(isFitted = self$isFitted())
					validatePlceData(data = data, purpose = "prediction")
					validateOutcomeModelPredictionPopulation(
						data = data,
						population = population
					)
					tau_0 <- private$comparatorMetaModel$predict(
						data = data,
						population = population
					)
					tau_1 <- private$targetMetaModel$predict(
						data = data,
						population = population
					)
					weight <- private$weightsModel$predict(
						data = data,
						population = population
					)
					validateOutcomeModelPredictions(
						predictions = tau_0,
						rowIds = population$rowId,
						outcomeType = "continuous"
					)
					validateOutcomeModelPredictions(
						predictions = tau_1,
						rowIds = population$rowId,
						outcomeType = "continuous"
					)
					validateOutcomeModelPredictions(
						predictions = weight,
						rowIds = population$rowId,
						outcomeType = "binary"
					)
					clippedTau0Count <- sum(tau_0 < -1 | tau_0 > 1)
					clippedTau1Count <- sum(tau_1 < -1 | tau_1 > 1)
					if (clippedTau0Count > 0L || clippedTau1Count > 0L) {
						if (clippedTau0Count > 0L) {
							tau_0 <- clampToRiskDifferenceBounds(values = tau_0)
						}
						if (clippedTau1Count > 0L) {
							tau_1 <- clampToRiskDifferenceBounds(values = tau_1)
						}
						logSLearnerEvent(
							level = "warn",
							event = "x_learner.predict.meta_clipped",
							fields = list(
								learner_type = "X",
								clipped_tau0_count = clippedTau0Count,
								clipped_tau1_count = clippedTau1Count
							)
						)
						warning(
							stringr::str_c(
								"Clipped X-learner meta-model predictions to [-1, 1] ",
								"(tau_0: ",
								clippedTau0Count,
								", tau_1: ",
								clippedTau1Count,
								")."
							),
							call. = FALSE
						)
					}
					plce <- weight * tau_0 + (1 - weight) * tau_1
					if (anyNA(plce) || !all(is.finite(plce))) {
						rlang::abort(
							message = "plce must contain finite values in [-1, 1]."
						)
					}
					plce <- clampToRiskDifferenceBounds(values = plce)
					result <- data.frame(
						rowId = population$rowId,
						tau_0 = tau_0,
						tau_1 = tau_1,
						weight = weight,
						plce = plce,
						stringsAsFactors = FALSE
					)
					logSLearnerEvent(
						level = "info",
						event = "x_learner.predict.completed",
						fields = list(
							learner_type = "X",
							row_count = nrow(result),
							elapsed_seconds = proc.time()[["elapsed"]] - startTime
						)
					)
					result
				},
				error = function(error) {
					logSLearnerEvent(
						level = "error",
						event = "x_learner.predict.failed",
						fields = list(learner_type = "X")
					)
					stop(error)
				}
			)
		},
		getModel = function() {
			validateFittedState(isFitted = self$isFitted())
			list(
				targetOutcome = private$targetFittedModel,
				comparatorOutcome = private$comparatorFittedModel,
				weights = private$weightsFittedModel,
				targetMeta = private$targetMetaFittedModel,
				comparatorMeta = private$comparatorMetaFittedModel
			)
		},
		isFitted = function() {
			adapters <- list(
				private$targetOutcomeModel,
				private$comparatorOutcomeModel,
				private$weightsModel,
				private$targetMetaModel,
				private$comparatorMetaModel
			)
			fittedModels <- list(
				private$targetFittedModel,
				private$comparatorFittedModel,
				private$weightsFittedModel,
				private$targetMetaFittedModel,
				private$comparatorMetaFittedModel
			)
			all(vapply(
				X = adapters,
				FUN = function(adapter) {
					!is.null(adapter) && is.function(adapter$isFitted) &&
						isTRUE(adapter$isFitted())
				},
				FUN.VALUE = logical(1L)
			)) && all(!vapply(
				X = fittedModels,
				FUN = is.null,
				FUN.VALUE = logical(1L)
			))
		}
	)
)

validateLearnerSettings <- function(plceSettings) {
	isS <- inherits(x = plceSettings, what = "SLearnerSettings")
	isT <- inherits(x = plceSettings, what = "TLearnerSettings")
	isX <- inherits(x = plceSettings, what = "XLearnerSettings")
	if (!is.list(plceSettings) || sum(isS, isT, isX) != 1L) {
		rlang::abort(
			stringr::str_c(
				"plceSettings must inherit from exactly one of ",
				"SLearnerSettings, TLearnerSettings, or XLearnerSettings."
			)
		)
	}
	requiredFields <- if (isS) {
		c("outcomeId", "outcomeModelSettings", "interactionCovariateIds")
	} else if (isT) {
		c("outcomeId", "targetOutcomeModelSettings", "comparatorOutcomeModelSettings")
	} else {
		c(
			"outcomeId",
			"targetOutcomeModelSettings",
			"comparatorOutcomeModelSettings",
			"weightsModelSettings",
			"targetMetaModelSettings",
			"comparatorMetaModelSettings"
		)
	}
	hasRequiredFields <- all(requiredFields %in% names(plceSettings)) &&
		!anyDuplicated(names(plceSettings))
	hasExactXFields <- isX && !is.null(names(plceSettings)) &&
		length(names(plceSettings)) == length(requiredFields) &&
		!anyNA(names(plceSettings)) && setequal(x = names(plceSettings), y = requiredFields)
	if (!hasRequiredFields || (isX && !hasExactXFields)) {
		rlang::abort("plceSettings must contain all required fields without duplicate names.")
	}
	if (isS) {
		validateOutcomeId(outcomeId = plceSettings$outcomeId)
		validateBinaryOutcomeModelSettings(
			settings = plceSettings$outcomeModelSettings,
			argumentName = "outcomeModelSettings"
		)
		validateCovariateIds(
			covariateIds = plceSettings$interactionCovariateIds,
			argumentName = "interactionCovariateIds"
		)
	} else if (isT) {
		validateOutcomeId(outcomeId = plceSettings$outcomeId)
		validateBinaryOutcomeModelSettings(
			settings = plceSettings$targetOutcomeModelSettings,
			argumentName = "targetOutcomeModelSettings"
		)
		validateBinaryOutcomeModelSettings(
			settings = plceSettings$comparatorOutcomeModelSettings,
			argumentName = "comparatorOutcomeModelSettings"
		)
	} else {
		validateOutcomeId(outcomeId = plceSettings$outcomeId)
		validateBinaryOutcomeModelSettings(
			settings = plceSettings$targetOutcomeModelSettings,
			argumentName = "targetOutcomeModelSettings"
		)
		validateBinaryOutcomeModelSettings(
			settings = plceSettings$comparatorOutcomeModelSettings,
			argumentName = "comparatorOutcomeModelSettings"
		)
		validateBinaryOutcomeModelSettings(
			settings = plceSettings$weightsModelSettings,
			argumentName = "weightsModelSettings"
		)
		validateMetaModelSettings(
			settings = plceSettings$targetMetaModelSettings,
			argumentName = "targetMetaModelSettings"
		)
		validateMetaModelSettings(
			settings = plceSettings$comparatorMetaModelSettings,
			argumentName = "comparatorMetaModelSettings"
		)
	}
	invisible(plceSettings)
}

clampToRiskDifferenceBounds <- function(values) {
	if (!is.numeric(values) || !is.null(dim(values)) ||
		inherits(x = values, what = "integer64") ||
		anyNA(values) || !all(is.finite(values))) {
		rlang::abort(message = "values must contain finite numeric values.")
	}
	pmin(pmax(values, -1), 1)
}

logSLearnerEvent <- function(level, event, fields) {
	try(
		expr = logPlceEvent(level = level, event = event, fields = fields),
		silent = TRUE
	)
	invisible(NULL)
}

newConfiguredLearner <- function(learnerClass, plceSettings) {
	learnerClass$new(plceSettings = plceSettings)
}

#' Create an unfitted configured PLCE learner
#'
#' @param plceSettings An `SLearnerSettings`, `TLearnerSettings`, or
#'   `XLearnerSettings` object.
#' @returns A configured, unfitted `SLearner`, `TLearner`, or `XLearner` R6 object.
#' @details S-learners fit one model with a treatment covariate; T-learners fit
#'   separate target and comparator outcome models; X-learners fit arm-specific
#'   outcome models, a propensity weights model, and continuous meta-models on
#'   arm-specific pseudo-outcomes using Cyclops linear regression or `ranger`
#'   random forests (independently configurable per arm, including mixed arms).
#'   Adapters save fitted models and normalize
#'   binary predictions to probabilities. During X-learner prediction, finite
#'   out-of-range meta-model predictions (`tau_0`, `tau_1`) outside `[-1, 1]`
#'   are clamped to `[-1, 1]` before propensity weighting with a warning and an
#'   operational `x_learner.predict.meta_clipped` log event, whereas non-finite
#'   predictions abort. `getModel()` returns the raw fitted backend model for
#'   S-learners, a named `target`/`comparator` list for T-learners, or a named
#'   `targetOutcome`/`comparatorOutcome`/`weights`/`targetMeta`/
#'   `comparatorMeta` list for X-learners. S- and T-learner prediction returns
#'   `rowId`, `mu0`, `mu1`, and `plce`; X-learner prediction returns `rowId`,
#'   `tau_0`, `tau_1`, `weight`, and `plce`.
#' @examples
#' settings <- createSLearnerSettings(
#' 	outcomeId = 30L,
#' 	outcomeModelSettings = createPlpOutcomeModelSettings(
#' 		modelSettings = PatientLevelPrediction::setLassoLogisticRegression()
#' 	)
#' )
#' learner <- createPlceLearner(plceSettings = settings)
#' stopifnot(!learner$isFitted())
#' @export
createPlceLearner <- function(plceSettings) {
	result <- tryCatch(
		expr = {
			validateLearnerSettings(plceSettings = plceSettings)
			learnerClass <- if (inherits(
				x = plceSettings,
				what = "SLearnerSettings"
			)) {
				SLearner
			} else if (inherits(
				x = plceSettings,
				what = "TLearnerSettings"
			)) {
				TLearner
			} else if (inherits(
				x = plceSettings,
				what = "XLearnerSettings"
			)) {
				XLearner
			} else {
				rlang::abort(
					"plceSettings must inherit from a supported learner settings class."
				)
			}
			newConfiguredLearner(
				learnerClass = learnerClass,
				plceSettings = plceSettings
			)
		},
		error = function(error) {
			logPlceEvent(
				level = "error",
				event = "validation.failed",
				fields = list(stage = "learner")
			)
			stop(error = error)
		}
	)
	learnerType <- if (inherits(
		x = plceSettings,
		what = "SLearnerSettings"
	)) {
		"S"
	} else if (inherits(
		x = plceSettings,
		what = "TLearnerSettings"
	)) {
		"T"
	} else if (inherits(
		x = plceSettings,
		what = "XLearnerSettings"
	)) {
		"X"
	} else {
		rlang::abort("plceSettings must inherit from a supported learner settings class.")
	}
	logPlceEvent(
		level = "info",
		event = "learner.created",
		fields = list(
			learner_type = learnerType,
			outcome_id = result$getSettings()$outcomeId
		)
	)
	result
}
