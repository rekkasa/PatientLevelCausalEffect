#' Create binary S-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param modelSettings A binary PatientLevelPrediction modelSettings object.
#' @param hyperParameterSettings Optional hyperparameterSettings object.
#' @param interactionCovariateIds Optional explicit covariate identifiers.
#' @returns A classed `SLearnerSettings` list.
#' @details For binary Cyclops logistic models, `SLearner$predict()` converts
#'   counterfactual logits to probabilities before calculating CATE.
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
#' stopifnot(inherits(x = settings, what = "SLearnerSettings"))
#' @export
createSLearnerSettings <- function(
	outcomeId,
	modelSettings,
	hyperParameterSettings = NULL,
	interactionCovariateIds = NULL
) {
	result <- tryCatch(
		expr = {
			validatedOutcomeId <- validateOutcomeId(outcomeId = outcomeId)
			validateModelSettings(
				modelSettings = modelSettings,
				argumentName = "modelSettings"
			)
			validateHyperparameterSettings(
				hyperparameterSettings = hyperParameterSettings,
				argumentName = "hyperParameterSettings"
			)
			interactionIds <- if (missing(interactionCovariateIds)) {
				NULL
			} else if (is.null(interactionCovariateIds)) {
				rlang::abort(
					"interactionCovariateIds must not be an empty vector."
				)
			} else {
				validateCovariateIds(
					covariateIds = interactionCovariateIds,
					argumentName = "interactionCovariateIds"
				)
			}
			settings <- list(
				outcomeId = validatedOutcomeId,
				modelSettings = modelSettings,
				hyperParameterSettings = hyperParameterSettings,
				interactionCovariateIds = interactionIds
			)
			class(settings) <- "SLearnerSettings"
			settings
		},
		error = function(error) {
			logCateEvent(
				level = "error",
				event = "validation.failed",
				fields = list(stage = "settings.s")
			)
			stop(error = error)
		}
	)
	logCateEvent(
		level = "info",
		event = "settings.s.created",
		fields = list(learner_type = "S", outcome_id = result$outcomeId)
	)
	result
}

#' Create binary T-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param targetModelSettings Binary target-arm modelSettings object.
#' @param comparatorModelSettings Binary comparator-arm modelSettings object.
#' @param targetHyperParameterSettings Optional target tuning settings.
#' @param comparatorHyperParameterSettings Optional comparator tuning settings.
#' @returns A classed `TLearnerSettings` list.
#' @examples
#' model <- structure(
#'   .Data = list(fitFunction = "fit", param = list(),
#'        settings = list(modelType = "binary")),
#'   class = "modelSettings"
#' )
#' settings <- createTLearnerSettings(
#'   outcomeId = 30L,
#'   targetModelSettings = model,
#'   comparatorModelSettings = model
#' )
#' stopifnot(inherits(x = settings, what = "TLearnerSettings"))
#' @export
createTLearnerSettings <- function(
	outcomeId,
	targetModelSettings,
	comparatorModelSettings,
	targetHyperParameterSettings = NULL,
	comparatorHyperParameterSettings = NULL
) {
	result <- tryCatch(
		expr = {
			validatedOutcomeId <- validateOutcomeId(outcomeId = outcomeId)
			validateModelSettings(
				modelSettings = targetModelSettings,
				argumentName = "targetModelSettings"
			)
			validateModelSettings(
				modelSettings = comparatorModelSettings,
				argumentName = "comparatorModelSettings"
			)
			validateHyperparameterSettings(
				hyperparameterSettings = targetHyperParameterSettings,
				argumentName = "targetHyperParameterSettings"
			)
			validateHyperparameterSettings(
				hyperparameterSettings = comparatorHyperParameterSettings,
				argumentName = "comparatorHyperParameterSettings"
			)
			settings <- list(
				outcomeId = validatedOutcomeId,
				targetModelSettings = targetModelSettings,
				targetHyperParameterSettings = targetHyperParameterSettings,
				comparatorModelSettings = comparatorModelSettings,
				comparatorHyperParameterSettings = comparatorHyperParameterSettings
			)
			class(settings) <- "TLearnerSettings"
			settings
		},
		error = function(error) {
			logCateEvent(
				level = "error",
				event = "validation.failed",
				fields = list(stage = "settings.t")
			)
			stop(error = error)
		}
	)
	logCateEvent(
		level = "info",
		event = "settings.t.created",
		fields = list(learner_type = "T", outcome_id = result$outcomeId)
	)
	result
}

validateOutcomeId <- function(outcomeId, argumentName = "outcomeId") {
	valid <- is.numeric(outcomeId) && is.null(dim(outcomeId)) &&
		length(outcomeId) == 1L && !is.na(outcomeId) &&
		is.finite(outcomeId) && outcomeId == floor(outcomeId) &&
		outcomeId > 0
	if (!valid) {
		rlang::abort(
			stringr::str_c(argumentName, " must be one positive whole number.")
		)
	}
	as.integer(outcomeId)
}

validateModelSettings <- function(modelSettings, argumentName) {
	if (!inherits(x = modelSettings, what = "modelSettings")) {
		rlang::abort(
			stringr::str_c(argumentName, " must inherit from modelSettings.")
		)
	}
	isComplete <- is.list(modelSettings) &&
		all(c("fitFunction", "param", "settings") %in% names(modelSettings)) &&
		length(modelSettings$fitFunction) > 0L &&
		!is.null(modelSettings$param) && !is.null(modelSettings$settings)
	if (!isComplete) {
		rlang::abort(stringr::str_c(argumentName, " is incomplete."))
	}
	if (!identical(x = modelSettings$settings$modelType, y = "binary")) {
		rlang::abort(
			stringr::str_c(argumentName, " must configure a binary outcome model.")
		)
	}
	invisible(modelSettings)
}

validateHyperparameterSettings <- function(
	hyperparameterSettings,
	argumentName
) {
	if (!is.null(hyperparameterSettings) &&
		!inherits(
			x = hyperparameterSettings,
			what = "hyperparameterSettings"
		)) {
		rlang::abort(
			stringr::str_c(
				argumentName,
				" must inherit from hyperparameterSettings."
			)
		)
	}
	invisible(hyperparameterSettings)
}

validateCovariateIds <- function(
	covariateIds,
	argumentName,
	allowNull = TRUE
) {
	if (is.null(covariateIds) && allowNull) {
		return(NULL)
	}
	valid <- is.numeric(covariateIds) && is.null(dim(covariateIds)) &&
		length(covariateIds) > 0L && !anyNA(covariateIds) &&
		all(is.finite(covariateIds)) &&
		all(covariateIds == floor(covariateIds)) &&
		all(covariateIds > 0) && !anyDuplicated(covariateIds)
	if (!valid) {
		rlang::abort(
			stringr::str_c(
				argumentName,
				" must contain unique positive whole-number numeric values."
			)
		)
	}
	unclass(as.numeric(covariateIds))
}
