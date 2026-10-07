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
	inherit = MetaLearner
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

newConfiguredLearner <- function(learnerClass, cateSettings) {
	learnerClass$new(cateSettings = cateSettings)
}

#' Create an unfitted configured CATE learner
#'
#' @param cateSettings An `SLearnerSettings` or `TLearnerSettings` object.
#' @returns A configured, unfitted `SLearner` or `TLearner` R6 object.
#' @details Fitting and prediction methods are intentionally deferred to the
#'   subsequent learner implementation.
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
