#' Create PatientLevelPrediction outcome model settings
#'
#' @param modelSettings An opaque PatientLevelPrediction modelSettings object.
#' @param hyperParameterSettings Optional hyperparameterSettings object.
#' @returns A `PlpOutcomeModelSettings` and `OutcomeModelSettings` list.
#' @export
createPlpOutcomeModelSettings <- function(modelSettings, hyperParameterSettings = NULL) {
	settings <- structure(
		.Data = list(
			backend = "plp",
			modelSettings = modelSettings,
			hyperParameterSettings = hyperParameterSettings
		),
		class = c("PlpOutcomeModelSettings", "OutcomeModelSettings")
	)
	validateOutcomeModelSettings(settings = settings)
	settings
}

#' Create glmnet outcome model settings
#'
#' @param outcomeType Either binary or continuous.
#' @param alpha Elastic-net mixing parameter in `[0, 1]`.
#' @param lambda Optional single positive penalty. NULL uses cross-validation.
#' @param nfolds Number of cross-validation folds, at least three.
#' @param seed Nonnegative integer random seed.
#' @details With `lambda = NULL`, deterministic folds select `lambda.1se` from
#'   `glmnet::cv.glmnet()`. Binary tuning requires at least `nfolds` rows of each
#'   outcome class; continuous tuning requires at least `nfolds` rows. Supply a
#'   positive lambda to bypass tuning. Fits standardize covariates internally and
#'   require at least two covariate columns. These folds perform model tuning,
#'   not causal cross-fitting; repeated episodes from one subject are not grouped.
#' @returns A `GlmnetOutcomeModelSettings` and `OutcomeModelSettings` list.
#' @export
createGlmnetOutcomeModelSettings <- function(
	outcomeType = c("binary", "continuous"),
	alpha = 1,
	lambda = NULL,
	nfolds = 10L,
	seed = 1L
) {
	if (missing(outcomeType)) {
		outcomeType <- "binary"
	}
	settings <- structure(
		.Data = list(
			backend = "glmnet", outcomeType = outcomeType, alpha = alpha,
			lambda = lambda, nfolds = nfolds, seed = seed
		),
		class = c("GlmnetOutcomeModelSettings", "OutcomeModelSettings")
	)
	validateOutcomeModelSettings(settings = settings)
	settings$nfolds <- as.integer(nfolds)
	settings$seed <- as.integer(seed)
	settings
}

#' Create binary S-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param outcomeModelSettings A binary outcome model specification.
#' @param interactionCovariateIds Optional explicit covariate identifiers.
#' @returns A classed `SLearnerSettings` list.
#' @details Outcome model adapters return probabilities before PLCE is calculated.
#' @examples
#' settings <- createSLearnerSettings(
#' 	outcomeId = 30L,
#' 	outcomeModelSettings = createGlmnetOutcomeModelSettings()
#' )
#' stopifnot(inherits(x = settings, what = "SLearnerSettings"))
#' @export
createSLearnerSettings <- function(
	outcomeId,
	outcomeModelSettings,
	interactionCovariateIds = NULL
) {
	result <- tryCatch(
		expr = {
			validatedOutcomeId <- validateOutcomeId(outcomeId = outcomeId)
			validateBinaryOutcomeModelSettings(
				settings = outcomeModelSettings,
				argumentName = "outcomeModelSettings"
			)
			interactionIds <- if (missing(interactionCovariateIds)) {
				NULL
			} else if (is.null(interactionCovariateIds)) {
				rlang::abort("interactionCovariateIds must not be an empty vector.")
			} else {
				validateCovariateIds(
					covariateIds = interactionCovariateIds,
					argumentName = "interactionCovariateIds"
				)
			}
			structure(
				.Data = list(
					outcomeId = validatedOutcomeId,
					outcomeModelSettings = outcomeModelSettings,
					interactionCovariateIds = interactionIds
				),
				class = "SLearnerSettings"
			)
		},
		error = function(error) {
			logPlceEvent(
				level = "error", event = "validation.failed", fields = list(stage = "settings.s")
			)
			stop(error = error)
		}
	)
	logPlceEvent(
		level = "info", event = "settings.s.created",
		fields = list(learner_type = "S", outcome_id = result$outcomeId)
	)
	result
}

#' Create binary T-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param targetOutcomeModelSettings Target-arm binary outcome model specification.
#' @param comparatorOutcomeModelSettings Comparator-arm binary outcome model specification.
#' @returns A classed `TLearnerSettings` list.
#' @examples
#' settings <- createTLearnerSettings(
#' 	outcomeId = 30L,
#' 	targetOutcomeModelSettings = createGlmnetOutcomeModelSettings(),
#' 	comparatorOutcomeModelSettings = createGlmnetOutcomeModelSettings()
#' )
#' stopifnot(inherits(x = settings, what = "TLearnerSettings"))
#' @export
createTLearnerSettings <- function(
	outcomeId,
	targetOutcomeModelSettings,
	comparatorOutcomeModelSettings
) {
	result <- tryCatch(
		expr = {
			validatedOutcomeId <- validateOutcomeId(outcomeId = outcomeId)
			validateBinaryOutcomeModelSettings(
				settings = targetOutcomeModelSettings,
				argumentName = "targetOutcomeModelSettings"
			)
			validateBinaryOutcomeModelSettings(
				settings = comparatorOutcomeModelSettings,
				argumentName = "comparatorOutcomeModelSettings"
			)
			structure(
				.Data = list(
					outcomeId = validatedOutcomeId,
					targetOutcomeModelSettings = targetOutcomeModelSettings,
					comparatorOutcomeModelSettings = comparatorOutcomeModelSettings
				),
				class = "TLearnerSettings"
			)
		},
		error = function(error) {
			logPlceEvent(
				level = "error", event = "validation.failed", fields = list(stage = "settings.t")
			)
			stop(error = error)
		}
	)
	logPlceEvent(
		level = "info", event = "settings.t.created",
		fields = list(learner_type = "T", outcome_id = result$outcomeId)
	)
	result
}

validateOutcomeModelSettings <- function(settings, argumentName = "outcomeModelSettings") {
	isPlp <- inherits(x = settings, what = "PlpOutcomeModelSettings")
	isGlmnet <- inherits(x = settings, what = "GlmnetOutcomeModelSettings")
	if (!is.list(settings) || !inherits(x = settings, what = "OutcomeModelSettings") ||
		isPlp == isGlmnet || anyDuplicated(names(settings))) {
		rlang::abort(paste0(argumentName, " must be a supported OutcomeModelSettings specification."))
	}
	requiredFields <- if (isPlp) {
		c("backend", "modelSettings", "hyperParameterSettings")
	} else {
		c("backend", "outcomeType", "alpha", "lambda", "nfolds", "seed")
	}
	if (!all(requiredFields %in% names(settings))) {
		rlang::abort(paste0(argumentName, " is missing required fields."))
	}
	backend <- if (isPlp) {
		"plp"
	} else {
		"glmnet"
	}
	if (!identical(x = settings[["backend"]], y = backend)) {
		rlang::abort(paste0(argumentName, "$backend must be ", backend, "."))
	}
	if (isPlp) {
		validateModelSettings(
			modelSettings = settings[["modelSettings"]],
			argumentName = paste0(argumentName, "$modelSettings")
		)
		validateHyperparameterSettings(
			hyperparameterSettings = settings[["hyperParameterSettings"]],
			argumentName = paste0(argumentName, "$hyperParameterSettings")
		)
	} else {
		outcomeType <- settings[["outcomeType"]]
		if (!is.character(outcomeType) || length(outcomeType) != 1L ||
			!is.null(dim(outcomeType)) || is.na(outcomeType) ||
			!outcomeType %in% c("binary", "continuous")) {
			rlang::abort(paste0(argumentName, "$outcomeType must be binary or continuous."))
		}
		for (field in c("alpha", "lambda", "nfolds", "seed")) {
			value <- settings[[field]]
			if (field == "lambda" && is.null(value)) {
				next
			}
			valid <- is.numeric(value) && !is.complex(value) &&
				is.null(dim(value)) && length(value) == 1L &&
				!is.na(value) && is.finite(value)
			if (valid) {
				valid <- switch(
					field,
					alpha = value >= 0 && value <= 1,
					lambda = value > 0,
					nfolds = value >= 3 && value == floor(value) && value <= .Machine$integer.max,
					seed = value >= 0 && value == floor(value) && value <= .Machine$integer.max
				)
			}
			if (!valid) {
				rlang::abort(paste0(argumentName, "$", field, " is invalid."))
			}
		}
	}
	invisible(settings)
}

validateBinaryOutcomeModelSettings <- function(settings, argumentName) {
	validateOutcomeModelSettings(settings = settings, argumentName = argumentName)
	if (identical(x = settings[["backend"]], y = "glmnet") &&
		settings[["outcomeType"]] != "binary") {
		rlang::abort(paste0(argumentName, " must specify a binary outcome model."))
	}
	invisible(settings)
}

validateOutcomeId <- function(outcomeId, argumentName = "outcomeId") {
	valid <- is.numeric(outcomeId) && is.null(dim(outcomeId)) &&
		length(outcomeId) == 1L && !is.na(outcomeId) &&
		is.finite(outcomeId) && outcomeId == floor(outcomeId) &&
		outcomeId > 0 && outcomeId <= .Machine$integer.max
	if (!valid) {
		rlang::abort(paste0(argumentName, " must be one positive whole number."))
	}
	as.integer(outcomeId)
}

validateModelSettings <- function(modelSettings, argumentName) {
	if (!inherits(x = modelSettings, what = "modelSettings")) {
		rlang::abort(paste0(argumentName, " must inherit from modelSettings."))
	}
	invisible(modelSettings)
}

validateHyperparameterSettings <- function(hyperparameterSettings, argumentName) {
	if (!is.null(hyperparameterSettings) &&
		!inherits(x = hyperparameterSettings, what = "hyperparameterSettings")) {
		rlang::abort(paste0(argumentName, " must inherit from hyperparameterSettings."))
	}
	invisible(hyperparameterSettings)
}

validateCovariateIds <- function(covariateIds, argumentName, allowNull = TRUE) {
	if (is.null(covariateIds) && allowNull) {
		return(NULL)
	}
	valid <- is.numeric(covariateIds) && is.null(dim(covariateIds)) &&
		length(covariateIds) > 0L && !anyNA(covariateIds) &&
		all(is.finite(covariateIds)) &&
		all(covariateIds == floor(covariateIds)) &&
		all(covariateIds > 0) && !anyDuplicated(covariateIds)
	if (!valid) {
		rlang::abort(paste0(
			argumentName, " must contain unique positive whole-number numeric values."
		))
	}
	unclass(as.numeric(covariateIds))
}
