#' Generate an outcome-specific pseudo-population
#'
#' @description Derives eligible outcome-specific training rows and appends a
#'   benefit-oriented pseudo-outcome using target and comparator risk models.
#' @param data An open, valid `PlceData` object.
#' @param outcomeId A positive outcome cohort identifier.
#' @param targetOutcomeModel A fitted binary `GlmnetOutcomeModel` or
#'   `PlpOutcomeModel` for the target treatment arm.
#' @param comparatorOutcomeModel A fitted binary `GlmnetOutcomeModel` or
#'   `PlpOutcomeModel` for the comparator treatment arm.
#' @returns A derived training population with a `pseudoOutcome` column.
#' @keywords internal
generatePseudoPopulation <- function(
	data,
	outcomeId,
	targetOutcomeModel,
	comparatorOutcomeModel
) {
	outcomeModels <- list(
		targetOutcomeModel = targetOutcomeModel,
		comparatorOutcomeModel = comparatorOutcomeModel
	)
	for (modelName in names(outcomeModels)) {
		outcomeModel <- outcomeModels[[modelName]]
		isGlmnetModel <- inherits(x = outcomeModel, what = "GlmnetOutcomeModel")
		isPlpModel <- inherits(x = outcomeModel, what = "PlpOutcomeModel")
		if (isGlmnetModel == isPlpModel) {
			rlang::abort(
				paste0(
					modelName,
					" must inherit from GlmnetOutcomeModel or PlpOutcomeModel."
				)
			)
		}
		if (!is.function(outcomeModel$isFitted) ||
			!is.function(outcomeModel$getSettings) ||
			!is.function(outcomeModel$predict)) {
			rlang::abort(
				paste0(modelName, " must provide fitted outcome-model methods.")
			)
		}
		validateFittedState(isFitted = outcomeModel$isFitted())
		modelSettings <- outcomeModel$getSettings()
		validateBinaryOutcomeModelSettings(
			settings = modelSettings,
			argumentName = modelName
		)
		if (isPlpModel && !identical(
			modelSettings$modelSettings$settings$modelType,
			"binary"
		)) {
			rlang::abort(paste0(modelName, " must configure a binary outcome model."))
		}
	}

	population <- deriveTrainingPopulation(data = data, outcomeId = outcomeId)
	targetPrediction <- targetOutcomeModel$predict(
		data = data,
		population = population
	)
	comparatorPrediction <- comparatorOutcomeModel$predict(
		data = data,
		population = population
	)
	validateOutcomeModelPredictions(
		predictions = targetPrediction,
		rowIds = population$rowId,
		outcomeType = "binary"
	)
	validateOutcomeModelPredictions(
		predictions = comparatorPrediction,
		rowIds = population$rowId,
		outcomeType = "binary"
	)

	pseudoOutcome <-
		population$treatment *
		(comparatorPrediction - population$outcomeCount) +
		(1 - population$treatment) *
		(population$outcomeCount - targetPrediction)
	validPseudoOutcome <- is.numeric(pseudoOutcome) &&
		is.null(dim(pseudoOutcome)) &&
		length(pseudoOutcome) == nrow(population) &&
		!anyNA(pseudoOutcome) &&
		all(is.finite(pseudoOutcome)) &&
		all(pseudoOutcome >= -1 & pseudoOutcome <= 1)
	if (!validPseudoOutcome) {
		rlang::abort("pseudoOutcome must contain finite numeric values in [-1, 1].")
	}
	population$pseudoOutcome <- pseudoOutcome
	population
}
