#' Fit a continuous pseudo-outcome meta-model
#'
#' @description Fits a continuous pseudo-outcome model through either the
#' least-squares `CyclopsLinearMetaModel` adapter or the regression
#' `RangerRandomForestMetaModel` adapter.
#' @param data An open, valid `PlceData` object.
#' @param settings A `LinearRegressionMetaModelSettings` or
#' `RandomForestMetaModelSettings` specification.
#' @param population A nonempty data frame containing `rowId` and
#' `pseudoOutcome`.
#' @param outputDirectory A new or empty directory for model artifacts.
#' @returns A list containing the fitted adapter (`metaModel`) and raw fitted
#' model (`fittedModel`: `cyclopsFit` or `ranger`).
#' @keywords internal
#' @noRd
fitMetaModel <- function(data, settings, population, outputDirectory) {
	validateMetaModelSettings(settings = settings)
	isLinear <- inherits(x = settings, what = "LinearRegressionMetaModelSettings")
	isRandomForest <- inherits(x = settings, what = "RandomForestMetaModelSettings")
	if (!isLinear && !isRandomForest) {
		rlang::abort(
			"settings must inherit from LinearRegressionMetaModelSettings or RandomForestMetaModelSettings."
		)
	}
	validatePlceData(data = data, purpose = "prediction")
	if (!is.data.frame(population) || !all(c("rowId", "pseudoOutcome") %in% names(population))) {
		rlang::abort("population must be a data.frame containing rowId and pseudoOutcome.")
	}
	if (nrow(population) == 0L) {
		rlang::abort("population must contain at least one row.")
	}
	validateOutcomeModelPopulationRowIds(
		data = data,
		population = population,
		argumentName = "population"
	)
	pseudoOutcome <- population$pseudoOutcome
	validPseudoOutcome <- is.numeric(pseudoOutcome) &&
		is.null(attributes(pseudoOutcome)) &&
		length(pseudoOutcome) == nrow(population) &&
		!anyNA(pseudoOutcome) &&
		all(is.finite(pseudoOutcome)) &&
		all(pseudoOutcome >= -1 & pseudoOutcome <= 1)
	if (!validPseudoOutcome) {
		rlang::abort(
			"population$pseudoOutcome must contain finite numeric values in [-1, 1]."
		)
	}

	response <- data.frame(
		rowId = population$rowId,
		value = pseudoOutcome,
		stringsAsFactors = FALSE
	)
	metaModel <- if (isLinear) {
		createLinearMetaModel(metaModelSettings = settings)
	} else {
		createRandomForestMetaModel(metaModelSettings = settings)
	}
	fittedModel <- metaModel$fit(
		data = data,
		population = population,
		outputDirectory = outputDirectory,
		response = response
	)
	if (!isTRUE(metaModel$isFitted())) {
		rlang::abort("Meta-model adapter did not retain a fitted model.")
	}
	list(metaModel = metaModel, fittedModel = fittedModel)
}
