#' Fit a continuous pseudo-outcome meta-model
#'
#' @description Fits a linear-regression pseudo-outcome model through the
#' continuous Gaussian `GlmnetOutcomeModel` adapter.
#' @param data An open, valid `PlceData` object.
#' @param settings A `LinearRegressionMetaModelSettings` specification.
#' @param population A nonempty data frame containing `rowId` and
#' `pseudoOutcome`.
#' @param outputDirectory A new or empty directory for model artifacts.
#' @returns A list containing the fitted adapter and raw glmnet model.
#' @keywords internal
#' @noRd
fitMetaModel <- function(data, settings, population, outputDirectory) {
	validateMetaModelSettings(settings = settings)
	if (!inherits(x = settings, what = "LinearRegressionMetaModelSettings")) {
		rlang::abort("settings must inherit from LinearRegressionMetaModelSettings.")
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

	sparseData <- toSparseMatrix(data = data, population = population)
	if (ncol(sparseData$dataMatrix) < 2L) {
		rlang::abort("glmnet requires at least two covariate columns.")
	}
	outcomeModelSettings <- createGlmnetOutcomeModelSettings(
		outcomeType = "continuous",
		alpha = 1,
		lambda = settings$lambda,
		nfolds = settings$nfolds,
		seed = settings$seed
	)
	if (is.null(outcomeModelSettings$lambda)) {
		createGlmnetFolds(y = pseudoOutcome, settings = outcomeModelSettings)
	}
	validateOutcomeModelOutputDirectory(outputDirectory = outputDirectory)

	response <- data.frame(
		rowId = population$rowId,
		value = pseudoOutcome,
		stringsAsFactors = FALSE
	)
	metaModel <- createOutcomeModel(outcomeModelSettings = outcomeModelSettings)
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
