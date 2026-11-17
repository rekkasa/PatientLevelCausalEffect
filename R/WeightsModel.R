#' Fit an X-learner propensity-score model
#'
#' @param data An open `PlceData` object containing baseline covariates.
#' @param settings A binary `OutcomeModelSettings` specification.
#' @param population A valid outcome-specific training population.
#' @param outputDirectory An empty or new directory for fitted model artifacts.
#' @returns A list containing the fitted adapter, raw backend model, and
#'   ordered propensity scores.
#' @keywords internal
#' @noRd
fitWeightsModel <- function(data, settings, population, outputDirectory) {
	validatePlceData(data = data, purpose = "prediction")
	validateNoTreatmentCovariate(data = data)
	validateBinaryOutcomeModelSettings(
		settings = settings,
		argumentName = "settings"
	)
	validateTrainingPopulation(
		trainingPopulation = population,
		requireBothTreatmentArms = TRUE
	)
	validateOutcomeModelPopulationRowIds(
		data = data,
		population = population,
		argumentName = "population"
	)
	validateOutcomeModelOutputDirectory(outputDirectory = outputDirectory)

	syntheticPopulation <- data.frame(
		rowId = population$rowId,
		treatment = population$treatment,
		outcomeCount = population$treatment,
		timeAtRisk = rep.int(x = 1L, times = nrow(population)),
		daysToEvent = ifelse(
			test = population$treatment == 1L,
			yes = 1L,
			no = NA_integer_
		),
		survivalTime = rep.int(x = 1L, times = nrow(population)),
		stringsAsFactors = FALSE
	)
	weightsModel <- createOutcomeModel(outcomeModelSettings = settings)
	fittedModel <- weightsModel$fit(
		data = data,
		population = syntheticPopulation,
		outputDirectory = outputDirectory
	)
	propensityScore <- weightsModel$predict(
		data = data,
		population = population[, "rowId", drop = FALSE]
	)
	validateOutcomeModelPredictions(
		predictions = propensityScore,
		rowIds = population$rowId,
		outcomeType = "binary"
	)
	list(
		weightsModel = weightsModel,
		fittedModel = fittedModel,
		propensityScores = data.frame(
			rowId = population$rowId,
			treatment = population$treatment,
			propensityScore = propensityScore,
			stringsAsFactors = FALSE
		)
	)
}
