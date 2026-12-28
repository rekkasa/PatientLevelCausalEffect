makePseudoPopulationData <- function() {
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateData$covariates <- data.frame(
		rowId = c(4, 2, 1, 3),
		covariateId = rep(101, 4L),
		covariateValue = rep(1, 4L)
	)
	covariateData$covariateRef <- data.frame(covariateId = 101)
	population <- data.frame(
		rowId = c(4, 2, 1, 3),
		subjectId = c(104, 102, 101, 103),
		treatment = c(0L, 1L, 1L, 0L),
		cohortDefinitionId = c(20, 10, 10, 20),
		indexDate = as.Date(rep("2020-01-01", 4L)),
		cohortEndDate = as.Date(rep("2020-01-20", 4L)),
		observationPeriodStartDate = as.Date(rep("2019-01-01", 4L)),
		observationPeriodEndDate = as.Date(rep("2020-01-31", 4L)),
		followUpEndDate = as.Date(rep("2020-01-20", 4L))
	)
	outcomes <- data.frame(
		rowId = c(2, 3),
		outcomeId = c(30, 30),
		outcomeDate = as.Date(c("2020-01-06", "2020-01-06")),
		daysToEvent = c(5L, 5L)
	)
	PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData,
		population = population,
		outcomes = outcomes,
		studySettings = PatientLevelCausalEffect::createPlceStudySettings(
			targetId = 10L,
			comparatorId = 20L,
			outcomeIds = 30L,
			riskWindowEnd = 14L
		)
	)
}

makePseudoPopulationOutcomeModel <- function(
	modelClass = "PlpOutcomeModel",
	predictions,
	fitted = TRUE,
	outcomeType = "binary"
) {
	settings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(
			.Data = list(settings = list(modelType = outcomeType)),
			class = "modelSettings"
		)
	)
	callState <- new.env(parent = emptyenv())
	callState$calls <- list()
	model <- list(
		isFitted = function() fitted,
		getSettings = function() settings,
		predict = function(data, population) {
			callState$calls[[length(callState$calls) + 1L]] <- list(
				data = data,
				population = population
			)
			predictions
		}
	)
	class(model) <- modelClass
	list(model = model, callState = callState)
}

makeExpectedPseudoPopulation <- function(pseudoOutcome) {
	data.frame(
		rowId = c(4, 2, 1, 3),
		treatment = c(0L, 1L, 1L, 0L),
		outcomeCount = c(0L, 1L, 0L, 1L),
		timeAtRisk = rep(14L, 4L),
		daysToEvent = c(NA_integer_, 5L, NA_integer_, 5L),
		survivalTime = c(14L, 5L, 14L, 5L),
		pseudoOutcome = pseudoOutcome
	)
}

testthat::test_that(
	desc = "generatePseudoPopulation derives ordered benefit pseudo-outcomes",
	code = {
		plceData <- makePseudoPopulationData()
		withr::defer(expr = Andromeda::close(plceData))
		target <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = c(0.3, 0.7, 0.8, 0.4)
		)
		comparator <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = c(0.6, 0.25, 0.2, 0.9)
		)
		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(plceData@outcomes)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		targetSettings <- target$model$getSettings()
		comparatorSettings <- comparator$model$getSettings()
		events <- character()
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "PatientLevelCausalEffect"
		)

		result <- PatientLevelCausalEffect:::generatePseudoPopulation(
			data = plceData,
			outcomeId = 30L,
			targetOutcomeModel = target$model,
			comparatorOutcomeModel = comparator$model
		)

		expected <- makeExpectedPseudoPopulation(
			pseudoOutcome = c(-0.3, -0.75, 0.2, 0.6)
		)
		testthat::expect_identical(object = result, expected = expected)
		testthat::expect_identical(object = names(result), expected = c(
			"rowId",
			"treatment",
			"outcomeCount",
			"timeAtRisk",
			"daysToEvent",
			"survivalTime",
			"pseudoOutcome"
		))
		testthat::expect_length(object = target$callState$calls, n = 1L)
		testthat::expect_length(object = comparator$callState$calls, n = 1L)
		testthat::expect_identical(
			object = target$callState$calls[[1L]]$population,
			expected = expected[, -7L, drop = FALSE]
		)
		testthat::expect_identical(
			object = comparator$callState$calls[[1L]]$population,
			expected = expected[, -7L, drop = FALSE]
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@outcomes),
			expected = originalOutcomes
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$covariates),
			expected = originalCovariates
		)
		testthat::expect_true(object = target$model$isFitted())
		testthat::expect_true(object = comparator$model$isFitted())
		testthat::expect_identical(
			object = target$model$getSettings(),
			expected = targetSettings
		)
		testthat::expect_identical(
			object = comparator$model$getSettings(),
			expected = comparatorSettings
		)
		testthat::expect_identical(object = events, expected = character())
	}
)

testthat::test_that(
	desc = "generatePseudoPopulation accepts PlpOutcomeModel adapters",
	code = {
		plceData <- makePseudoPopulationData()
		withr::defer(expr = Andromeda::close(plceData))
		target <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.4, 4L)
		)
		comparator <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.6, 4L)
		)
		result <- PatientLevelCausalEffect:::generatePseudoPopulation(
			data = plceData,
			outcomeId = 30L,
			targetOutcomeModel = target$model,
			comparatorOutcomeModel = comparator$model
		)
		testthat::expect_s3_class(object = result, class = "data.frame")
		testthat::expect_true(
			object = all(result$pseudoOutcome >= -1 & result$pseudoOutcome <= 1)
		)
	}
)

testthat::test_that(
	desc = "generatePseudoPopulation calculates pseudo-outcome boundaries",
	code = {
		plceData <- makePseudoPopulationData()
		withr::defer(expr = Andromeda::close(plceData))
		target <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = c(1, 0.5, 0.5, 0)
		)
		comparator <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = c(0.5, 0, 1, 0.5)
		)

		result <- PatientLevelCausalEffect:::generatePseudoPopulation(
			data = plceData,
			outcomeId = 30L,
			targetOutcomeModel = target$model,
			comparatorOutcomeModel = comparator$model
		)

		testthat::expect_identical(
			object = result$pseudoOutcome,
			expected = c(-1, -1, 1, 1)
		)
	}
)

testthat::test_that(
	desc = "generatePseudoPopulation validates data and outcome-model adapters",
	code = {
		plceData <- makePseudoPopulationData()
		withr::defer(expr = Andromeda::close(plceData))
		target <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.4, 4L)
		)
		comparator <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.6, 4L)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::generatePseudoPopulation(
				data = list(),
				outcomeId = 30L,
				targetOutcomeModel = target$model,
				comparatorOutcomeModel = comparator$model
			),
			regexp = "PlceData"
		)
		for (invalidOutcomeId in c(0L, 999L)) {
			testthat::expect_error(
				object = PatientLevelCausalEffect:::generatePseudoPopulation(
					data = plceData,
					outcomeId = invalidOutcomeId,
					targetOutcomeModel = target$model,
					comparatorOutcomeModel = comparator$model
				),
				regexp = "outcomeId"
			)
		}
		closedData <- makePseudoPopulationData()
		Andromeda::close(closedData)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::generatePseudoPopulation(
				data = closedData,
				outcomeId = 30L,
				targetOutcomeModel = target$model,
				comparatorOutcomeModel = comparator$model
			)
		)
		fakeGlmnetModel <- makePseudoPopulationOutcomeModel(
			modelClass = "GlmnetOutcomeModel",
			predictions = rep(0.4, 4L)
		)$model
		for (invalidModel in list(
			structure(list(), class = "plpModel"),
			structure(list(), class = "cyclopsFit"),
			fakeGlmnetModel
		)) {
			testthat::expect_error(
				object = PatientLevelCausalEffect:::generatePseudoPopulation(
					data = plceData,
					outcomeId = 30L,
					targetOutcomeModel = invalidModel,
					comparatorOutcomeModel = comparator$model
				),
				regexp = "targetOutcomeModel must inherit from PlpOutcomeModel"
			)
			testthat::expect_error(
				object = PatientLevelCausalEffect:::generatePseudoPopulation(
					data = plceData,
					outcomeId = 30L,
					targetOutcomeModel = target$model,
					comparatorOutcomeModel = invalidModel
				),
				regexp = "comparatorOutcomeModel must inherit from PlpOutcomeModel"
			)
		}
		unfitted <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.4, 4L),
			fitted = FALSE
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::generatePseudoPopulation(
				data = plceData,
				outcomeId = 30L,
				targetOutcomeModel = unfitted$model,
				comparatorOutcomeModel = comparator$model
			),
			regexp = "Call fit"
		)
		continuous <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.4, 4L),
			outcomeType = "continuous"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::generatePseudoPopulation(
				data = plceData,
				outcomeId = 30L,
				targetOutcomeModel = continuous$model,
				comparatorOutcomeModel = comparator$model
			),
			regexp = "binary"
		)
		nonbinaryPlp <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.4, 4L),
			outcomeType = "survival"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::generatePseudoPopulation(
				data = plceData,
				outcomeId = 30L,
				targetOutcomeModel = nonbinaryPlp$model,
				comparatorOutcomeModel = comparator$model
			),
			regexp = "binary"
		)
	}
)

testthat::test_that(
	desc = "generatePseudoPopulation validates and propagates prediction failures",
	code = {
		plceData <- makePseudoPopulationData()
		withr::defer(expr = Andromeda::close(plceData))
		comparator <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.6, 4L)
		)
		invalidPredictions <- list(
			"not numeric",
			matrix(data = rep(0.4, 4L), ncol = 1L),
			c(0.4, 0.4),
			c(NA_real_, 0.4, 0.4, 0.4),
			c(Inf, 0.4, 0.4, 0.4),
			c(-0.1, 0.4, 0.4, 0.4),
			c(1.1, 0.4, 0.4, 0.4)
		)
		for (predictions in invalidPredictions) {
			target <- makePseudoPopulationOutcomeModel(
				modelClass = "PlpOutcomeModel",
				predictions = predictions
			)
			testthat::expect_error(
				object = PatientLevelCausalEffect:::generatePseudoPopulation(
					data = plceData,
					outcomeId = 30L,
					targetOutcomeModel = target$model,
					comparatorOutcomeModel = comparator$model
				),
				regexp = "predictions|probabilities"
			)
		}
		target <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.4, 4L)
		)
		target$model$predict <- function(data, population) {
			rlang::abort("Feature schema mismatch.")
		}
		testthat::expect_error(
			object = PatientLevelCausalEffect:::generatePseudoPopulation(
				data = plceData,
				outcomeId = 30L,
				targetOutcomeModel = target$model,
				comparatorOutcomeModel = comparator$model
			),
			regexp = "Feature schema mismatch"
		)
		target <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.4, 4L)
		)
		comparator$model$predict <- function(data, population) {
			rlang::abort("Comparator prediction failed.")
		}
		testthat::expect_error(
			object = PatientLevelCausalEffect:::generatePseudoPopulation(
				data = plceData,
				outcomeId = 30L,
				targetOutcomeModel = target$model,
				comparatorOutcomeModel = comparator$model
			),
			regexp = "Comparator prediction failed"
		)
	}
)

testthat::test_that(
	desc = "generatePseudoPopulation propagates training-population derivation failures",
	code = {
		plceData <- makePseudoPopulationData()
		withr::defer(expr = Andromeda::close(plceData))
		studySettings <- plceData@studySettings
		studySettings$includeAllOutcomes <- FALSE
		studySettings$minTimeAtRisk <- 100L
		plceData@studySettings <- studySettings
		target <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.4, 4L)
		)
		comparator <- makePseudoPopulationOutcomeModel(
			modelClass = "PlpOutcomeModel",
			predictions = rep(0.6, 4L)
		)

		testthat::expect_error(
			object = PatientLevelCausalEffect:::generatePseudoPopulation(
				data = plceData,
				outcomeId = 30L,
				targetOutcomeModel = target$model,
				comparatorOutcomeModel = comparator$model
			),
			regexp = "No eligible training rows remain"
		)
		testthat::expect_length(object = target$callState$calls, n = 0L)
		testthat::expect_length(object = comparator$callState$calls, n = 0L)
	}
)
