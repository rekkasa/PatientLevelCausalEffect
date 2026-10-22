makeTrainingStudySettings <- function(
	includeAllOutcomes = TRUE,
	requireTimeAtRisk = TRUE,
	minTimeAtRisk = 1L,
	removeSubjectsWithPriorOutcome = FALSE,
	priorOutcomeLookback = 5L,
	riskWindowStart = 1L,
	riskWindowEnd = 10L
) {
	createPlceStudySettings(
		targetId = 10L,
		comparatorId = 20L,
		outcomeIds = c(30L, 40L),
		riskWindowStart = riskWindowStart,
		riskWindowEnd = riskWindowEnd,
		includeAllOutcomes = includeAllOutcomes,
		requireTimeAtRisk = requireTimeAtRisk,
		minTimeAtRisk = minTimeAtRisk,
		removeSubjectsWithPriorOutcome = removeSubjectsWithPriorOutcome,
		priorOutcomeLookback = priorOutcomeLookback
	)
}

makeTrainingPopulation <- function() {
	tibble::tibble(
		rowId = c(1, 2, 3, 4, 5, 6),
		subjectId = c(101, 102, 103, 104, 105, 106),
		treatment = c(1L, 0L, 1L, 0L, 1L, 0L),
		cohortDefinitionId = c(10, 20, 10, 20, 10, 20),
		indexDate = as.Date(rep("2020-01-01", 6)),
		cohortEndDate = as.Date(c(
			"2020-01-31", "2020-01-31", "2020-01-02", "2020-01-31",
			"2020-01-02", "2020-01-31"
		)),
		observationPeriodStartDate = as.Date(rep("2019-01-01", 6)),
		observationPeriodEndDate = as.Date(rep("2020-01-31", 6)),
		followUpEndDate = as.Date(c(
			"2020-01-31", "2020-01-31", "2020-01-02", "2020-01-31",
			"2020-01-02", "2020-01-31"
		))
	)
}

makeTrainingOutcomes <- function() {
	tibble::tibble(
		rowId = c(1, 1, 2, 3, 4, 4, 5, 6),
		outcomeId = c(30, 30, 30, 30, 30, 30, 40, 30),
		outcomeDate = as.Date(c(
			"2020-01-06", "2020-01-08", "2020-01-11", "2020-01-02",
			"2019-12-29", "2020-01-05", "2020-01-06", "2020-01-13"
		)),
		daysToEvent = c(5L, 7L, 10L, 1L, -3L, 4L, 5L, 12L)
	)
}

makeTrainingPlceData <- function(
	studySettings = makeTrainingStudySettings(),
	population = makeTrainingPopulation(),
	outcomes = makeTrainingOutcomes()
) {
	covariateData <- makeCovariateData()
	PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData,
		population = population,
		outcomes = outcomes,
		studySettings = studySettings
	)
}

testthat::test_that(
	desc = "training population applies outcome windows and censoring",
	code = {
		plceData <- makeTrainingPlceData()
		withr::defer(expr = Andromeda::close(plceData))
		trainingPopulation <- PatientLevelCausalEffect:::deriveTrainingPopulation(
			data = plceData,
			outcomeId = 30L
		)
		expected <- data.frame(
			rowId = c(1, 2, 3, 4, 6),
			treatment = c(1L, 0L, 1L, 0L, 0L),
			outcomeCount = c(1L, 1L, 1L, 1L, 0L),
			timeAtRisk = c(10L, 10L, 1L, 10L, 10L),
			daysToEvent = c(5L, 10L, 1L, 4L, NA_integer_),
			survivalTime = c(5L, 10L, 1L, 4L, 10L)
		)
		testthat::expect_identical(
			object = trainingPopulation,
			expected = expected
		)
		testthat::expect_true(object = Andromeda::isAndromeda(plceData))
	}
)

testthat::test_that(
	desc = "prior outcomes use the strict PLP lookback boundary",
	code = {
		settings <- makeTrainingStudySettings(
			removeSubjectsWithPriorOutcome = TRUE,
			priorOutcomeLookback = 5L
		)
		plceData <- makeTrainingPlceData(studySettings = settings)
		withr::defer(expr = Andromeda::close(plceData))
		trainingPopulation <- PatientLevelCausalEffect:::deriveTrainingPopulation(
			data = plceData,
			outcomeId = 30L
		)
		testthat::expect_false(object = 4 %in% trainingPopulation$rowId)

		boundaryOutcomes <- makeTrainingOutcomes()
		boundaryRow <- which(boundaryOutcomes$rowId == 4L)[1]
		boundaryOutcomes$daysToEvent[boundaryRow] <- -5L
		boundaryData <- makeTrainingPlceData(
			studySettings = settings,
			outcomes = boundaryOutcomes
		)
		withr::defer(expr = Andromeda::close(boundaryData))
		boundaryPopulation <- PatientLevelCausalEffect:::deriveTrainingPopulation(
			data = boundaryData,
			outcomeId = 30L
		)
		testthat::expect_true(object = 4 %in% boundaryPopulation$rowId)
	}
)

testthat::test_that(
	desc = "includeAllOutcomes controls short follow-up event retention",
	code = {
		allOutcomesData <- makeTrainingPlceData()
		withr::defer(expr = Andromeda::close(allOutcomesData))
		allOutcomes <- PatientLevelCausalEffect:::deriveTrainingPopulation(
			data = allOutcomesData,
			outcomeId = 30L
		)
		testthat::expect_true(object = 3 %in% allOutcomes$rowId)

		settings <- makeTrainingStudySettings(includeAllOutcomes = FALSE)
		selectedOutcomesData <- makeTrainingPlceData(studySettings = settings)
		withr::defer(expr = Andromeda::close(selectedOutcomesData))
		selectedOutcomes <- PatientLevelCausalEffect:::deriveTrainingPopulation(
			data = selectedOutcomesData,
			outcomeId = 30L
		)
		testthat::expect_false(object = 3 %in% selectedOutcomes$rowId)
	}
)

testthat::test_that(
	desc = "requireTimeAtRisk false retains rows through the risk-window start",
	code = {
		settings <- makeTrainingStudySettings(
			requireTimeAtRisk = FALSE,
			includeAllOutcomes = FALSE,
			minTimeAtRisk = 100L
		)
		plceData <- makeTrainingPlceData(studySettings = settings)
		withr::defer(expr = Andromeda::close(plceData))
		trainingPopulation <- PatientLevelCausalEffect:::deriveTrainingPopulation(
			data = plceData,
			outcomeId = 30L
		)
		testthat::expect_true(object = 3 %in% trainingPopulation$rowId)
		testthat::expect_true(object = 5 %in% trainingPopulation$rowId)
	}
)

testthat::test_that(
	desc = "training population rejects empty or one-class results",
	code = {
		settings <- makeTrainingStudySettings(
			requireTimeAtRisk = TRUE,
			includeAllOutcomes = FALSE,
			minTimeAtRisk = 100L
		)
		plceData <- makeTrainingPlceData(studySettings = settings)
		withr::defer(expr = Andromeda::close(plceData))
		testthat::expect_error(
			object = PatientLevelCausalEffect:::deriveTrainingPopulation(
				data = plceData,
				outcomeId = 30L
			),
			regexp = "No eligible training rows remain"
		)

		trainingPopulation <- data.frame(
			rowId = c(1, 2),
			treatment = c(1L, 0L),
			outcomeCount = c(1L, 1L),
			timeAtRisk = c(10L, 10L),
			daysToEvent = c(5L, 5L),
			survivalTime = c(5L, 5L)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateTrainingPopulation(
				trainingPopulation = trainingPopulation
			),
			regexp = "both outcome classes"
		)
	}
)

testthat::test_that(
	desc = "T-learner validation requires both labels in each arm",
	code = {
		plceData <- makeTrainingPlceData()
		withr::defer(expr = Andromeda::close(plceData))
		trainingPopulation <- PatientLevelCausalEffect:::deriveTrainingPopulation(
			data = plceData,
			outcomeId = 30L
		)
		trainingPopulation$outcomeCount[
			trainingPopulation$treatment == 1L
		] <- 1L
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateTreatmentArmOutcomes(
				trainingPopulation = trainingPopulation
			),
			regexp = "Each treatment arm.*both outcome classes"
		)
	}
)

testthat::test_that(
	desc = "training validation permits selected one-arm populations when requested",
	code = {
		oneArmPopulation <- data.frame(
			rowId = c(1, 2),
			treatment = c(1L, 1L),
			outcomeCount = c(1L, 0L),
			timeAtRisk = c(10L, 10L),
			daysToEvent = c(5L, NA_integer_),
			survivalTime = c(5L, 10L)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateTrainingPopulation(
				trainingPopulation = oneArmPopulation
			),
			regexp = "both treatment arms"
		)
		testthat::expect_invisible(
			PatientLevelCausalEffect:::validateTrainingPopulation(
				trainingPopulation = oneArmPopulation,
				requireBothTreatmentArms = FALSE
			)
		)
		oneArmPopulation$outcomeCount[] <- 1L
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateTrainingPopulation(
				trainingPopulation = oneArmPopulation,
				requireBothTreatmentArms = FALSE
			),
			regexp = "both outcome classes"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateTrainingPopulation(
				trainingPopulation = oneArmPopulation,
				requireBothTreatmentArms = 1L
			),
			regexp = "requireBothTreatmentArms"
		)
	}
)

testthat::test_that(
	desc = "training population rejects invalid follow-up dates",
	code = {
		population <- makeTrainingPopulation()
		population$followUpEndDate[1] <- NA
		plceData <- makeTrainingPlceData(population = population)
		withr::defer(expr = Andromeda::close(plceData))
		testthat::expect_error(
			object = PatientLevelCausalEffect:::deriveTrainingPopulation(
				data = plceData,
				outcomeId = 30L
			),
			regexp = "followUpEndDate.*Date"
		)
	}
)
