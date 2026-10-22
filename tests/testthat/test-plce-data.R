testthat::test_that(
	desc = "newPlceData preserves numeric identifiers through Andromeda",
	code = {
		covariateData <- makeCovariateData()
		withr::defer(expr = Andromeda::close(covariateData))
		population <- makePopulation()
		outcomes <- makeOutcomes()
		plceData <- PatientLevelCausalEffect:::newPlceData(
			covariateData = covariateData,
			population = population,
			outcomes = outcomes,
			studySettings = makeStudySettings()
		)

		testthat::expect_s4_class(
			object = plceData,
			class = "PlceData"
		)
		testthat::expect_s4_class(
			object = plceData,
			class = "CovariateData"
		)
		testthat::expect_identical(
			object = dplyr::collect(plceData@population)$rowId,
			expected = population$rowId
		)
		testthat::expect_identical(
			object = dplyr::collect(plceData@outcomes)$outcomeId,
			expected = outcomes$outcomeId
		)
		testthat::expect_identical(
			object = dplyr::collect(plceData$covariates)$covariateId,
			expected = c(101, 102)
		)
	}
)

testthat::test_that(
	desc = "newPlceData rejects malformed numeric identifiers",
	code = {
		invalidValues <- list(NA_real_, 1.5, Inf)
		purrr::walk(
			.x = invalidValues,
			.f = function(value) {
				covariateData <- makeCovariateData()
				population <- makePopulation()
				population$rowId[1] <- value
				testthat::expect_error(
					object = PatientLevelCausalEffect:::newPlceData(
						covariateData = covariateData,
						population = population,
						outcomes = makeOutcomes(),
						studySettings = makeStudySettings()
					),
					regexp = "population\\$rowId must contain"
				)
			}
		)
		covariateData <- makeCovariateData()
		population <- makePopulation()
		population$subjectId <- bit64::as.integer64(c(101, 102))
		testthat::expect_error(
			object = PatientLevelCausalEffect:::newPlceData(
				covariateData = covariateData,
				population = population,
				outcomes = makeOutcomes(),
				studySettings = makeStudySettings()
			),
			regexp = "population\\$subjectId must contain"
		)
	}
)

testthat::test_that(
	desc = "newPlceData enforces identifier domains and treatment coding",
	code = {
		duplicatePopulation <- dplyr::bind_rows(
			makePopulation(),
			makePopulation()[1, ]
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::newPlceData(
				covariateData = makeCovariateData(),
				population = duplicatePopulation,
				outcomes = makeOutcomes(),
				studySettings = makeStudySettings()
			),
			regexp = "population\\$rowId must be unique"
		)
		invalidTreatment <- makePopulation()
		invalidTreatment$treatment[1] <- 2L
		testthat::expect_error(
			object = PatientLevelCausalEffect:::newPlceData(
				covariateData = makeCovariateData(),
				population = invalidTreatment,
				outcomes = makeOutcomes(),
				studySettings = makeStudySettings()
			),
			regexp = "population\\$treatment"
		)
		invalidOutcomes <- makeOutcomes()
		invalidOutcomes$outcomeId <- 99
		testthat::expect_error(
			object = PatientLevelCausalEffect:::newPlceData(
				covariateData = makeCovariateData(),
				population = makePopulation(),
				outcomes = invalidOutcomes,
				studySettings = makeStudySettings()
			),
			regexp = "outcomes\\$outcomeId"
		)
		invalidOutcomeRows <- makeOutcomes()
		invalidOutcomeRows$rowId <- 99
		testthat::expect_error(
			object = PatientLevelCausalEffect:::newPlceData(
				covariateData = makeCovariateData(),
				population = makePopulation(),
				outcomes = invalidOutcomeRows,
				studySettings = makeStudySettings()
			),
			regexp = "outcomes\\$rowId"
		)
		invalidCovariates <- makeCovariateData()
		invalidCovariateRows <- dplyr::collect(invalidCovariates$covariates)
		invalidCovariateRows$rowId <- c(1, 99)
		invalidCovariates$covariates <- invalidCovariateRows
		testthat::expect_error(
			object = PatientLevelCausalEffect:::newPlceData(
				covariateData = invalidCovariates,
				population = makePopulation(),
				outcomes = makeOutcomes(),
				studySettings = makeStudySettings()
			),
			regexp = "covariates\\$rowId"
		)
	}
)

testthat::test_that(
	desc = "newPlceData closes a partial store after contract failure",
	code = {
		closedState <- new.env(parent = emptyenv())
		closedState$value <- FALSE
		testthat::local_mocked_bindings(
			close = function(x) {
				closedState$value <- TRUE
			},
			.package = "Andromeda"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::newPlceData(
				covariateData = makeCovariateData(),
				population = makePopulation()[, -1],
				outcomes = makeOutcomes(),
				studySettings = makeStudySettings()
			),
			regexp = "population must have columns"
		)
		testthat::expect_true(object = closedState$value)
	}
)
