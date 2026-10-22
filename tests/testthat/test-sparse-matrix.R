makeSparseMatrixData <- function() {
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateData$covariates <- data.frame(
		rowId = c(1, 1, 2, 2),
		covariateId = c(20, 10, 20, 20),
		covariateValue = c(2, 1, 3, 4)
	)
	covariateData$covariateRef <- data.frame(
		covariateId = c(20, 10, 30),
		covariateName = c("Twenty", "Ten", "Thirty"),
		analysisId = c(1, 1, 1),
		conceptId = c(20, 10, 30)
	)
	population <- data.frame(
		rowId = c(1, 2, 3),
		subjectId = c(101, 102, 103),
		treatment = c(1L, 0L, 1L),
		cohortDefinitionId = c(10, 20, 10),
		indexDate = as.Date(rep("2020-01-01", 3)),
		cohortEndDate = as.Date(rep("2020-01-20", 3)),
		observationPeriodStartDate = as.Date(rep("2019-01-01", 3)),
		observationPeriodEndDate = as.Date(rep("2020-01-31", 3)),
		followUpEndDate = as.Date(rep("2020-01-20", 3))
	)
	PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData,
		population = population,
		outcomes = makeOutcomes(),
		studySettings = makeStudySettings()
	)
}

testthat::test_that(
	desc = "toSparseMatrix uses the complete ordered covariate schema",
	code = {
		plceData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(plceData))

		result <- toSparseMatrix(data = plceData)

		testthat::expect_s4_class(object = result$dataMatrix, class = "dgCMatrix")
		testthat::expect_identical(
			object = result$population$rowId,
			expected = c(1, 2, 3)
		)
		testthat::expect_identical(
			object = result$covariateMap,
			expected = data.frame(
				covariateId = c(10, 20, 30),
				columnId = 1:3
			)
		)
		testthat::expect_identical(
			object = result$covariateRef$covariateId,
			expected = c(10, 20, 30)
		)
		testthat::expect_equal(
			object = as.matrix(result$dataMatrix),
			expected = matrix(
				data = c(1, 2, 0, 0, 7, 0, 0, 0, 0),
				nrow = 3L,
				byrow = TRUE
			)
		)
	}
)

testthat::test_that(
	desc = "toSparseMatrix preserves supplied population order",
	code = {
		plceData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(plceData))
		population <- data.frame(
			rowId = c(3, 1),
			outcomeCount = c(0L, 1L)
		)

		result <- toSparseMatrix(data = plceData, population = population)

		testthat::expect_identical(object = result$population, expected = population)
		testthat::expect_equal(
			object = as.matrix(result$dataMatrix),
			expected = matrix(
				data = c(0, 0, 0, 1, 2, 0),
				nrow = 2L,
				byrow = TRUE
			)
		)
	}
)

testthat::test_that(
	desc = "toSparseMatrix supports covariate-free data",
	code = {
		plceData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(plceData))
		covariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		plceData$covariates <- covariates[0, , drop = FALSE]

		result <- toSparseMatrix(data = plceData)

		testthat::expect_equal(object = dim(result$dataMatrix), expected = c(3L, 3L))
		testthat::expect_equal(
			object = as.matrix(result$dataMatrix),
			expected = matrix(data = 0, nrow = 3L, ncol = 3L)
		)
		covariateRef <- PatientLevelCausalEffect:::collectTable(plceData$covariateRef)
		plceData$covariateRef <- covariateRef[0, , drop = FALSE]
		result <- toSparseMatrix(data = plceData)
		testthat::expect_equal(object = dim(result$dataMatrix), expected = c(3L, 0L))
		testthat::expect_equal(object = nrow(result$covariateMap), expected = 0L)
		testthat::expect_equal(object = nrow(result$covariateRef), expected = 0L)
		invalidCovariates <- covariates[0, , drop = FALSE]
		invalidCovariates$rowId <- character()
		plceData$covariates <- invalidCovariates
		testthat::expect_error(
			object = toSparseMatrix(data = plceData),
			regexp = "covariates\\$rowId must contain"
		)
	}
)

testthat::test_that(
	desc = "toSparseMatrix validates selected rows and covariate values",
	code = {
		plceData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(plceData))
		testthat::expect_error(
			object = toSparseMatrix(data = plceData, population = data.frame(id = 1)),
			regexp = "population must be a data.frame containing rowId"
		)
		testthat::expect_error(
			object = toSparseMatrix(
				data = plceData,
				population = data.frame(rowId = c(1, 1))
			),
			regexp = "population\\$rowId must be nonempty finite, unique"
		)
		testthat::expect_error(
			object = toSparseMatrix(
				data = plceData,
				population = data.frame(rowId = 99)
			),
			regexp = "population\\$rowId must reference rows in data"
		)
		covariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		covariates$covariateValue[1] <- NA_real_
		plceData$covariates <- covariates
		testthat::expect_error(
			object = toSparseMatrix(data = plceData),
			regexp = "covariates\\$covariateValue must contain finite numeric values"
		)
	}
)

testthat::test_that(
	desc = "toSparseMatrix rejects temporal covariate data",
	code = {
		plceData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(plceData))
		testthat::local_mocked_bindings(
			isTemporalCovariateData = function(x) TRUE,
			.package = "FeatureExtraction"
		)

		testthat::expect_error(
			object = toSparseMatrix(data = plceData),
			regexp = "data must contain non-temporal, non-aggregated covariates"
		)
	}
)

testthat::test_that(
	desc = "toSparseMatrix requires covariate reference coverage and is non-mutating",
	code = {
		plceData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(plceData))
		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(plceData@outcomes)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		originalCovariateRef <- PatientLevelCausalEffect:::collectTable(plceData$covariateRef)
		attr(plceData, "metaData") <- list(source = "test")
		originalMetadata <- attr(plceData, "metaData")

		toSparseMatrix(data = plceData)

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
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$covariateRef),
			expected = originalCovariateRef
		)
		testthat::expect_identical(
			object = attr(plceData, "metaData"),
			expected = originalMetadata
		)
		testthat::expect_true(object = Andromeda::isValidAndromeda(plceData))

		covariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		covariates$covariateId[1] <- 999
		plceData$covariates <- covariates
		testthat::expect_error(
			object = toSparseMatrix(data = plceData),
			regexp = "covariates\\$covariateId must occur in covariateRef\\$covariateId"
		)
	}
)
