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
		cateData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(cateData))

		result <- toSparseMatrix(data = cateData)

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
		cateData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(cateData))
		population <- data.frame(
			rowId = c(3, 1),
			outcomeCount = c(0L, 1L)
		)

		result <- toSparseMatrix(data = cateData, population = population)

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
		cateData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(cateData))
		covariates <- PatientLevelCausalEffect:::collectTable(cateData$covariates)
		cateData$covariates <- covariates[0, , drop = FALSE]

		result <- toSparseMatrix(data = cateData)

		testthat::expect_equal(object = dim(result$dataMatrix), expected = c(3L, 3L))
		testthat::expect_equal(
			object = as.matrix(result$dataMatrix),
			expected = matrix(data = 0, nrow = 3L, ncol = 3L)
		)
		covariateRef <- PatientLevelCausalEffect:::collectTable(cateData$covariateRef)
		cateData$covariateRef <- covariateRef[0, , drop = FALSE]
		result <- toSparseMatrix(data = cateData)
		testthat::expect_equal(object = dim(result$dataMatrix), expected = c(3L, 0L))
		testthat::expect_equal(object = nrow(result$covariateMap), expected = 0L)
		testthat::expect_equal(object = nrow(result$covariateRef), expected = 0L)
		invalidCovariates <- covariates[0, , drop = FALSE]
		invalidCovariates$rowId <- character()
		cateData$covariates <- invalidCovariates
		testthat::expect_error(
			object = toSparseMatrix(data = cateData),
			regexp = "covariates\\$rowId must contain"
		)
	}
)

testthat::test_that(
	desc = "toSparseMatrix validates selected rows and covariate values",
	code = {
		cateData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(cateData))
		testthat::expect_error(
			object = toSparseMatrix(data = cateData, population = data.frame(id = 1)),
			regexp = "population must be a data.frame containing rowId"
		)
		testthat::expect_error(
			object = toSparseMatrix(
				data = cateData,
				population = data.frame(rowId = c(1, 1))
			),
			regexp = "population\\$rowId must be nonempty finite, unique"
		)
		testthat::expect_error(
			object = toSparseMatrix(
				data = cateData,
				population = data.frame(rowId = 99)
			),
			regexp = "population\\$rowId must reference rows in data"
		)
		covariates <- PatientLevelCausalEffect:::collectTable(cateData$covariates)
		covariates$covariateValue[1] <- NA_real_
		cateData$covariates <- covariates
		testthat::expect_error(
			object = toSparseMatrix(data = cateData),
			regexp = "covariates\\$covariateValue must contain finite numeric values"
		)
	}
)

testthat::test_that(
	desc = "toSparseMatrix rejects temporal covariate data",
	code = {
		cateData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(cateData))
		testthat::local_mocked_bindings(
			isTemporalCovariateData = function(x) TRUE,
			.package = "FeatureExtraction"
		)

		testthat::expect_error(
			object = toSparseMatrix(data = cateData),
			regexp = "data must contain non-temporal, non-aggregated covariates"
		)
	}
)

testthat::test_that(
	desc = "toSparseMatrix requires covariate reference coverage and is non-mutating",
	code = {
		cateData <- makeSparseMatrixData()
		withr::defer(expr = Andromeda::close(cateData))
		originalPopulation <- PatientLevelCausalEffect:::collectTable(cateData@population)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(cateData@outcomes)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(cateData$covariates)
		originalCovariateRef <- PatientLevelCausalEffect:::collectTable(cateData$covariateRef)
		attr(cateData, "metaData") <- list(source = "test")
		originalMetadata <- attr(cateData, "metaData")

		toSparseMatrix(data = cateData)

		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(cateData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(cateData@outcomes),
			expected = originalOutcomes
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(cateData$covariates),
			expected = originalCovariates
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(cateData$covariateRef),
			expected = originalCovariateRef
		)
		testthat::expect_identical(
			object = attr(cateData, "metaData"),
			expected = originalMetadata
		)
		testthat::expect_true(object = Andromeda::isValidAndromeda(cateData))

		covariates <- PatientLevelCausalEffect:::collectTable(cateData$covariates)
		covariates$covariateId[1] <- 999
		cateData$covariates <- covariates
		testthat::expect_error(
			object = toSparseMatrix(data = cateData),
			regexp = "covariates\\$covariateId must occur in covariateRef\\$covariateId"
		)
	}
)
