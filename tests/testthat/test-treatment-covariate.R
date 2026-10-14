makeTreatmentCovariateData <- function(treatment = c(1L, 0L)) {
	population <- makePopulation()
	population$treatment <- treatment
	OmopCate:::newCateData(
		covariateData = makeCovariateData(),
		population = population,
		outcomes = makeOutcomes(),
		studySettings = makeStudySettings()
	)
}

makeExtendedTreatmentCovariateData <- function() {
	covariateData <- makeCovariateData()
	covariateRef <- dplyr::collect(covariateData$covariateRef)
	covariateRef$valueAsConceptId <- numeric(nrow(covariateRef))
	covariateRef$collisions <- numeric(nrow(covariateRef))
	covariateData$covariateRef <- covariateRef
	population <- makePopulation()
	OmopCate:::newCateData(
		covariateData = covariateData,
		population = population,
		outcomes = makeOutcomes(),
		studySettings = makeStudySettings()
	)
}

collectTreatmentTables <- function(data) {
	list(
		covariates = as.data.frame(dplyr::collect(data$covariates)),
		covariateRef = as.data.frame(dplyr::collect(data$covariateRef)),
		analysisRef = as.data.frame(dplyr::collect(data$analysisRef))
	)
}

expectTreatmentCovariateRollback <- function(failureIndex) {
	cateData <- makeTreatmentCovariateData()
	on.exit(Andromeda::close(cateData), add = TRUE)
	originalTables <- collectTreatmentTables(data = cateData)
	originalAppendToTable <- Andromeda::appendToTable
	writeCount <- 0L
	testthat::local_mocked_bindings(
		appendToTable = function(tbl, data) {
			writeCount <<- writeCount + 1L
			if (writeCount == failureIndex) {
				stop("simulated write failure")
			}
			originalAppendToTable(tbl = tbl, data = data)
		},
		.package = "Andromeda"
	)

	testthat::expect_error(
		object = OmopCate:::addTreatmentAsCovariate(data = cateData),
		regexp = "simulated write failure"
	)
	testthat::expect_identical(
		object = collectTreatmentTables(data = cateData),
		expected = originalTables
	)
	testthat::expect_silent(object = dplyr::collect(cateData$covariates))
}

testthat::test_that(
	desc = "addTreatmentAsCovariate adds sparse treatment data and metadata",
	code = {
		cateData <- makeTreatmentCovariateData()
		withr::defer(expr = Andromeda::close(cateData))
		originalTables <- collectTreatmentTables(data = cateData)
		originalPopulation <- dplyr::collect(cateData@population)
		originalOutcomes <- dplyr::collect(cateData@outcomes)
		originalSettings <- cateData@studySettings
		originalMetadata <- attr(cateData, "metaData")

		result <- OmopCate:::addTreatmentAsCovariate(data = cateData)
		tables <- collectTreatmentTables(data = cateData)
		treatmentRows <- tables$covariates[
			tables$covariates$covariateId == 999,
			,
			drop = FALSE
		]
		rownames(treatmentRows) <- NULL

		testthat::expect_identical(object = result, expected = cateData)
		testthat::expect_equal(
			object = treatmentRows,
			expected = data.frame(
				rowId = 1,
				covariateId = 999,
				covariateValue = 1
			)
		)
		testthat::expect_identical(
			object = tables$covariates[tables$covariates$covariateId != 999, ],
			expected = originalTables$covariates
		)
		testthat::expect_equal(
			object = tables$covariateRef,
			expected = data.frame(
				covariateId = 999,
				covariateName = "Treatment",
				analysisId = 999,
				conceptId = 0
			)
		)
		testthat::expect_equal(
			object = tables$analysisRef,
			expected = data.frame(
				analysisId = 999,
				analysisName = "Treatment",
				domainId = "Treatment",
				startDay = 0,
				endDay = 0,
				isBinary = "Y",
				missingMeansZero = "Y"
			)
		)
		testthat::expect_identical(
			object = dplyr::collect(cateData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = dplyr::collect(cateData@outcomes),
			expected = originalOutcomes
		)
		testthat::expect_identical(
			object = cateData@studySettings,
			expected = originalSettings
		)
		testthat::expect_identical(
			object = attr(cateData, "metaData"),
			expected = originalMetadata
		)
		testthat::expect_silent(object = dplyr::collect(cateData$covariates))
	}
)

testthat::test_that(
	desc = "addTreatmentAsCovariate preserves FeatureExtraction reference extensions",
	code = {
		cateData <- makeExtendedTreatmentCovariateData()
		withr::defer(expr = Andromeda::close(cateData))

		OmopCate:::addTreatmentAsCovariate(data = cateData)
		covariateRef <- collectTreatmentTables(data = cateData)$covariateRef
		treatmentRow <- covariateRef[
			covariateRef$covariateId == 999,
			,
			drop = FALSE
		]
		rownames(treatmentRow) <- NULL

		testthat::expect_identical(
			object = names(treatmentRow),
			expected = c(
				"covariateId", "covariateName", "analysisId", "conceptId",
				"valueAsConceptId", "collisions"
			)
		)
		testthat::expect_equal(
			object = treatmentRow,
			expected = data.frame(
				covariateId = 999,
				covariateName = "Treatment",
				analysisId = 999,
				conceptId = 0,
				valueAsConceptId = NA_real_,
				collisions = NA_real_
			)
		)
	}
)

testthat::test_that(
	desc = "addTreatmentAsCovariate handles one-arm populations",
	code = {
		allZeroData <- makeTreatmentCovariateData(treatment = c(0L, 0L))
		withr::defer(expr = Andromeda::close(allZeroData))
		OmopCate:::addTreatmentAsCovariate(data = allZeroData)
		allZeroTables <- collectTreatmentTables(data = allZeroData)
		testthat::expect_length(
			object = allZeroTables$covariates$covariateId[
				allZeroTables$covariates$covariateId == 999
			],
			n = 0L
		)
		testthat::expect_equal(object = nrow(allZeroTables$covariateRef), expected = 1L)
		testthat::expect_equal(object = nrow(allZeroTables$analysisRef), expected = 1L)

		allOneData <- makeTreatmentCovariateData(treatment = c(1L, 1L))
		withr::defer(expr = Andromeda::close(allOneData))
		OmopCate:::addTreatmentAsCovariate(data = allOneData)
		allOneCovariates <- collectTreatmentTables(data = allOneData)$covariates
		allOneRows <- allOneCovariates[
			allOneCovariates$covariateId == 999,
			,
			drop = FALSE
		]
		testthat::expect_equal(
			object = allOneRows$rowId,
			expected = c(1, 2)
		)
		testthat::expect_true(object = all(allOneRows$covariateValue == 1))
	}
)

testthat::test_that(
	desc = "addTreatmentAsCovariate derives sparse rows from population row IDs",
	code = {
		cateData <- makeTreatmentCovariateData()
		withr::defer(expr = Andromeda::close(cateData))
		population <- dplyr::collect(cateData@population)[c(2, 1), ]
		population$treatment <- c(0L, 1L)
		cateData@population <- population

		OmopCate:::addTreatmentAsCovariate(data = cateData)
		covariates <- collectTreatmentTables(data = cateData)$covariates
		treatmentRows <- covariates[
			covariates$covariateId == 999,
			,
			drop = FALSE
		]
		testthat::expect_equal(object = treatmentRows$rowId, expected = 1)
	}
)

testthat::test_that(
	desc = "addTreatmentAsCovariate rejects invalid input without mutation",
	code = {
		testthat::expect_error(
			object = OmopCate:::addTreatmentAsCovariate(data = data.frame()),
			regexp = "CateData"
		)

		invalidCases <- list(
			malformedAnalysisRef = function(data) {
				data$analysisRef <- data.frame(analysisId = numeric())
				data
			},
			invalidTreatment = function(data) {
				population <- dplyr::collect(data@population)
				population$treatment[1] <- 2L
				data@population <- population
				data
			},
			duplicatePopulationId = function(data) {
				population <- dplyr::collect(data@population)
				population$rowId[2] <- population$rowId[1]
				data@population <- population
				data
			},
			unmatchedCovariateId = function(data) {
				covariates <- dplyr::collect(data$covariates)
				covariates$rowId[1] <- 999
				data$covariates <- covariates
				data
			}
		)
		for (invalidCase in invalidCases) {
			cateData <- makeTreatmentCovariateData()
			withr::defer(expr = Andromeda::close(cateData))
			cateData <- invalidCase(cateData)
			originalTables <- collectTreatmentTables(data = cateData)
			testthat::expect_error(
				object = OmopCate:::addTreatmentAsCovariate(data = cateData)
			)
			testthat::expect_identical(
				object = collectTreatmentTables(data = cateData),
				expected = originalTables
			)
		}

		closedData <- makeTreatmentCovariateData()
		Andromeda::close(closedData)
		testthat::expect_error(
			object = OmopCate:::addTreatmentAsCovariate(data = closedData)
		)
	}
)

testthat::test_that(
	desc = "addTreatmentAsCovariate rejects treatment identifier and metadata collisions",
	code = {
		collisionCases <- list(
			covariates = function(data) {
				covariates <- dplyr::collect(data$covariates)
				covariates$covariateId[1] <- 999
				data$covariates <- covariates
				data
			},
			covariateRefId = function(data) {
				data$covariateRef <- data.frame(
					covariateId = 999,
					covariateName = "Other",
					analysisId = 1,
					conceptId = 0
				)
				data
			},
			covariateRefAnalysis = function(data) {
				data$covariateRef <- data.frame(
					covariateId = 1,
					covariateName = "Other",
					analysisId = 999,
					conceptId = 0
				)
				data
			},
			analysisRefId = function(data) {
				data$analysisRef <- data.frame(
					analysisId = 999,
					analysisName = "Other",
					domainId = "Other",
					startDay = 0,
					endDay = 0,
					isBinary = "Y",
					missingMeansZero = "Y"
				)
				data
			},
			covariateRefName = function(data) {
				data$covariateRef <- data.frame(
					covariateId = 1,
					covariateName = "Treatment",
					analysisId = 1,
					conceptId = 0
				)
				data
			},
			analysisRefName = function(data) {
				data$analysisRef <- data.frame(
					analysisId = 1,
					analysisName = "Treatment",
					domainId = "Other",
					startDay = 0,
					endDay = 0,
					isBinary = "Y",
					missingMeansZero = "Y"
				)
				data
			}
		)
		for (collisionCase in collisionCases) {
			cateData <- makeTreatmentCovariateData()
			withr::defer(expr = Andromeda::close(cateData))
			cateData <- collisionCase(cateData)
			originalTables <- collectTreatmentTables(data = cateData)
			testthat::expect_error(
				object = OmopCate:::addTreatmentAsCovariate(data = cateData),
				regexp = "Treatment covariate metadata or identifiers already exist"
			)
			testthat::expect_identical(
				object = collectTreatmentTables(data = cateData),
				expected = originalTables
			)
		}
	}
)

testthat::test_that(
	desc = "addTreatmentAsCovariate rejects repeated calls without mutation",
	code = {
		cateData <- makeTreatmentCovariateData()
		withr::defer(expr = Andromeda::close(cateData))
		OmopCate:::addTreatmentAsCovariate(data = cateData)
		originalTables <- collectTreatmentTables(data = cateData)

		testthat::expect_error(
			object = OmopCate:::addTreatmentAsCovariate(data = cateData),
			regexp = "Treatment covariate metadata or identifiers already exist"
		)
		testthat::expect_identical(
			object = collectTreatmentTables(data = cateData),
			expected = originalTables
		)
	}
)

testthat::test_that(
	desc = "addTreatmentAsCovariate rolls back each failed table update",
	code = {
		expectTreatmentCovariateRollback(failureIndex = 1L)
		expectTreatmentCovariateRollback(failureIndex = 2L)
		expectTreatmentCovariateRollback(failureIndex = 3L)
	}
)
