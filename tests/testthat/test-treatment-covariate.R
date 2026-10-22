makeTreatmentCovariateData <- function(treatment = c(1L, 0L)) {
	population <- makePopulation()
	population$treatment <- treatment
	PatientLevelCausalEffect:::newPlceData(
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
	PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData,
		population = population,
		outcomes = makeOutcomes(),
		studySettings = makeStudySettings()
	)
}

makeBackedTreatmentCovariateData <- function() {
	covariateData <- makeCovariateData()
	covariateData$population <- makePopulation()
	covariateData$outcomes <- makeOutcomes()
	PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData,
		population = covariateData$population,
		outcomes = covariateData$outcomes,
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
	originalCopyAndromeda <- Andromeda::copyAndromeda
	copiedStore <- NULL
	writeCount <- 0L
	testthat::local_mocked_bindings(
		copyAndromeda = function(andromeda) {
			copiedStore <<- originalCopyAndromeda(andromeda = andromeda)
			copiedStore
		},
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
		object = PatientLevelCausalEffect:::addTreatmentAsCovariate(data = cateData),
		regexp = "simulated write failure"
	)
	testthat::expect_identical(
		object = collectTreatmentTables(data = cateData),
		expected = originalTables
	)
	testthat::expect_silent(object = dplyr::collect(cateData$covariates))
	testthat::expect_false(object = Andromeda::isValidAndromeda(copiedStore))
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

		result <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = cateData)
		withr::defer(expr = Andromeda::close(result), priority = "last")
		tables <- collectTreatmentTables(data = result)
		treatmentRows <- tables$covariates[
			tables$covariates$covariateId == 999,
			,
			drop = FALSE
		]
		rownames(treatmentRows) <- NULL

		testthat::expect_s4_class(object = result, class = "PlceData")
		testthat::expect_false(object = identical(result, cateData))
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
		testthat::expect_identical(
			object = attr(result, "metaData"),
			expected = originalMetadata
		)
		testthat::expect_identical(
			object = collectTreatmentTables(data = cateData),
			expected = originalTables
		)
		testthat::expect_silent(object = dplyr::collect(cateData$covariates))
		testthat::expect_silent(object = dplyr::collect(result$covariates))
	}
)

testthat::test_that(
	desc = "addTreatmentAsCovariate preserves FeatureExtraction reference extensions",
	code = {
		cateData <- makeExtendedTreatmentCovariateData()
		withr::defer(expr = Andromeda::close(cateData))

		result <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = cateData)
		withr::defer(expr = Andromeda::close(result), priority = "last")
		covariateRef <- collectTreatmentTables(data = result)$covariateRef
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
	desc = "copyPlceData preserves backed slots and metadata",
	code = {
		cateData <- makeBackedTreatmentCovariateData()
		withr::defer(expr = Andromeda::close(cateData))
		attr(cateData, "metaData") <- list(source = "test")

		result <- PatientLevelCausalEffect:::copyPlceData(data = cateData)
		withr::defer(expr = Andromeda::close(result), priority = "last")

		testthat::expect_s4_class(object = result, class = "PlceData")
		testthat::expect_identical(
			object = dplyr::collect(result@population),
			expected = dplyr::collect(cateData@population)
		)
		testthat::expect_identical(
			object = dplyr::collect(result@outcomes),
			expected = dplyr::collect(cateData@outcomes)
		)
		testthat::expect_identical(
			object = result@studySettings,
			expected = cateData@studySettings
		)
		testthat::expect_identical(
			object = attr(result, "metaData"),
			expected = attr(cateData, "metaData")
		)
	}
)

testthat::test_that(
	desc = "addTreatmentAsCovariate handles one-arm populations",
	code = {
		allZeroData <- makeTreatmentCovariateData(treatment = c(0L, 0L))
		withr::defer(expr = Andromeda::close(allZeroData))
		allZeroResult <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = allZeroData)
		withr::defer(
			expr = Andromeda::close(allZeroResult),
			priority = "last"
		)
		allZeroTables <- collectTreatmentTables(data = allZeroResult)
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
		allOneResult <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = allOneData)
		withr::defer(
			expr = Andromeda::close(allOneResult),
			priority = "last"
		)
		allOneCovariates <- collectTreatmentTables(data = allOneResult)$covariates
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

		result <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = cateData)
		withr::defer(expr = Andromeda::close(result), priority = "last")
		covariates <- collectTreatmentTables(data = result)$covariates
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
			object = PatientLevelCausalEffect:::addTreatmentAsCovariate(data = data.frame()),
			regexp = "PlceData"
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
				object = PatientLevelCausalEffect:::addTreatmentAsCovariate(data = cateData)
			)
			testthat::expect_identical(
				object = collectTreatmentTables(data = cateData),
				expected = originalTables
			)
		}

		closedData <- makeTreatmentCovariateData()
		Andromeda::close(closedData)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::addTreatmentAsCovariate(data = closedData)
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
				object = PatientLevelCausalEffect:::addTreatmentAsCovariate(data = cateData),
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
		originalInputTables <- collectTreatmentTables(data = cateData)
		result <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = cateData)
		withr::defer(expr = Andromeda::close(result), priority = "last")
		originalTables <- collectTreatmentTables(data = result)

		testthat::expect_error(
			object = PatientLevelCausalEffect:::addTreatmentAsCovariate(data = result),
			regexp = "Treatment covariate metadata or identifiers already exist"
		)
		testthat::expect_identical(
			object = collectTreatmentTables(data = result),
			expected = originalTables
		)
		testthat::expect_equal(
			object = collectTreatmentTables(data = cateData),
			expected = originalInputTables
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

testthat::test_that(
	desc = "setTreatment creates non-mutating counterfactual treatment copies",
	code = {
		cateData <- makeTreatmentCovariateData()
		withr::defer(expr = Andromeda::close(cateData))
		preparedData <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = cateData)
		withr::defer(expr = Andromeda::close(preparedData), priority = "last")
		originalPopulation <- dplyr::collect(preparedData@population)
		originalTables <- collectTreatmentTables(data = preparedData)

		comparatorData <- PatientLevelCausalEffect:::setTreatment(
			data = preparedData,
			setTo = 0L
		)
		targetData <- PatientLevelCausalEffect:::setTreatment(data = preparedData, setTo = 1L)
		withr::defer(expr = Andromeda::close(comparatorData), priority = "last")
		withr::defer(expr = Andromeda::close(targetData), priority = "last")
		testthat::expect_false(object = identical(comparatorData, preparedData))
		testthat::expect_false(object = identical(targetData, preparedData))
		comparatorTreatmentRows <- collectTreatmentTables(
			data = comparatorData
		)$covariates
		targetTreatmentRows <- collectTreatmentTables(data = targetData)$covariates
		comparatorTreatmentRows <- comparatorTreatmentRows[
			comparatorTreatmentRows$covariateId == 999,
			,
			drop = FALSE
		]
		targetTreatmentRows <- targetTreatmentRows[
			targetTreatmentRows$covariateId == 999,
			,
			drop = FALSE
		]

		testthat::expect_true(
			object = all(dplyr::collect(comparatorData@population)$treatment == 0L)
		)
		testthat::expect_true(
			object = all(dplyr::collect(targetData@population)$treatment == 1L)
		)
		testthat::expect_length(object = comparatorTreatmentRows$rowId, n = 0L)
		testthat::expect_equal(
			object = targetTreatmentRows$rowId,
			expected = c(1, 2)
		)
		testthat::expect_true(
			object = all(targetTreatmentRows$covariateValue == 1)
		)
		testthat::expect_identical(
			object = dplyr::collect(preparedData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = collectTreatmentTables(data = preparedData),
			expected = originalTables
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::setTreatment(data = preparedData, setTo = 2L),
			regexp = "setTo"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::setTreatment(data = cateData, setTo = 0L),
			regexp = "canonical Treatment"
		)
		malformedData <- PatientLevelCausalEffect:::copyPlceData(data = preparedData)
		withr::defer(expr = Andromeda::close(malformedData), priority = "last")
		malformedCovariates <- dplyr::collect(malformedData$covariates)
		malformedCovariates$covariateValue[
			malformedCovariates$covariateId == 999
		] <- 2
		malformedData$covariates <- malformedCovariates
		testthat::expect_error(
			object = PatientLevelCausalEffect:::setTreatment(data = malformedData, setTo = 0L),
			regexp = "canonical sparse"
		)
	}
)

testthat::test_that(
	desc = "setTreatment closes failed counterfactual copies",
	code = {
		cateData <- makeTreatmentCovariateData()
		withr::defer(expr = Andromeda::close(cateData))
		preparedData <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = cateData)
		withr::defer(expr = Andromeda::close(preparedData), priority = "last")
		originalTables <- collectTreatmentTables(data = preparedData)
		originalCopyAndromeda <- Andromeda::copyAndromeda
		copiedStore <- NULL
		testthat::local_mocked_bindings(
			copyAndromeda = function(andromeda) {
				copiedStore <<- originalCopyAndromeda(andromeda = andromeda)
				copiedStore
			},
			appendToTable = function(tbl, data) {
				rlang::abort("simulated counterfactual write failure")
			},
			.package = "Andromeda"
		)

		testthat::expect_error(
			object = PatientLevelCausalEffect:::setTreatment(data = preparedData, setTo = 1L),
			regexp = "simulated counterfactual write failure"
		)
		testthat::expect_identical(
			object = collectTreatmentTables(data = preparedData),
			expected = originalTables
		)
		testthat::expect_false(object = Andromeda::isValidAndromeda(copiedStore))
	}
)
