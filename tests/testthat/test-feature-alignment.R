makeAlignmentCovariateRef <- function(
	covariateIds,
	analysisId = rep.int(1, times = length(covariateIds)),
	conceptId = rep.int(0, times = length(covariateIds)),
	covariateName = if (length(covariateIds) == 0L) {
		character(0)
	} else {
		paste0("Feature ", covariateIds)
	}
) {
	data.frame(
		covariateId = as.numeric(covariateIds),
		covariateName = as.character(covariateName),
		analysisId = as.numeric(analysisId),
		conceptId = as.numeric(conceptId),
		stringsAsFactors = FALSE
	)
}

makeAlignmentAnalysisRef <- function(
	analysisId = 1,
	domainId = NULL,
	startDay = NULL,
	endDay = NULL,
	isBinary = NULL,
	missingMeansZero = NULL
) {
	rowCount <- length(analysisId)
	data.frame(
		analysisId = as.numeric(analysisId),
		analysisName = if (rowCount == 0L) {
			character(0)
		} else {
			paste0("Analysis ", analysisId)
		},
		domainId = if (is.null(domainId)) {
			rep.int("Measurement", times = rowCount)
		} else {
			as.character(domainId)
		},
		startDay = if (is.null(startDay)) {
			rep.int(-30, times = rowCount)
		} else {
			as.numeric(startDay)
		},
		endDay = if (is.null(endDay)) {
			rep.int(-1, times = rowCount)
		} else {
			as.numeric(endDay)
		},
		isBinary = if (is.null(isBinary)) {
			rep.int("N", times = rowCount)
		} else {
			as.character(isBinary)
		},
		missingMeansZero = if (is.null(missingMeansZero)) {
			rep.int("Y", times = rowCount)
		} else {
			as.character(missingMeansZero)
		},
		stringsAsFactors = FALSE
	)
}

captureAlignmentFeatures <- function(
	covariateRef = makeAlignmentCovariateRef(c(101, 102)),
	analysisRef = makeAlignmentAnalysisRef()
) {
	PatientLevelCausalEffect:::captureOutcomeFeatures(
		covariateRef = covariateRef,
		analysisRef = analysisRef
	)
}

alignAlignmentFeatures <- function(
	fittedIds = c(101, 102),
	predictionIds = c(101, 102),
	fittedAnalysisRef = makeAlignmentAnalysisRef(),
	predictionAnalysisRef = makeAlignmentAnalysisRef(),
	fittedRef = makeAlignmentCovariateRef(fittedIds),
	predictionRef = makeAlignmentCovariateRef(predictionIds)
) {
	fittedFeatures <- captureAlignmentFeatures(
		covariateRef = fittedRef,
		analysisRef = fittedAnalysisRef
	)
	predictionFeatures <- captureAlignmentFeatures(
		covariateRef = predictionRef,
		analysisRef = predictionAnalysisRef
	)
	PatientLevelCausalEffect:::getPredictionFeatureAlignment(
		fittedFeatures = fittedFeatures,
		predictionFeatures = predictionFeatures
	)
}

testthat::test_that(
	desc = "captureOutcomeFeatures retains sorted independent snapshots",
	code = {
		covariateRef <- makeAlignmentCovariateRef(
			covariateIds = c(103, 101, 102)
		)
		analysisRef <- makeAlignmentAnalysisRef()
		snapshot <- PatientLevelCausalEffect:::captureOutcomeFeatures(
			covariateRef = covariateRef,
			analysisRef = analysisRef
		)
		testthat::expect_s3_class(object = snapshot$schema, class = "PlceFeatureSchema")
		testthat::expect_identical(
			object = snapshot$schema$covariateIds,
			expected = c(101, 102, 103)
		)
		testthat::expect_identical(
			object = snapshot$covariateRef$covariateId,
			expected = c(101, 102, 103)
		)
		testthat::expect_identical(
			object = snapshot$covariateRef$covariateName,
			expected = c("Feature 101", "Feature 102", "Feature 103")
		)
		testthat::expect_identical(object = snapshot$analysisRef, expected = analysisRef)
		testthat::expect_identical(
			object = covariateRef$covariateId,
			expected = c(103, 101, 102)
		)

		idOnly <- makeAlignmentCovariateRef(c(102, 101))[, "covariateId", drop = FALSE]
		idOnlySnapshot <- PatientLevelCausalEffect:::captureOutcomeFeatures(
			covariateRef = idOnly
		)
		testthat::expect_identical(
			object = idOnlySnapshot$schema$covariateIds,
			expected = c(101, 102)
		)
		testthat::expect_null(object = idOnlySnapshot$analysisRef)
		testthat::expect_identical(
			object = names(idOnlySnapshot$covariateRef),
			expected = "covariateId"
		)

		emptyAnalysisRef <- makeAlignmentAnalysisRef(analysisId = numeric())
		emptySnapshot <- PatientLevelCausalEffect:::captureOutcomeFeatures(
			covariateRef = makeAlignmentCovariateRef(numeric()),
			analysisRef = emptyAnalysisRef
		)
		testthat::expect_identical(
			object = emptySnapshot$schema$covariateIds,
			expected = numeric()
		)
		testthat::expect_identical(
			object = emptySnapshot$analysisRef,
			expected = emptyAnalysisRef
		)
	}
)

testthat::test_that(
	desc = "captureOutcomeFeatures rejects malformed feature references",
	code = {
		capture <- PatientLevelCausalEffect:::captureOutcomeFeatures
		testthat::expect_error(
			object = capture(covariateRef = NULL),
			regexp = "covariateId"
		)
		testthat::expect_error(
			object = capture(covariateRef = data.frame(other = 1)),
			regexp = "covariateId"
		)
		testthat::expect_error(
			object = capture(covariateRef = data.frame(covariateId = c(101, 101))),
			regexp = "covariateRef\\$covariateId"
		)
		for (invalidId in list(NA_real_, Inf, 1.5, "101")) {
			testthat::expect_error(
				object = capture(covariateRef = data.frame(covariateId = invalidId)),
				regexp = "covariateRef\\$covariateId"
			)
		}
		testthat::expect_error(
			object = capture(
				covariateRef = makeAlignmentCovariateRef(c(101, 102)),
				analysisRef = data.frame(other = 1)
			),
			regexp = "analysisId"
		)
		testthat::expect_error(
			object = capture(
				covariateRef = makeAlignmentCovariateRef(c(101, 102)),
				analysisRef = makeAlignmentAnalysisRef(analysisId = c(1, 1))
			),
			regexp = "analysisRef\\$analysisId"
		)
		for (invalidId in list(NA_real_, Inf, 1.5, "1")) {
			testthat::expect_error(
				object = capture(
					covariateRef = makeAlignmentCovariateRef(c(101, 102)),
					analysisRef = data.frame(analysisId = invalidId)
				),
				regexp = "analysisRef\\$analysisId"
			)
		}
	}
)

testthat::test_that(
	desc = "feature alignment maps reordered, overlapping, disjoint, and empty references",
	code = {
		reordered <- alignAlignmentFeatures(
			fittedIds = c(101, 102, 103),
			predictionIds = c(103, 101, 102)
		)
		testthat::expect_identical(
			object = reordered$fittedColumnByPredictionColumn,
			expected = c(1L, 2L, 3L)
		)
		testthat::expect_identical(object = reordered$missingIds, expected = numeric())
		testthat::expect_identical(object = reordered$unexpectedIds, expected = numeric())

		overlapping <- alignAlignmentFeatures(
			fittedIds = c(101, 102),
			predictionIds = c(103, 101)
		)
		testthat::expect_identical(
			object = overlapping$fittedColumnByPredictionColumn,
			expected = c(1L, NA_integer_)
		)
		testthat::expect_identical(object = overlapping$missingIds, expected = 102)
		testthat::expect_identical(object = overlapping$unexpectedIds, expected = 103)

		disjoint <- alignAlignmentFeatures(
			fittedIds = c(101, 102),
			predictionIds = c(103, 104)
		)
		testthat::expect_identical(
			object = disjoint$fittedColumnByPredictionColumn,
			expected = c(NA_integer_, NA_integer_)
		)
		testthat::expect_identical(object = disjoint$missingIds, expected = c(101, 102))
		testthat::expect_identical(
			object = disjoint$unexpectedIds,
			expected = c(103, 104)
		)

		emptyPrediction <- alignAlignmentFeatures(
			fittedIds = c(101, 102),
			predictionIds = numeric()
		)
		testthat::expect_identical(
			object = emptyPrediction$fittedColumnByPredictionColumn,
			expected = integer()
		)
		testthat::expect_identical(
			object = emptyPrediction$missingIds,
			expected = c(101, 102)
		)
		testthat::expect_identical(
			object = emptyPrediction$unexpectedIds,
			expected = numeric()
		)

		emptyFitted <- alignAlignmentFeatures(
			fittedIds = numeric(),
			predictionIds = c(101, 102)
		)
		testthat::expect_identical(
			object = emptyFitted$fittedColumnByPredictionColumn,
			expected = c(NA_integer_, NA_integer_)
		)
		testthat::expect_identical(
			object = emptyFitted$missingIds,
			expected = numeric()
		)
		testthat::expect_identical(
			object = emptyFitted$unexpectedIds,
			expected = c(101, 102)
		)
	}
)

testthat::test_that(
	desc = "feature alignment supports identifiers beyond the integer range",
	code = {
		fittedIds <- c(2^40 + 2, 2^40 + 1)
		predictionIds <- c(2^40 + 1, 2^40 + 3)
		alignment <- alignAlignmentFeatures(
			fittedIds = fittedIds,
			predictionIds = predictionIds
		)
		testthat::expect_identical(
			object = alignment$fittedColumnByPredictionColumn,
			expected = c(1L, NA_integer_)
		)
		testthat::expect_identical(
			object = alignment$missingIds,
			expected = 2^40 + 2
		)
		testthat::expect_identical(
			object = alignment$unexpectedIds,
			expected = 2^40 + 3
		)
	}
)

testthat::test_that(
	desc = "feature alignment ignores display names and prediction-only analyses",
	code = {
		renamed <- alignAlignmentFeatures(
			fittedIds = c(101, 102),
			predictionIds = c(102, 101),
			fittedRef = makeAlignmentCovariateRef(
				c(101, 102),
				covariateName = c("Feature 101", "Feature 102")
			),
			predictionRef = makeAlignmentCovariateRef(
				c(102, 101),
				covariateName = c("Renamed 102", "Renamed 101")
			)
		)
		testthat::expect_identical(
			object = renamed$fittedColumnByPredictionColumn,
			expected = c(1L, 2L)
		)
		testthat::expect_length(object = renamed$missingIds, n = 0L)

		predictionOnlyAnalysis <- alignAlignmentFeatures(
			fittedIds = c(101, 102),
			predictionIds = c(101, 103),
			fittedRef = makeAlignmentCovariateRef(
				c(101, 102),
				analysisId = c(1, 1)
			),
			predictionRef = makeAlignmentCovariateRef(
				c(101, 103),
				analysisId = c(1, 2)
			),
			predictionAnalysisRef = makeAlignmentAnalysisRef(
				analysisId = c(1, 2),
				startDay = c(-30, -365),
				missingMeansZero = c("Y", "N")
			)
		)
		testthat::expect_identical(
			object = predictionOnlyAnalysis$fittedColumnByPredictionColumn,
			expected = c(1L, NA_integer_)
		)
		testthat::expect_identical(
			object = predictionOnlyAnalysis$unexpectedIds,
			expected = 103
		)
	}
)

testthat::test_that(
	desc = "feature alignment rejects conflicting available shared metadata",
	code = {
		testthat::expect_error(
			object = alignAlignmentFeatures(
				fittedRef = makeAlignmentCovariateRef(
					c(101, 102),
					conceptId = c(0, 0)
				),
				predictionRef = makeAlignmentCovariateRef(
					c(101, 102),
					conceptId = c(0, 5)
				)
			),
			regexp = "conceptId"
		)
		testthat::expect_error(
			object = alignAlignmentFeatures(
				fittedRef = makeAlignmentCovariateRef(
					c(101, 102),
					analysisId = c(1, 2)
				),
				predictionRef = makeAlignmentCovariateRef(
					c(101, 102),
					analysisId = c(1, 3)
				)
			),
			regexp = "analysisId"
		)
		testthat::expect_error(
			object = alignAlignmentFeatures(
				fittedAnalysisRef = makeAlignmentAnalysisRef(startDay = -30),
				predictionAnalysisRef = makeAlignmentAnalysisRef(startDay = -365)
			),
			regexp = "startDay"
		)
		testthat::expect_error(
			object = alignAlignmentFeatures(
				fittedAnalysisRef = makeAlignmentAnalysisRef(missingMeansZero = "Y"),
				predictionAnalysisRef = makeAlignmentAnalysisRef(missingMeansZero = "N")
			),
			regexp = "missingMeansZero"
		)
		testthat::expect_error(
			object = alignAlignmentFeatures(
				fittedAnalysisRef = makeAlignmentAnalysisRef(
					domainId = "Measurement"
				),
				predictionAnalysisRef = makeAlignmentAnalysisRef(
					domainId = "Condition"
				)
			),
			regexp = "domainId"
		)

		missingMetadata <- alignAlignmentFeatures(
			fittedRef = makeAlignmentCovariateRef(
				c(101, 102),
				conceptId = c(NA_real_, 0)
			),
			predictionRef = makeAlignmentCovariateRef(
				c(101, 102),
				conceptId = c(7, 0)
			)
		)
		testthat::expect_identical(
			object = missingMetadata$fittedColumnByPredictionColumn,
			expected = c(1L, 2L)
		)
	}
)

testthat::test_that(
	desc = "feature alignment permits eligible absent features and ID-only references",
	code = {
		idOnly <- alignAlignmentFeatures(
			fittedRef = makeAlignmentCovariateRef(c(101, 102))[
				,
				"covariateId",
				drop = FALSE
			],
			predictionRef = makeAlignmentCovariateRef(101)[
				,
				"covariateId",
				drop = FALSE
			],
			fittedAnalysisRef = NULL,
			predictionAnalysisRef = NULL
		)
		testthat::expect_identical(object = idOnly$missingIds, expected = 102)
		testthat::expect_identical(object = idOnly$unexpectedIds, expected = numeric())

		absentAllowed <- alignAlignmentFeatures(
			fittedIds = c(101, 102),
			predictionIds = 101,
			fittedAnalysisRef = makeAlignmentAnalysisRef(
				missingMeansZero = "Y"
			)
		)
		testthat::expect_identical(
			object = absentAllowed$fittedColumnByPredictionColumn,
			expected = 1L
		)

		absentUnknown <- alignAlignmentFeatures(
			fittedIds = c(101, 102),
			predictionIds = 101,
			fittedAnalysisRef = makeAlignmentAnalysisRef(
				missingMeansZero = NA_character_
			)
		)
		testthat::expect_identical(object = absentUnknown$missingIds, expected = 102)

		absentRestricted <- tryCatch(
			expr = alignAlignmentFeatures(
				fittedIds = c(101, 102),
				predictionIds = 101,
				fittedAnalysisRef = makeAlignmentAnalysisRef(
					missingMeansZero = "N"
				)
			),
			error = identity
		)
		testthat::expect_s3_class(object = absentRestricted, class = "error")
		testthat::expect_match(
			object = conditionMessage(absentRestricted),
			regexp = "missingMeansZero"
		)

		presentWithoutObservations <- alignAlignmentFeatures(
			fittedIds = c(101, 102),
			predictionIds = c(101, 102),
			fittedAnalysisRef = makeAlignmentAnalysisRef(
				missingMeansZero = "N"
			),
			predictionAnalysisRef = makeAlignmentAnalysisRef(
				missingMeansZero = "N"
			)
		)
		testthat::expect_length(
			object = presentWithoutObservations$missingIds,
			n = 0L
		)
	}
)

testthat::test_that(
	desc = "sparse prediction matrices are projected onto fitted columns",
	code = {
		dataMatrix <- Matrix::sparseMatrix(
			i = c(1L, 2L, 3L),
			j = c(2L, 1L, 2L),
			x = c(5, 7, 9),
			dims = c(4L, 3L),
			repr = "C"
		)
		alignment <- list(
			fittedColumnByPredictionColumn = c(2L, 1L, NA_integer_),
			missingIds = 104,
			unexpectedIds = 103
		)
		aligned <- PatientLevelCausalEffect:::alignSparsePredictionMatrix(
			dataMatrix = dataMatrix,
			fittedIds = c(101, 102, 104),
			alignment = alignment
		)
		expected <- matrix(
			data = 0,
			nrow = 4L,
			ncol = 3L,
			dimnames = list(NULL, c("101", "102", "104"))
		)
		expected[1, 1] <- 5
		expected[2, 2] <- 7
		expected[3, 1] <- 9
		testthat::expect_s4_class(object = aligned, class = "dgCMatrix")
		testthat::expect_identical(
			object = dim(aligned),
			expected = c(4L, 3L)
		)
		testthat::expect_identical(
			object = colnames(aligned),
			expected = c("101", "102", "104")
		)
		testthat::expect_equal(object = as.matrix(aligned), expected = expected)
		testthat::expect_identical(object = Matrix::nnzero(aligned), expected = 3L)

		noEntries <- PatientLevelCausalEffect:::alignSparsePredictionMatrix(
		dataMatrix = Matrix::sparseMatrix(
			i = c(2L, 3L),
			j = c(1L, 2L),
			x = c(1, 2),
			dims = c(3L, 2L),
			repr = "C"
		),
		fittedIds = c(101, 102),
		alignment = list(
			fittedColumnByPredictionColumn = c(NA_integer_, NA_integer_),
			missingIds = c(101, 102),
			unexpectedIds = c(103, 104)
		)
	)
	testthat::expect_identical(object = dim(noEntries), expected = c(3L, 2L))
	testthat::expect_identical(
		object = colnames(noEntries),
		expected = c("101", "102")
	)
	testthat::expect_identical(object = length(noEntries@x), expected = 0L)

	emptyRows <- PatientLevelCausalEffect:::alignSparsePredictionMatrix(
		dataMatrix = Matrix::sparseMatrix(
			i = integer(0),
			j = integer(0),
			x = numeric(0),
			dims = c(0L, 2L),
			repr = "C"
		),
		fittedIds = c(101, 102),
		alignment = list(
			fittedColumnByPredictionColumn = c(1L, 2L),
			missingIds = numeric(),
			unexpectedIds = numeric()
		)
	)
	testthat::expect_identical(object = dim(emptyRows), expected = c(0L, 2L))
	testthat::expect_identical(object = length(emptyRows@x), expected = 0L)
	}
)

testthat::test_that(
	desc = "sparse projection takes an identity fast path and checks preconditions",
	code = {
		dataMatrix <- Matrix::sparseMatrix(
			i = c(1L, 3L),
			j = c(1L, 2L),
			x = c(2, 4),
			dims = c(3L, 2L),
			repr = "C"
		)
		aligned <- PatientLevelCausalEffect:::alignSparsePredictionMatrix(
			dataMatrix = dataMatrix,
			fittedIds = c(101, 102),
			alignment = list(
				fittedColumnByPredictionColumn = c(1L, 2L),
				missingIds = numeric(),
				unexpectedIds = numeric()
			)
		)
		testthat::expect_identical(
			object = colnames(aligned),
			expected = c("101", "102")
		)
		testthat::expect_equal(
			object = unname(as.matrix(aligned)),
			expected = unname(as.matrix(dataMatrix))
		)

		testthat::expect_error(
			object = PatientLevelCausalEffect:::alignSparsePredictionMatrix(
				dataMatrix = dataMatrix,
				fittedIds = c(101, 102),
				alignment = list(
					fittedColumnByPredictionColumn = 1L,
					missingIds = numeric(),
					unexpectedIds = numeric()
				)
			),
			regexp = "Internal feature alignment"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::alignSparsePredictionMatrix(
				dataMatrix = dataMatrix,
				fittedIds = c(101, 102),
				alignment = list(
					fittedColumnByPredictionColumn = c(1L, 3L),
					missingIds = numeric(),
					unexpectedIds = numeric()
				)
			),
			regexp = "Internal feature alignment"
		)
	}
)
