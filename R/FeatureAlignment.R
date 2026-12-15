validateAnalysisRefIds <- function(analysisIds) {
	valid <- is.numeric(analysisIds) &&
		is.null(dim(analysisIds)) &&
		!inherits(x = analysisIds, what = "integer64") &&
		!anyNA(analysisIds) && all(is.finite(analysisIds)) &&
		all(analysisIds == floor(analysisIds)) &&
		!anyDuplicated(analysisIds)
	if (!valid) {
		rlang::abort(
			"analysisRef$analysisId must contain unique finite whole-number numeric values."
		)
	}
	invisible(analysisIds)
}

#' Capture fitted feature metadata for prediction alignment
#'
#' @description Records an in-memory snapshot of the covariate and analysis
#' references used to construct a fitted outcome model's inputs.
#' @param covariateRef A data frame or Andromeda table containing `covariateId`.
#' @param analysisRef A data frame, Andromeda table, or `NULL`.
#' @returns A list with `schema`, `covariateRef`, and `analysisRef` snapshots.
#' @keywords internal
#' @noRd
captureOutcomeFeatures <- function(covariateRef, analysisRef = NULL) {
	if (is.null(covariateRef)) {
		rlang::abort("covariateRef must contain a covariateId column.")
	}
	covariateRefData <- collectTable(covariateRef)
	schema <- createFeatureSchema(covariateRef = covariateRefData)
	covariateRefData <- covariateRefData[
		match(x = schema$covariateIds, table = covariateRefData$covariateId),
		,
		drop = FALSE
	]
	analysisRefData <- NULL
	if (!is.null(analysisRef)) {
		analysisRefData <- collectTable(analysisRef)
		if (!is.data.frame(analysisRefData) ||
			!"analysisId" %in% names(analysisRefData)) {
			rlang::abort("analysisRef must contain an analysisId column.")
		}
		validateAnalysisRefIds(analysisIds = analysisRefData$analysisId)
	}
	list(
		schema = schema,
		covariateRef = covariateRefData,
		analysisRef = analysisRefData
	)
}

featureMetadataValuesMatch <- function(fittedValues, predictionValues) {
	if (is.factor(fittedValues)) {
		fittedValues <- as.character(fittedValues)
	}
	if (is.factor(predictionValues)) {
		predictionValues <- as.character(predictionValues)
	}
	if (is.character(fittedValues) && is.character(predictionValues)) {
		return(fittedValues == predictionValues)
	}
	if (is.numeric(fittedValues) && is.numeric(predictionValues)) {
		return(fittedValues == predictionValues)
	}
	rep.int(FALSE, times = length(fittedValues))
}

validateFeatureMetadataField <- function(
	field,
	fittedValues,
	predictionValues,
	context
) {
	available <- !is.na(fittedValues) & !is.na(predictionValues)
	if (!any(available)) {
		return(invisible(NULL))
	}
	matches <- featureMetadataValuesMatch(
		fittedValues = fittedValues[available],
		predictionValues = predictionValues[available]
	)
	if (any(!matches)) {
		rlang::abort(
			stringr::str_c(
				"Incompatible feature schema: ",
				field,
				" differs for ",
				context,
				"."
			)
		)
	}
	invisible(NULL)
}

#' Compare prediction features with a retained fitted snapshot
#'
#' @description Computes the prediction-column to fitted-column mapping and
#' rejects conflicting available metadata or nonzero-required missing features.
#' @param fittedFeatures A snapshot from `captureOutcomeFeatures()`.
#' @param predictionFeatures A snapshot from `captureOutcomeFeatures()`.
#' @returns A list with the fitted-column mapping, missing fitted IDs, and
#'   prediction-only IDs.
#' @keywords internal
#' @noRd
getPredictionFeatureAlignment <- function(fittedFeatures, predictionFeatures) {
	fittedIds <- fittedFeatures$schema$covariateIds
	predictionIds <- predictionFeatures$schema$covariateIds
	fittedColumnByPredictionColumn <- match(x = predictionIds, table = fittedIds)
	missingIds <- fittedIds[!fittedIds %in% predictionIds]
	unexpectedIds <- predictionIds[is.na(fittedColumnByPredictionColumn)]

	sharedPredictionPositions <- which(
		!is.na(fittedColumnByPredictionColumn)
	)
	if (length(sharedPredictionPositions) > 0L) {
		sharedFittedPositions <- fittedColumnByPredictionColumn[
			sharedPredictionPositions
		]
		for (field in c("analysisId", "conceptId")) {
			if (field %in% names(fittedFeatures$covariateRef) &&
				field %in% names(predictionFeatures$covariateRef)) {
				validateFeatureMetadataField(
					field = field,
					fittedValues = fittedFeatures$covariateRef[[field]][
						sharedFittedPositions
					],
					predictionValues = predictionFeatures$covariateRef[[field]][
						sharedPredictionPositions
					],
					context = "a shared covariate"
				)
			}
		}
	}

	if (!is.null(fittedFeatures$analysisRef) &&
		!is.null(predictionFeatures$analysisRef) &&
		"analysisId" %in% names(fittedFeatures$covariateRef) &&
		"analysisId" %in% names(fittedFeatures$analysisRef) &&
		"analysisId" %in% names(predictionFeatures$analysisRef)) {
		fittedCovariateAnalysisIds <- unique(
			fittedFeatures$covariateRef$analysisId[
				!is.na(fittedFeatures$covariateRef$analysisId)
			]
		)
		sharedAnalysisIds <- fittedCovariateAnalysisIds[
			fittedCovariateAnalysisIds %in% fittedFeatures$analysisRef$analysisId &
				fittedCovariateAnalysisIds %in%
					predictionFeatures$analysisRef$analysisId
		]
		for (analysisId in sharedAnalysisIds) {
			fittedPosition <- match(
				x = analysisId,
				table = fittedFeatures$analysisRef$analysisId
			)
			predictionPosition <- match(
				x = analysisId,
				table = predictionFeatures$analysisRef$analysisId
			)
			for (field in c(
				"domainId", "startDay", "endDay", "isBinary", "missingMeansZero"
			)) {
				if (field %in% names(fittedFeatures$analysisRef) &&
					field %in% names(predictionFeatures$analysisRef)) {
					validateFeatureMetadataField(
						field = field,
						fittedValues = fittedFeatures$analysisRef[[field]][
							fittedPosition
						],
						predictionValues = predictionFeatures$analysisRef[[field]][
							predictionPosition
						],
						context = "a shared analysis"
					)
				}
			}
		}
	}

	if (length(missingIds) > 0L &&
		!is.null(fittedFeatures$analysisRef) &&
		"analysisId" %in% names(fittedFeatures$covariateRef) &&
		all(c("analysisId", "missingMeansZero") %in%
			names(fittedFeatures$analysisRef))) {
		missingPositions <- match(
			x = missingIds,
			table = fittedFeatures$covariateRef$covariateId
		)
		missingAnalysisIds <- fittedFeatures$covariateRef$analysisId[
			missingPositions
		]
		analysisPositions <- match(
			x = missingAnalysisIds,
			table = fittedFeatures$analysisRef$analysisId
		)
		missingMeansZero <- fittedFeatures$analysisRef$missingMeansZero[
			analysisPositions
		]
		restricted <- !is.na(analysisPositions) & !is.na(missingMeansZero) &
			as.character(missingMeansZero) == "N"
		if (any(restricted)) {
			rlang::abort(
				stringr::str_c(
					"Incompatible feature schema: an absent fitted feature ",
					"requires nonzero values, but its fitted analysis declares ",
					"missingMeansZero = N."
				)
			)
		}
	}

	list(
		fittedColumnByPredictionColumn = fittedColumnByPredictionColumn,
		missingIds = missingIds,
		unexpectedIds = unexpectedIds
	)
}

#' Project a sparse prediction matrix onto fitted columns
#'
#' @description Reorders, zero-pads, and drops sparse columns so they exactly
#' match the fitted feature columns.
#' @param dataMatrix A `Matrix::dgCMatrix` from `toSparseMatrix()`.
#' @param fittedIds Ordered numeric fitted covariate IDs.
#' @param alignment The matching alignment from
#'   `getPredictionFeatureAlignment()`.
#' @returns A `Matrix::dgCMatrix` with unchanged rows and fitted columns.
#' @keywords internal
#' @noRd
alignSparsePredictionMatrix <- function(dataMatrix, fittedIds, alignment) {
	if (!inherits(x = dataMatrix, what = "dgCMatrix")) {
		rlang::abort("Internal feature alignment requires a dgCMatrix input.")
	}
	mapping <- alignment$fittedColumnByPredictionColumn
	if (!is.numeric(mapping) || !is.null(dim(mapping)) ||
		length(mapping) != ncol(dataMatrix)) {
		rlang::abort("Internal feature alignment mapping does not match matrix columns.")
	}
	matchedColumns <- mapping[!is.na(mapping)]
	if (length(matchedColumns) > 0L &&
		(!all(matchedColumns == floor(matchedColumns)) ||
			any(matchedColumns < 1L) ||
			any(matchedColumns > length(fittedIds)))) {
		rlang::abort("Internal feature alignment mapping has invalid fitted columns.")
	}
	fittedNames <- as.character(fittedIds)
	identityMapping <- length(mapping) == length(fittedIds) &&
		all(mapping == seq_along(fittedIds))
	if (length(alignment$missingIds) == 0L &&
		length(alignment$unexpectedIds) == 0L &&
		identityMapping) {
		colnames(dataMatrix) <- fittedNames
		return(dataMatrix)
	}

	triplets <- Matrix::summary(dataMatrix)
	mappedColumns <- mapping[triplets$j]
	keep <- !is.na(mappedColumns)
	if (!any(keep)) {
		rowPositions <- integer(0)
		columnPositions <- integer(0)
		values <- numeric(0)
	} else {
		rowPositions <- triplets$i[keep]
		columnPositions <- mappedColumns[keep]
		values <- triplets$x[keep]
	}
	Matrix::sparseMatrix(
		i = rowPositions,
		j = columnPositions,
		x = values,
		dims = c(nrow(dataMatrix), length(fittedIds)),
		dimnames = list(NULL, fittedNames),
		repr = "C"
	)
}
