#' Convert `PlceData` covariates to a sparse matrix
#'
#' @description
#' Converts non-temporal, non-aggregated COO covariates in a `PlceData` object
#' to a column-compressed sparse matrix.
#'
#' @param data An open, valid `PlceData` object.
#' @param population Optional ordered data frame of unique `rowId` values from
#'   `data`. When `NULL`, all rows in `data@population` are used.
#'
#' @details
#' Matrix rows follow the supplied `population` order. Matrix columns contain
#' every `covariateRef$covariateId`, ordered by covariate ID, so population
#' subsets retain a stable feature schema. Covariate rows with duplicate
#' `rowId` and `covariateId` values are summed using standard COO semantics.
#'
#' @returns A list with `dataMatrix`, `population`, `covariateRef`, and
#'   `covariateMap` components. `dataMatrix` is a `Matrix::dgCMatrix`.
#'
#' @examples
#' \dontrun{
#' sparseData <- toSparseMatrix(data = plceData)
#' sparseData$dataMatrix
#' }
#' @export
toSparseMatrix <- function(data, population = NULL) {
	validatePlceData(data = data, purpose = "prediction")
	if (FeatureExtraction::isTemporalCovariateData(data) ||
		FeatureExtraction::isAggregatedCovariateData(data)) {
		rlang::abort("data must contain non-temporal, non-aggregated covariates.")
	}

	dataPopulation <- collectTable(data@population)
	if (is.null(population)) {
		population <- dataPopulation
	} else {
		if (!is.data.frame(population) || !"rowId" %in% names(population)) {
			rlang::abort("population must be a data.frame containing rowId.")
		}
		validateRowIds(rowIds = population$rowId, argumentName = "population$rowId")
		if (any(!population$rowId %in% dataPopulation$rowId)) {
			rlang::abort("population$rowId must reference rows in data.")
		}
	}

	covariateRef <- data$covariateRef
	if (is.null(covariateRef)) {
		rlang::abort("covariateRef must contain a covariateId column.")
	}
	covariateRef <- collectTable(covariateRef)
	featureIds <- createFeatureSchema(covariateRef = covariateRef)$covariateIds
	covariates <- collectTable(data$covariates)
	covariateValues <- covariates$covariateValue
	validValues <- is.numeric(covariateValues) &&
		is.null(attributes(covariateValues)) &&
		length(covariateValues) == nrow(covariates) &&
		!anyNA(covariateValues) && all(is.finite(covariateValues))
	if (!validValues) {
		rlang::abort("covariates$covariateValue must contain finite numeric values.")
	}
	if (any(!covariates$covariateId %in% featureIds)) {
		rlang::abort(
			"covariates$covariateId must occur in covariateRef$covariateId."
		)
	}

	covariateMap <- data.frame(
		covariateId = featureIds,
		columnId = seq_along(featureIds)
	)
	rowPositions <- match(x = covariates$rowId, table = population$rowId)
	keepRows <- !is.na(rowPositions)
	columnPositions <- match(x = covariates$covariateId, table = featureIds)
	dataMatrix <- Matrix::sparseMatrix(
		i = rowPositions[keepRows],
		j = columnPositions[keepRows],
		x = covariateValues[keepRows],
		dims = c(nrow(population), nrow(covariateMap)),
		repr = "C"
	)
	dataMatrix <- Matrix::drop0(x = dataMatrix)
	covariateRef <- covariateRef[
		match(x = featureIds, table = covariateRef$covariateId),
		,
		drop = FALSE
	]
	list(
		dataMatrix = dataMatrix,
		population = population,
		covariateRef = covariateRef,
		covariateMap = covariateMap
	)
}
