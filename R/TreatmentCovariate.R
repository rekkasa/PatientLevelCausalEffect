validateTreatmentColumns <- function(table, required, tableName) {
	actual <- names(table)
	if (!all(required %in% actual)) {
		rlang::abort(
			stringr::str_c(
				tableName,
				" must have columns: ",
				stringr::str_c(required, collapse = ", ")
			)
		)
	}
	invisible(table)
}

validateNoTreatmentCovariate <- function(data) {
	treatmentCovariateId <- 999
	treatmentAnalysisId <- 999
	treatmentName <- "Treatment"
	covariates <- collectTable(data$covariates)
	covariateRef <- collectTable(data$covariateRef)
	analysisRef <- collectTable(data$analysisRef)
	validateTreatmentColumns(
		table = covariates,
		required = c("rowId", "covariateId", "covariateValue"),
		tableName = "covariates"
	)
	validateTreatmentColumns(
		table = covariateRef,
		required = c("covariateId", "covariateName", "analysisId", "conceptId"),
		tableName = "covariateRef"
	)
	validateTreatmentColumns(
		table = analysisRef,
		required = c(
			"analysisId", "analysisName", "domainId", "startDay", "endDay",
			"isBinary", "missingMeansZero"
		),
		tableName = "analysisRef"
	)
	if (
		any(covariates$covariateId %in% treatmentCovariateId) ||
			any(covariateRef$covariateId %in% treatmentCovariateId) ||
			any(covariateRef$analysisId %in% treatmentAnalysisId) ||
			any(analysisRef$analysisId %in% treatmentAnalysisId) ||
			any(covariateRef$covariateName %in% treatmentName) ||
			any(analysisRef$analysisName %in% treatmentName)
	) {
		rlang::abort("Treatment covariate metadata or identifiers already exist.")
	}
	invisible(NULL)
}

createTreatmentRows <- function(table, rowCount) {
	table[rep.int(NA_integer_, rowCount), , drop = FALSE]
}

#' Add treatment as an S-learner covariate
#'
#' @param data An open, valid `PlceData` object.
#' @returns A new open `PlceData` object with the treatment covariate added.
#' @details This internal helper leaves `data` unchanged and returns an
#'   independent copy backed by a separate Andromeda store.
addTreatmentAsCovariate <- function(data) {
	treatmentCovariateId <- 999
	treatmentAnalysisId <- 999
	treatmentName <- "Treatment"

	validatePlceData(data = data, purpose = "prediction")
	if (
		FeatureExtraction::isTemporalCovariateData(data) ||
			FeatureExtraction::isAggregatedCovariateData(data)
	) {
		rlang::abort("data must contain non-temporal, non-aggregated covariates.")
	}
	validateNoTreatmentCovariate(data = data)
	workingData <- copyPlceData(data = data)
	ownershipTransferred <- FALSE
	on.exit(
		if (!ownershipTransferred) {
			closeLocalStore(covariateData = workingData)
		},
		add = TRUE
	)
	population <- collectTable(workingData@population)
	covariates <- collectTable(workingData$covariates)
	covariateRef <- collectTable(workingData$covariateRef)
	analysisRef <- collectTable(workingData$analysisRef)

	treatedRows <- population$treatment == 1L
	treatedRowCount <- sum(treatedRows)
	treatmentCovariates <- createTreatmentRows(
		table = covariates,
		rowCount = treatedRowCount
	)
	treatmentCovariates$rowId <- population$rowId[treatedRows]
	treatmentCovariates$covariateId <- rep.int(
		x = treatmentCovariateId,
		times = treatedRowCount
	)
	treatmentCovariates$covariateValue <- rep.int(
		x = 1,
		times = treatedRowCount
	)
	treatmentCovariateRef <- createTreatmentRows(
		table = covariateRef,
		rowCount = 1L
	)
	treatmentCovariateRef$covariateId <- treatmentCovariateId
	treatmentCovariateRef$covariateName <- treatmentName
	treatmentCovariateRef$analysisId <- treatmentAnalysisId
	treatmentCovariateRef$conceptId <- 0
	treatmentAnalysisRef <- createTreatmentRows(
		table = analysisRef,
		rowCount = 1L
	)
	treatmentAnalysisRef$analysisId <- treatmentAnalysisId
	treatmentAnalysisRef$analysisName <- treatmentName
	treatmentAnalysisRef$domainId <- treatmentName
	treatmentAnalysisRef$startDay <- 0
	treatmentAnalysisRef$endDay <- 0
	treatmentAnalysisRef$isBinary <- "Y"
	treatmentAnalysisRef$missingMeansZero <- "Y"

	DBI::dbWithTransaction(
		conn = workingData,
		code = {
			if (nrow(treatmentCovariates) > 0L) {
				Andromeda::appendToTable(
					tbl = workingData$covariates,
					data = treatmentCovariates
				)
			}
			Andromeda::appendToTable(
				tbl = workingData$covariateRef,
				data = treatmentCovariateRef
			)
			Andromeda::appendToTable(
				tbl = workingData$analysisRef,
				data = treatmentAnalysisRef
			)
		}
	)
	ownershipTransferred <- TRUE
	workingData
}

validateTreatmentSetTo <- function(setTo) {
	valid <- is.numeric(setTo) && is.null(dim(setTo)) && length(setTo) == 1L &&
		!is.na(setTo) && is.finite(setTo) && setTo == floor(setTo) &&
		setTo %in% c(0, 1)
	if (!valid) {
		rlang::abort("setTo must be one whole-number value equal to 0 or 1.")
	}
	as.integer(setTo)
}

validatePreparedTreatmentData <- function(data) {
	treatmentCovariateId <- 999
	treatmentAnalysisId <- 999
	treatmentName <- "Treatment"

	validatePlceData(data = data, purpose = "prediction")
	population <- collectTable(data@population)
	covariates <- collectTable(data$covariates)
	covariateRef <- collectTable(data$covariateRef)
	analysisRef <- collectTable(data$analysisRef)
	validateTreatmentColumns(
		table = covariates,
		required = c("rowId", "covariateId", "covariateValue"),
		tableName = "covariates"
	)
	validateTreatmentColumns(
		table = covariateRef,
		required = c("covariateId", "covariateName", "analysisId", "conceptId"),
		tableName = "covariateRef"
	)
	validateTreatmentColumns(
		table = analysisRef,
		required = c(
			"analysisId", "analysisName", "domainId", "startDay", "endDay",
			"isBinary", "missingMeansZero"
		),
		tableName = "analysisRef"
	)
	treatmentCovariateRef <- covariateRef[
		covariateRef$covariateId == treatmentCovariateId,
		,
		drop = FALSE
	]
	treatmentAnalysisRef <- analysisRef[
		analysisRef$analysisId == treatmentAnalysisId,
		,
		drop = FALSE
	]
	validCovariateRef <- nrow(treatmentCovariateRef) == 1L &&
		isTRUE(all(treatmentCovariateRef$covariateName == treatmentName)) &&
		isTRUE(all(treatmentCovariateRef$analysisId == treatmentAnalysisId)) &&
		isTRUE(all(treatmentCovariateRef$conceptId == 0)) &&
		sum(covariateRef$analysisId == treatmentAnalysisId, na.rm = TRUE) == 1L &&
		sum(covariateRef$covariateName == treatmentName, na.rm = TRUE) == 1L
	validAnalysisRef <- nrow(treatmentAnalysisRef) == 1L &&
		isTRUE(all(treatmentAnalysisRef$analysisName == treatmentName)) &&
		isTRUE(all(treatmentAnalysisRef$domainId == treatmentName)) &&
		isTRUE(all(treatmentAnalysisRef$startDay == 0)) &&
		isTRUE(all(treatmentAnalysisRef$endDay == 0)) &&
		isTRUE(all(treatmentAnalysisRef$isBinary == "Y")) &&
		isTRUE(all(treatmentAnalysisRef$missingMeansZero == "Y")) &&
		sum(analysisRef$analysisName == treatmentName, na.rm = TRUE) == 1L
	if (!validCovariateRef || !validAnalysisRef) {
		rlang::abort("data must contain canonical Treatment covariate metadata.")
	}
	treatmentCovariates <- covariates[
		covariates$covariateId == treatmentCovariateId,
		,
		drop = FALSE
	]
	treatedRowIds <- population$rowId[population$treatment == 1L]
	validCovariates <- nrow(treatmentCovariates) == length(treatedRowIds) &&
		!anyDuplicated(treatmentCovariates$rowId) &&
		setequal(treatmentCovariates$rowId, treatedRowIds) &&
		is.numeric(treatmentCovariates$covariateValue) &&
		!anyNA(treatmentCovariates$covariateValue) &&
		all(is.finite(treatmentCovariates$covariateValue)) &&
		all(treatmentCovariates$covariateValue == 1)
	if (!validCovariates) {
		rlang::abort("data must contain canonical sparse Treatment covariate values.")
	}
	list(population = population, covariates = covariates)
}

#' Set the treatment covariate for counterfactual prediction
#'
#' @param data An open, treatment-prepared `PlceData` object.
#' @param setTo The binary treatment value to assign to every population row.
#' @returns A new open `PlceData` object with counterfactual treatment values.
#' @details This internal helper leaves `data` unchanged and returns an
#'   independent copy backed by a separate Andromeda store.
setTreatment <- function(data, setTo) {
	treatmentCovariateId <- 999
	validatedSetTo <- validateTreatmentSetTo(setTo = setTo)
	preparedData <- validatePreparedTreatmentData(data = data)
	workingData <- copyPlceData(data = data)
	ownershipTransferred <- FALSE
	on.exit(
		if (!ownershipTransferred) {
			closeLocalStore(covariateData = workingData)
		},
		add = TRUE
	)
	counterfactualPopulation <- preparedData$population
	counterfactualPopulation$treatment <- rep.int(
		x = validatedSetTo,
		times = nrow(counterfactualPopulation)
	)
	treatedRowIds <- if (validatedSetTo == 1L) {
		counterfactualPopulation$rowId
	} else {
		numeric()
	}
	treatmentCovariates <- createTreatmentRows(
		table = preparedData$covariates,
		rowCount = length(treatedRowIds)
	)
	if (length(treatedRowIds) > 0L) {
		treatmentCovariates$rowId <- treatedRowIds
		treatmentCovariates$covariateId <- rep.int(
			x = treatmentCovariateId,
			times = length(treatedRowIds)
		)
		treatmentCovariates$covariateValue <- rep.int(
			x = 1,
			times = length(treatedRowIds)
		)
	}
	DBI::dbWithTransaction(
		conn = workingData,
		code = {
			DBI::dbExecute(
				conn = workingData,
				statement = "DELETE FROM covariates WHERE covariateId = ?",
				params = list(treatmentCovariateId)
			)
			if (nrow(treatmentCovariates) > 0L) {
				Andromeda::appendToTable(
					tbl = workingData$covariates,
					data = treatmentCovariates
				)
			}
		}
	)
	workingData@population <- counterfactualPopulation
	validatePlceData(data = workingData, purpose = "prediction")
	ownershipTransferred <- TRUE
	workingData
}
