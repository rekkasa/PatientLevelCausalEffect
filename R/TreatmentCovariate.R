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

createTreatmentRows <- function(table, rowCount) {
	table[rep.int(NA_integer_, rowCount), , drop = FALSE]
}

#' Add treatment as an S-learner covariate
#'
#' @param data An open, valid `CateData` object.
#' @returns The same open `CateData` object with the treatment covariate added.
#' @details This internal helper mutates `data` in place. Callers that need to
#'   preserve their data must first make an independent copy.
addTreatmentAsCovariate <- function(data) {
	treatmentCovariateId <- 999
	treatmentAnalysisId <- 999
	treatmentName <- "Treatment"

	validateCateData(data = data, purpose = "prediction")
	if (
		FeatureExtraction::isTemporalCovariateData(data) ||
			FeatureExtraction::isAggregatedCovariateData(data)
	) {
		rlang::abort("data must contain non-temporal, non-aggregated covariates.")
	}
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
		conn = data,
		code = {
			if (nrow(treatmentCovariates) > 0L) {
				Andromeda::appendToTable(
					tbl = data$covariates,
					data = treatmentCovariates
				)
			}
			Andromeda::appendToTable(
				tbl = data$covariateRef,
				data = treatmentCovariateRef
			)
			Andromeda::appendToTable(
				tbl = data$analysisRef,
				data = treatmentAnalysisRef
			)
		}
	)
	data
}
