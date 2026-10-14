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
	validateRequiredColumns(
		table = covariates,
		required = c("rowId", "covariateId", "covariateValue"),
		tableName = "covariates"
	)
	validateRequiredColumns(
		table = covariateRef,
		required = c("covariateId", "covariateName", "analysisId", "conceptId"),
		tableName = "covariateRef"
	)
	validateRequiredColumns(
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
	treatmentCovariates <- data.frame(
		rowId = population$rowId[treatedRows],
		covariateId = rep.int(
			x = treatmentCovariateId,
			times = sum(treatedRows)
		),
		covariateValue = rep.int(x = 1, times = sum(treatedRows)),
		stringsAsFactors = FALSE
	)
	treatmentCovariateRef <- data.frame(
		covariateId = treatmentCovariateId,
		covariateName = treatmentName,
		analysisId = treatmentAnalysisId,
		conceptId = 0,
		stringsAsFactors = FALSE
	)
	treatmentAnalysisRef <- data.frame(
		analysisId = treatmentAnalysisId,
		analysisName = treatmentName,
		domainId = treatmentName,
		startDay = 0,
		endDay = 0,
		isBinary = "Y",
		missingMeansZero = "Y",
		stringsAsFactors = FALSE
	)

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
