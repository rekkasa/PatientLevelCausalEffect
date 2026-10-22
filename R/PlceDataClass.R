if (!methods::isClass("CovariateData")) {
	methods::setClass(Class = "CovariateData")
}
if (!methods::isClass("PlceStudySettings")) {
	methods::setOldClass(Classes = "PlceStudySettings")
}
#' Outcome-neutral OMOP patient-level causal effect data
#'
#' @slot population Treatment episodes and observation metadata.
#' @slot outcomes Outcome events retained for later outcome selection.
#' @slot studySettings A `PlceStudySettings` object.
#' @details Identifier columns are finite, nonmissing, whole-valued base-R
#'   numeric vectors. Population row IDs are unique, and outcome and
#'   covariate row IDs reference the population row IDs.
#' @export
methods::setClass(
	Class = "PlceData",
	contains = "CovariateData",
	slots = c(
		population = "ANY",
		outcomes = "ANY",
		studySettings = "PlceStudySettings"
	)
)

collectTable <- function(table) {
	if (inherits(x = table, what = "data.frame")) {
		return(table)
	}
	dplyr::collect(table)
}

copyPlceDataTable <- function(sourceTable, tableName, copiedStore) {
	if (inherits(x = sourceTable, what = "data.frame")) {
		return(sourceTable)
	}
	if (!tableName %in% names(copiedStore)) {
		rlang::abort(
			stringr::str_c(
				"Copied PlceData is missing the ",
				tableName,
				" table."
			)
		)
	}
	copiedStore[[tableName]]
}

validateRequiredColumns <- function(table, required, tableName) {
	actual <- names(table)
	if (!identical(x = actual, y = required)) {
		rlang::abort(
			stringr::str_c(
				tableName,
				" must have columns: ",
				stringr::str_c(required, collapse = ", ")
			)
		)
	}
}

copyPlceData <- function(data) {
	copiedStore <- Andromeda::copyAndromeda(andromeda = data)
	ownershipTransferred <- FALSE
	on.exit(
		if (!ownershipTransferred) {
			closeLocalStore(covariateData = copiedStore)
		},
		add = TRUE
	)
	class(copiedStore) <- "CovariateData"
	attr(class(copiedStore), "package") <- "FeatureExtraction"
	copiedPopulation <- copyPlceDataTable(
		sourceTable = data@population,
		tableName = "population",
		copiedStore = copiedStore
	)
	copiedOutcomes <- copyPlceDataTable(
		sourceTable = data@outcomes,
		tableName = "outcomes",
		copiedStore = copiedStore
	)
	copiedData <- newPlceData(
		covariateData = copiedStore,
		population = copiedPopulation,
		outcomes = copiedOutcomes,
		studySettings = data@studySettings
	)
	attr(copiedData, "metaData") <- attr(data, "metaData")
	ownershipTransferred <- TRUE
	copiedData
}

checkIdColumn <- function(values, columnName, tableName, allowEmpty = FALSE) {
	valid <- tryCatch(
		expr = {
			validateRowIds(
				rowIds = values,
				argumentName = stringr::str_c(tableName, "$", columnName),
				requireUnique = FALSE,
				allowEmpty = allowEmpty
			)
			TRUE
		},
		error = function(error) FALSE
	)
	if (!valid) {
		rlang::abort(
			stringr::str_c(
				tableName,
				"$",
				columnName,
				" must contain nonmissing finite whole-number numeric values."
			)
		)
	}
}

checkPlceDataContract <- function(
	population,
	outcomes,
	covariateData,
	studySettings,
	populationData = NULL,
	outcomesData = NULL,
	covariatesData = NULL
) {
	if (!inherits(x = covariateData, what = "CovariateData")) {
		rlang::abort("covariateData must inherit from CovariateData.")
	}
	if (!inherits(x = studySettings, what = "PlceStudySettings")) {
		rlang::abort("studySettings must inherit from PlceStudySettings.")
	}
	if (is.null(populationData)) {
		populationData <- collectTable(population)
	}
	if (is.null(outcomesData)) {
		outcomesData <- collectTable(outcomes)
	}
	if (is.null(covariatesData)) {
		covariatesData <- collectTable(covariateData$covariates)
	}
	validateRequiredColumns(
		table = populationData,
		required = c(
			"rowId", "subjectId", "treatment", "cohortDefinitionId",
			"indexDate", "cohortEndDate", "observationPeriodStartDate",
			"observationPeriodEndDate", "followUpEndDate"
		),
		tableName = "population"
	)
	validateRequiredColumns(
		table = outcomesData,
		required = c("rowId", "outcomeId", "outcomeDate", "daysToEvent"),
		tableName = "outcomes"
	)
	checkIdColumn(
		values = populationData$rowId,
		columnName = "rowId",
		tableName = "population"
	)
	checkIdColumn(
		values = populationData$subjectId,
		columnName = "subjectId",
		tableName = "population"
	)
	checkIdColumn(
		values = populationData$cohortDefinitionId,
		columnName = "cohortDefinitionId",
		tableName = "population"
	)
	checkIdColumn(
		values = outcomesData$rowId,
		columnName = "rowId",
		tableName = "outcomes"
	)
	checkIdColumn(
		values = outcomesData$outcomeId,
		columnName = "outcomeId",
		tableName = "outcomes"
	)
	if (anyDuplicated(populationData$rowId)) {
		rlang::abort("population$rowId must be unique.")
	}
	if (!is.integer(populationData$treatment) ||
		anyNA(populationData$treatment) ||
		!all(populationData$treatment %in% c(0L, 1L))) {
		rlang::abort("population$treatment must contain only 0L and 1L.")
	}
	populationIds <- populationData$rowId
	if (any(!outcomesData$rowId %in% populationIds)) {
		rlang::abort("outcomes$rowId must reference population$rowId.")
	}
	if (any(!outcomesData$outcomeId %in% studySettings$outcomeIds)) {
		rlang::abort("outcomes$outcomeId must occur in studySettings$outcomeIds.")
	}
	requiredCovariates <- c("rowId", "covariateId", "covariateValue")
	validateRequiredColumns(
		table = covariatesData,
		required = requiredCovariates,
		tableName = "covariates"
	)
	checkIdColumn(
		values = covariatesData$rowId,
		columnName = "rowId",
		tableName = "covariates",
		allowEmpty = TRUE
	)
	checkIdColumn(
		values = covariatesData$covariateId,
		columnName = "covariateId",
		tableName = "covariates",
		allowEmpty = TRUE
	)
	covariateRows <- covariatesData$rowId
	if (any(!covariateRows %in% populationIds)) {
		rlang::abort("covariates$rowId must reference population$rowId.")
	}
	covariateRef <- covariateData$covariateRef
	if (!is.null(covariateRef)) {
		covariateRefData <- collectTable(covariateRef)
		if (!is.data.frame(covariateRefData) ||
			!"covariateId" %in% names(covariateRefData)) {
			rlang::abort(
				"covariateRef must contain a covariateId column."
			)
		}
		validateCovariateRefIds(
			covariateIds = covariateRefData$covariateId
		)
	}
	invisible(TRUE)
}

closeLocalStore <- function(covariateData) {
	tryCatch(
		expr = Andromeda::close(covariateData),
		error = function(error) {
			invisible(error)
		}
	)
	invisible(NULL)
}

newPlceData <- function(
	covariateData,
	population,
	outcomes,
	studySettings
) {
	tryCatch(
		expr = {
			checkPlceDataContract(
				population = population,
				outcomes = outcomes,
				covariateData = covariateData,
				studySettings = studySettings
			)
			methods::new(
				Class = "PlceData",
				covariateData,
				population = population,
				outcomes = outcomes,
				studySettings = studySettings
			)
		},
		error = function(error) {
			closeLocalStore(covariateData)
			rlang::abort(message = conditionMessage(error), parent = error)
		}
	)
}
