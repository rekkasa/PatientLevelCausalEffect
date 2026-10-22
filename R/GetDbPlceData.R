validateExtractionArgs <- function(
	connectionDetails,
	cdmDatabaseSchema,
	cohortDatabaseSchema,
	cohortTable,
	plceStudySettings,
	covariateSettings,
	outcomeDatabaseSchema,
	outcomeTable,
	tempEmulationSchema
) {
	validateScalarText <- function(name, value) {
		if (!is.character(value) || length(value) != 1L ||
			is.na(value) || !nzchar(value)) {
			rlang::abort(
				stringr::str_c(name, " must be a nonempty character scalar.")
			)
		}
	}
	validateScalarText(name = "cdmDatabaseSchema", value = cdmDatabaseSchema)
	validateScalarText(name = "cohortDatabaseSchema", value = cohortDatabaseSchema)
	validateScalarText(name = "cohortTable", value = cohortTable)
	validateScalarText(name = "outcomeDatabaseSchema", value = outcomeDatabaseSchema)
	validateScalarText(name = "outcomeTable", value = outcomeTable)
	if (!is.null(tempEmulationSchema)) {
		validateScalarText(
			name = "tempEmulationSchema",
			value = tempEmulationSchema
		)
	}
	if (!inherits(x = plceStudySettings, what = "PlceStudySettings")) {
		rlang::abort("plceStudySettings must inherit from PlceStudySettings.")
	}
	if (!inherits(x = covariateSettings, what = "covariateSettings")) {
		rlang::abort(
			stringr::str_c(
				"covariateSettings must inherit from FeatureExtraction ",
				"covariateSettings."
			)
		)
	}
	if (!inherits(x = connectionDetails, what = "ConnectionDetails")) {
		rlang::abort(
			stringr::str_c(
				"connectionDetails must inherit from",
				" DatabaseConnector::ConnectionDetails."
			)
		)
	}
	invisible(TRUE)
}

renderPlceSql <- function(
	fileName,
	connection,
	parameters,
	tempEmulationSchema
) {
	sqlPath <- system.file(
		"sql",
		"sql_server",
		fileName,
		package = "PatientLevelCausalEffect"
	)
	if (!nzchar(sqlPath)) {
		sqlPath <- file.path("inst", "sql", "sql_server", fileName)
	}
	sql <- stringr::str_c(
		readLines(con = sqlPath, warn = FALSE),
		collapse = "\n"
	)
	renderedSql <- rlang::exec(
		.fn = SqlRender::render,
		sql = sql,
		!!!parameters,
		warnOnMissingParameters = FALSE
	)
	dialect <- tryCatch(
		expr = connection@dbms,
		error = function(error) "sql server"
	)
	SqlRender::translate(
		sql = renderedSql,
		targetDialect = dialect,
		tempEmulationSchema = tempEmulationSchema
	)
}

extractPlcePopulation <- function(
	connection,
	sourceDetails,
	studySettings,
	tempEmulationSchema
) {
	parameters <- list(
		cdm_database_schema = sourceDetails$cdmDatabaseSchema,
		cohort_database_schema = sourceDetails$cohortDatabaseSchema,
		cohort_table = sourceDetails$cohortTable,
		target_id = studySettings$targetId,
		comparator_id = studySettings$comparatorId,
		washout_period = studySettings$washoutPeriod,
		first_exposure_only = as.integer(studySettings$firstExposureOnly)
	)
	sql <- renderPlceSql(
		fileName = "CreatePlcePopulation.sql",
		connection = connection,
		parameters = parameters,
		tempEmulationSchema = tempEmulationSchema
	)
	population <- DatabaseConnector::querySql(
		connection = connection,
		sql = sql,
		snakeCaseToCamelCase = TRUE
	)
	if (length(population$treatment) > 0L) {
		validateBinaryValues(
			values = population$treatment,
			argumentName = "population$treatment"
		)
	}
	population$treatment <- as.integer(population$treatment)
	population
}

extractPlceOutcomes <- function(
	connection,
	sourceDetails,
	populationTable,
	studySettings,
	tempEmulationSchema
) {
	parameters <- list(
		population_table = populationTable,
		outcome_database_schema = sourceDetails$outcomeDatabaseSchema,
		outcome_table = sourceDetails$outcomeTable,
		outcome_ids = studySettings$outcomeIds,
		prior_outcome_lookback = studySettings$priorOutcomeLookback
	)
	sql <- renderPlceSql(
		fileName = "GetPlceOutcomes.sql",
		connection = connection,
		parameters = parameters,
		tempEmulationSchema = tempEmulationSchema
	)
	DatabaseConnector::querySql(
		connection = connection,
		sql = sql,
		snakeCaseToCamelCase = TRUE
	)
}

insertSourceTable <- function(
	connection,
	tableName,
	table,
	tempEmulationSchema
) {
	DatabaseConnector::insertTable(
		connection = connection,
		tableName = tableName,
		data = table,
		dropTableIfExists = TRUE,
		createTable = TRUE,
		tempTable = TRUE,
		tempEmulationSchema = tempEmulationSchema,
		camelCaseToSnakeCase = TRUE
	)
}

dropSourceTable <- function(connection, tableName) {
	tableName <- sub(pattern = "^#", replacement = "", x = tableName)
	DatabaseConnector::executeSql(
		connection = connection,
		sql = stringr::str_c("DROP TABLE ", tableName),
		progressBar = FALSE
	)
}

#' Extract OMOP PLCE data into a local `PlceData` object
#'
#' @param connectionDetails DatabaseConnector connection details.
#' @param cdmDatabaseSchema OMOP CDM schema.
#' @param cohortDatabaseSchema Schema containing treatment cohorts.
#' @param cohortTable Treatment cohort table.
#' @param plceStudySettings A `PlceStudySettings` object.
#' @param covariateSettings FeatureExtraction covariate settings.
#' @param outcomeDatabaseSchema Schema containing outcome cohorts.
#' @param outcomeTable Outcome cohort table.
#' @param tempEmulationSchema Optional temporary-table emulation schema.
#' @description
#' Identifier columns are finite, nonmissing, whole-valued numeric vectors.
#' @returns An open, locally backed `PlceData` object. The source connection
#'   is closed before return; callers own the local Andromeda lifecycle.
#' @section Lifecycle:
#' This extraction interface is experimental and may change before release.
#' @examples
#' \dontrun{
#' getDbPlceData(
#'   connectionDetails = connectionDetails,
#'   cdmDatabaseSchema = "cdm",
#'   cohortDatabaseSchema = "results",
#'   cohortTable = "cohort",
#'   plceStudySettings = studySettings,
#'   covariateSettings = covariateSettings
#' )
#' }
#' @export
getDbPlceData <- function(
	connectionDetails,
	cdmDatabaseSchema,
	cohortDatabaseSchema,
	cohortTable,
	plceStudySettings,
	covariateSettings,
	outcomeDatabaseSchema = cohortDatabaseSchema,
	outcomeTable = cohortTable,
	tempEmulationSchema = NULL
) {
	validateExtractionArgs(
		connectionDetails = connectionDetails,
		cdmDatabaseSchema = cdmDatabaseSchema,
		cohortDatabaseSchema = cohortDatabaseSchema,
		cohortTable = cohortTable,
		plceStudySettings = plceStudySettings,
		covariateSettings = covariateSettings,
		outcomeDatabaseSchema = outcomeDatabaseSchema,
		outcomeTable = outcomeTable,
		tempEmulationSchema = tempEmulationSchema
	)
	connection <- NULL
	covariateData <- NULL
	populationTable <- "#plce_population"
	tempTableCreated <- FALSE
	ownershipTransferred <- FALSE
	withr::defer(expr = {
		if (!is.null(connection) && tempTableCreated) {
			try(
				expr = dropSourceTable(
					connection = connection,
					tableName = populationTable
				),
				silent = TRUE
			)
		}
		if (!is.null(connection)) {
			try(
				expr = DatabaseConnector::disconnect(connection = connection),
				silent = TRUE
			)
		}
		if (!is.null(covariateData) && !ownershipTransferred) {
			try(
				expr = Andromeda::close(covariateData),
				silent = TRUE
			)
		}
	})
	withPlceEvent(
		event = "extraction",
		fields = list(
			stage = "database",
			outcome_count = length(plceStudySettings$outcomeIds)
		),
		code = {
			connection <- DatabaseConnector::connect(
				connectionDetails = connectionDetails
			)
			sourceDetails <- list(
				cdmDatabaseSchema = cdmDatabaseSchema,
				cohortDatabaseSchema = cohortDatabaseSchema,
				cohortTable = cohortTable,
				outcomeDatabaseSchema = outcomeDatabaseSchema,
				outcomeTable = outcomeTable
			)
			population <- extractPlcePopulation(
				connection = connection,
				sourceDetails = sourceDetails,
				studySettings = plceStudySettings,
				tempEmulationSchema = tempEmulationSchema
			)
			sourcePopulation <- population
			sourcePopulation$cohortStartDate <- sourcePopulation$indexDate
			insertSourceTable(
				connection = connection,
				tableName = populationTable,
				table = sourcePopulation,
				tempEmulationSchema = tempEmulationSchema
			)
			tempTableCreated <- TRUE
			outcomes <- extractPlceOutcomes(
				connection = connection,
				sourceDetails = sourceDetails,
				populationTable = populationTable,
				studySettings = plceStudySettings,
				tempEmulationSchema = tempEmulationSchema
			)
			covariateData <- FeatureExtraction::getDbCovariateData(
				connection = connection,
				cdmDatabaseSchema = cdmDatabaseSchema,
				cohortTable = populationTable,
				cohortTableIsTemp = TRUE,
				cohortIds = -1,
				rowIdField = "row_id",
				covariateSettings = covariateSettings,
				tempEmulationSchema = tempEmulationSchema
			)
			covariateData$population <- population
			covariateData$outcomes <- outcomes
			populationStore <- covariateData$population
			outcomesStore <- covariateData$outcomes
			plceData <- newPlceData(
				covariateData = covariateData,
				population = populationStore,
				outcomes = outcomesStore,
				studySettings = plceStudySettings
			)
			validatePlceData(data = plceData, purpose = "prediction")
			ownershipTransferred <- TRUE
			plceData
		}
	)
}
