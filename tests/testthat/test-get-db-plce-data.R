testthat::test_that(
	desc = "getDbPlceData validates covariate settings before connecting",
	code = {
		connectedState <- new.env(parent = emptyenv())
		connectedState$value <- FALSE
		testthat::local_mocked_bindings(
			connect = function(connectionDetails) {
				connectedState$value <- TRUE
				structure(.Data = list(), class = "fake")
			},
			.package = "DatabaseConnector"
		)
		testthat::expect_error(
			object = getDbPlceData(
				connectionDetails = structure(
					.Data = list(),
					class = "ConnectionDetails"
				),
				cdmDatabaseSchema = "cdm",
				cohortDatabaseSchema = "results",
				cohortTable = "cohort",
				plceStudySettings = makeStudySettings(),
				covariateSettings = structure(
					.Data = list(),
					class = "CovariateSettings"
				)
			),
			regexp = "covariateSettings"
		)
		testthat::expect_false(object = connectedState$value)
		testthat::expect_silent(
			object = PatientLevelCausalEffect:::validateExtractionArgs(
				connectionDetails = structure(
					.Data = list(),
					class = "ConnectionDetails"
				),
				cdmDatabaseSchema = "cdm",
				cohortDatabaseSchema = "results",
				cohortTable = "cohort",
				plceStudySettings = makeStudySettings(),
				covariateSettings = makeCovariateSettings(),
				outcomeDatabaseSchema = "results",
				outcomeTable = "cohort",
				tempEmulationSchema = NULL
			)
		)
	}
)

testthat::test_that(
	desc = "getDbPlceData emits sanitized extraction lifecycle events",
	code = {
		eventState <- new.env(parent = emptyenv())
		eventState$events <- list()
		testthat::local_mocked_bindings(
			connect = function(connectionDetails) {
				structure(.Data = list(), class = "fake")
			},
			disconnect = function(connection) invisible(NULL),
			insertTable = function(...) invisible(NULL),
			executeSql = function(...) invisible(NULL),
			.package = "DatabaseConnector"
		)
		testthat::local_mocked_bindings(
			extractPlcePopulation = function(
				connection,
				sourceDetails,
				studySettings,
				tempEmulationSchema
			) {
				makePopulation()
			},
			extractPlceOutcomes = function(
				connection,
				sourceDetails,
				populationTable,
				studySettings,
				tempEmulationSchema
			) {
				makeOutcomes()
			},
			logPlceEvent = function(level, event, fields) {
				eventState$events[[length(eventState$events) + 1L]] <- list(
					level = level,
					event = event,
					fields = fields
				)
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			getDbCovariateData = function(...) makeCovariateData(),
			.package = "FeatureExtraction"
		)
		plceData <- getDbPlceData(
			connectionDetails = structure(
				.Data = list(),
				class = "ConnectionDetails"
			),
			cdmDatabaseSchema = "cdm",
			cohortDatabaseSchema = "results",
			cohortTable = "cohort",
			plceStudySettings = makeStudySettings(),
			covariateSettings = makeCovariateSettings()
		)
		withr::defer(expr = Andromeda::close(plceData))
		testthat::expect_identical(
			object = purrr::map_chr(
				.x = eventState$events,
				.f = "event"
			),
			expected = c("extraction.started", "extraction.completed")
		)
		testthat::expect_identical(
			object = eventState$events[[1]]$fields,
			expected = list(
				stage = "database",
				outcome_count = 2L
			)
		)
		testthat::expect_identical(
			object = eventState$events[[2]]$fields[c("stage", "outcome_count")],
			expected = list(
				stage = "database",
				outcome_count = 2L
			)
		)
		testthat::expect_length(
			object = eventState$events[[2]]$fields$elapsed_seconds,
			n = 1L
		)
		testthat::expect_true(
			object = is.finite(eventState$events[[2]]$fields$elapsed_seconds)
		)
		testthat::expect_gte(
			object = eventState$events[[2]]$fields$elapsed_seconds,
			expected = 0
		)
	}
)

testthat::test_that(
	desc = "SQL extraction converts snake case result columns",
	code = {
		queryState <- new.env(parent = emptyenv())
		queryState$calls <- list()
		testthat::local_mocked_bindings(
			renderPlceSql = function(...) "SELECT 1",
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			querySql = function(...) {
				queryState$calls[[length(queryState$calls) + 1L]] <- list(...)
				if (length(queryState$calls) == 1L) {
					data.frame(treatment = c(1, 0))
				} else {
					data.frame()
				}
			},
			.package = "DatabaseConnector"
		)
		sourceDetails <- list(
			cdmDatabaseSchema = "cdm",
			cohortDatabaseSchema = "results",
			cohortTable = "cohort",
			outcomeDatabaseSchema = "results",
			outcomeTable = "cohort"
		)
		connection <- structure(.Data = list(), class = "fake")
		studySettings <- makeStudySettings()
		population <- PatientLevelCausalEffect:::extractPlcePopulation(
			connection = connection,
			sourceDetails = sourceDetails,
			studySettings = studySettings,
			tempEmulationSchema = NULL
		)
		testthat::expect_identical(
			object = population$treatment,
			expected = c(1L, 0L)
		)
		testthat::expect_true(object = is.integer(population$treatment))
		PatientLevelCausalEffect:::extractPlceOutcomes(
			connection = connection,
			sourceDetails = sourceDetails,
			populationTable = "#plce_population",
			studySettings = studySettings,
			tempEmulationSchema = NULL
		)
		testthat::expect_length(object = queryState$calls, n = 2L)
		testthat::expect_true(
			object = isTRUE(queryState$calls[[1]]$snakeCaseToCamelCase)
		)
		testthat::expect_true(
			object = isTRUE(queryState$calls[[2]]$snakeCaseToCamelCase)
		)
	}
)

testthat::test_that(
	desc = "SQL extraction rejects invalid treatment values before coercion",
	code = {
		testthat::local_mocked_bindings(
			renderPlceSql = function(...) "SELECT 1",
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			querySql = function(...) {
				data.frame(treatment = c(0, 1.5))
			},
			.package = "DatabaseConnector"
		)
		sourceDetails <- list(
			cdmDatabaseSchema = "cdm",
			cohortDatabaseSchema = "results",
			cohortTable = "cohort",
			outcomeDatabaseSchema = "results",
			outcomeTable = "cohort"
		)
		connection <- structure(.Data = list(), class = "fake")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::extractPlcePopulation(
				connection = connection,
				sourceDetails = sourceDetails,
				studySettings = makeStudySettings(),
				tempEmulationSchema = NULL
			),
			regexp = "population\\$treatment"
		)
	}
)

testthat::test_that(
	desc = "getDbPlceData supplies required extraction integration arguments",
	code = {
		callState <- new.env(parent = emptyenv())
		callState$insert <- NULL
		callState$covariates <- NULL
		testthat::local_mocked_bindings(
			connect = function(connectionDetails) {
				structure(.Data = list(), class = "fake")
			},
			disconnect = function(connection) invisible(NULL),
			insertTable = function(...) {
				callState$insert <- list(...)
				invisible(NULL)
			},
			executeSql = function(...) invisible(NULL),
			.package = "DatabaseConnector"
		)
		testthat::local_mocked_bindings(
			extractPlcePopulation = function(
				connection,
				sourceDetails,
				studySettings,
				tempEmulationSchema
			) {
				makePopulation()
			},
			extractPlceOutcomes = function(
				connection,
				sourceDetails,
				populationTable,
				studySettings,
				tempEmulationSchema
			) {
				makeOutcomes()
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			getDbCovariateData = function(...) {
				callState$covariates <- list(...)
				makeCovariateData()
			},
			.package = "FeatureExtraction"
		)
		plceData <- getDbPlceData(
			connectionDetails = structure(
				.Data = list(),
				class = "ConnectionDetails"
			),
			cdmDatabaseSchema = "cdm",
			cohortDatabaseSchema = "results",
			cohortTable = "cohort",
			plceStudySettings = makeStudySettings(),
			covariateSettings = makeCovariateSettings(),
			tempEmulationSchema = "scratch"
		)
		withr::defer(expr = Andromeda::close(plceData))
		testthat::expect_true(object = callState$insert$tempTable)
		testthat::expect_true(object = callState$insert$camelCaseToSnakeCase)
		testthat::expect_true(
			object = "cohortStartDate" %in% names(callState$insert$data)
		)
		testthat::expect_identical(
			object = callState$insert$data$cohortStartDate,
			expected = callState$insert$data$indexDate
		)
		testthat::expect_false(
			object = "cohortStartDate" %in% names(
				dplyr::collect(plceData@population)
			)
		)
		testthat::expect_identical(
			object = callState$insert$tempEmulationSchema,
			expected = "scratch"
		)
		testthat::expect_identical(
			object = names(callState$covariates),
			expected = c(
				"connection", "cdmDatabaseSchema", "cohortTable",
				"cohortTableIsTemp", "cohortIds", "rowIdField",
				"covariateSettings", "tempEmulationSchema"
			)
		)
		testthat::expect_true(
			object = callState$covariates$cohortTableIsTemp
		)
		testthat::expect_identical(
			object = callState$covariates$cohortIds,
			expected = -1
		)
		testthat::expect_identical(
			object = callState$covariates$rowIdField,
			expected = "row_id"
		)
	}
)

testthat::test_that(
	desc = "getDbPlceData aligns numeric IDs and cleans source resources",
	code = {
		resourceState <- new.env(parent = emptyenv())
		resourceState$disconnected <- FALSE
		resourceState$dropped <- FALSE
		resourceState$sql <- NULL
		testthat::local_mocked_bindings(
			connect = function(connectionDetails) {
				structure(.Data = list(), class = "fake")
			},
			disconnect = function(connection) {
				resourceState$disconnected <- TRUE
			},
			insertTable = function(...) invisible(NULL),
			executeSql = function(...) {
				resourceState$dropped <- TRUE
				resourceState$sql <- list(...)
				invisible(NULL)
			},
			.package = "DatabaseConnector"
		)
		testthat::local_mocked_bindings(
			extractPlcePopulation = function(
				connection,
				sourceDetails,
				studySettings,
				tempEmulationSchema
			) {
				makePopulation()
			},
			extractPlceOutcomes = function(
				connection,
				sourceDetails,
				populationTable,
				studySettings,
				tempEmulationSchema
			) {
				makeOutcomes()
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			getDbCovariateData = function(...) makeCovariateData(),
			.package = "FeatureExtraction"
		)
		plceData <- getDbPlceData(
			connectionDetails = structure(
				.Data = list(),
				class = "ConnectionDetails"
			),
			cdmDatabaseSchema = "cdm",
			cohortDatabaseSchema = "results",
			cohortTable = "cohort",
			plceStudySettings = makeStudySettings(),
			covariateSettings = makeCovariateSettings()
		)
		withr::defer(expr = Andromeda::close(plceData))
		populationIds <- dplyr::collect(plceData@population)$rowId
		outcomeIds <- dplyr::collect(plceData@outcomes)$rowId
		testthat::expect_true(object = is.double(populationIds))
		testthat::expect_true(object = all(outcomeIds %in% populationIds))
		testthat::expect_true(object = resourceState$dropped)
		testthat::expect_identical(
			object = resourceState$sql$sql,
			expected = "DROP TABLE plce_population"
		)
		testthat::expect_true(object = resourceState$disconnected)
	}
)

testthat::test_that(
	desc = "getDbPlceData disconnects after an extraction failure",
	code = {
		disconnectedState <- new.env(parent = emptyenv())
		disconnectedState$value <- FALSE
		testthat::local_mocked_bindings(
			connect = function(connectionDetails) {
				structure(.Data = list(), class = "fake")
			},
			disconnect = function(connection) {
				disconnectedState$value <- TRUE
			},
			.package = "DatabaseConnector"
		)
		testthat::local_mocked_bindings(
			extractPlcePopulation = function(
				connection,
				sourceDetails,
				studySettings,
				tempEmulationSchema
			) {
				rlang::abort("population extraction failed")
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::expect_error(
			object = getDbPlceData(
				connectionDetails = structure(
					.Data = list(),
					class = "ConnectionDetails"
				),
				cdmDatabaseSchema = "cdm",
				cohortDatabaseSchema = "results",
				cohortTable = "cohort",
				plceStudySettings = makeStudySettings(),
				covariateSettings = makeCovariateSettings()
			),
			regexp = "population extraction failed"
		)
		testthat::expect_true(object = disconnectedState$value)
	}
)
