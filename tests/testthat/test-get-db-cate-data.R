testthat::test_that(
  desc = "getDbCateData validates covariate settings before connecting",
  code = {
    connected_state <- new.env(parent = emptyenv())
    connected_state$value <- FALSE
    testthat::local_mocked_bindings(
      connect = function(connection_details) {
        connected_state$value <- TRUE
        structure(list(), class = "fake")
      },
      .package = "DatabaseConnector"
    )
    testthat::expect_error(
      object = getDbCateData(
        connectionDetails = structure(list(), class = "ConnectionDetails"),
        cdmDatabaseSchema = "cdm",
        cohortDatabaseSchema = "results",
        cohortTable = "cohort",
        cateStudySettings = make_study_settings(),
        covariateSettings = structure(list(), class = "CovariateSettings")
      ),
      regexp = "covariateSettings"
    )
    testthat::expect_false(object = connected_state$value)
    testthat::expect_silent(
      object = OmopCate:::validate_extraction_args(
        connection_details = structure(list(), class = "ConnectionDetails"),
        cdm_database_schema = "cdm",
        cohort_database_schema = "results",
        cohort_table = "cohort",
        cate_study_settings = make_study_settings(),
        covariate_settings = make_covariate_settings(),
        outcome_database_schema = "results",
        outcome_table = "cohort",
        temp_emulation_schema = NULL
      )
    )
  }
)

testthat::test_that(
  desc = "getDbCateData emits sanitized extraction lifecycle events",
  code = {
    event_state <- new.env(parent = emptyenv())
    event_state$events <- list()
    testthat::local_mocked_bindings(
      connect = function(connectionDetails) structure(list(), class = "fake"),
      disconnect = function(connection) invisible(NULL),
      insertTable = function(...) invisible(NULL),
      executeSql = function(...) invisible(NULL),
      .package = "DatabaseConnector"
    )
    testthat::local_mocked_bindings(
      extract_cate_population = function(
        connection,
        source,
        study_settings,
        temp_emulation_schema
      ) {
        make_population()
      },
      extract_cate_outcomes = function(
        connection,
        source,
        population_table,
        study_settings,
        temp_emulation_schema
      ) {
        make_outcomes()
      },
      log_cate_event = function(
        level,
        event,
        fields
      ) {
        event_state$events[[length(event_state$events) + 1L]] <- list(
          level = level,
          event = event,
          fields = fields
        )
      },
      .package = "OmopCate"
    )
    testthat::local_mocked_bindings(
      getDbCovariateData = function(...) make_covariate_data(),
      .package = "FeatureExtraction"
    )
    cate_data <- getDbCateData(
      connectionDetails = structure(list(), class = "ConnectionDetails"),
      cdmDatabaseSchema = "cdm",
      cohortDatabaseSchema = "results",
      cohortTable = "cohort",
      cateStudySettings = make_study_settings(),
      covariateSettings = make_covariate_settings()
    )
    withr::defer(Andromeda::close(cate_data))
    testthat::expect_identical(
      object = purrr::map_chr(
        .x = event_state$events,
        .f = "event"
      ),
      expected = c("extraction.started", "extraction.completed")
    )
    testthat::expect_identical(
      object = event_state$events[[1]]$fields,
      expected = list(
        stage = "database",
        outcome_count = 2L
      )
    )
    testthat::expect_identical(
      object = event_state$events[[2]]$fields[c("stage", "outcome_count")],
      expected = list(
        stage = "database",
        outcome_count = 2L
      )
    )
    testthat::expect_length(
      object = event_state$events[[2]]$fields$elapsed_seconds,
      n = 1L
    )
    testthat::expect_true(
      object = is.finite(event_state$events[[2]]$fields$elapsed_seconds)
    )
    testthat::expect_gte(
      object = event_state$events[[2]]$fields$elapsed_seconds,
      expected = 0
    )
  }
)

testthat::test_that(
  desc = "getDbCateData supplies required extraction integration arguments",
  code = {
    call_state <- new.env(parent = emptyenv())
    call_state$insert <- NULL
    call_state$covariates <- NULL
    testthat::local_mocked_bindings(
      connect = function(connectionDetails) structure(list(), class = "fake"),
      disconnect = function(connection) invisible(NULL),
      insertTable = function(...) {
        call_state$insert <- list(...)
        invisible(NULL)
      },
      executeSql = function(...) invisible(NULL),
      .package = "DatabaseConnector"
    )
    testthat::local_mocked_bindings(
      extract_cate_population = function(
        connection,
        source,
        study_settings,
        temp_emulation_schema
      ) {
        make_population()
      },
      extract_cate_outcomes = function(
        connection,
        source,
        population_table,
        study_settings,
        temp_emulation_schema
      ) {
        make_outcomes()
      },
      .package = "OmopCate"
    )
    testthat::local_mocked_bindings(
      getDbCovariateData = function(...) {
        call_state$covariates <- list(...)
        make_covariate_data()
      },
      .package = "FeatureExtraction"
    )
    cate_data <- getDbCateData(
      connectionDetails = structure(list(), class = "ConnectionDetails"),
      cdmDatabaseSchema = "cdm",
      cohortDatabaseSchema = "results",
      cohortTable = "cohort",
      cateStudySettings = make_study_settings(),
      covariateSettings = make_covariate_settings(),
      tempEmulationSchema = "scratch"
    )
    withr::defer(Andromeda::close(cate_data))
    testthat::expect_true(object = call_state$insert$tempTable)
    testthat::expect_true(object = call_state$insert$camelCaseToSnakeCase)
    testthat::expect_identical(
      object = call_state$insert$tempEmulationSchema,
      expected = "scratch"
    )
    testthat::expect_identical(
      object = names(call_state$covariates),
      expected = c(
        "connection", "cdmDatabaseSchema", "cohortTable",
        "cohortTableIsTemp", "cohortIds", "rowIdField",
        "covariateSettings", "tempEmulationSchema"
      )
    )
    testthat::expect_true(object = call_state$covariates$cohortTableIsTemp)
    testthat::expect_identical(
      object = call_state$covariates$cohortIds,
      expected = -1
    )
    testthat::expect_identical(
      object = call_state$covariates$rowIdField,
      expected = "row_id"
    )
  }
)

testthat::test_that(
  desc = "getDbCateData aligns numeric IDs and cleans source resources",
  code = {
    resource_state <- new.env(parent = emptyenv())
    resource_state$disconnected <- FALSE
    resource_state$dropped <- FALSE
    testthat::local_mocked_bindings(
      connect = function(connectionDetails) structure(list(), class = "fake"),
      disconnect = function(connection) {
        resource_state$disconnected <- TRUE
      },
      insertTable = function(...) invisible(NULL),
      executeSql = function(...) {
        resource_state$dropped <- TRUE
        invisible(NULL)
      },
      .package = "DatabaseConnector"
    )
    testthat::local_mocked_bindings(
      extract_cate_population = function(
        connection,
        source,
        study_settings,
        temp_emulation_schema
      ) {
        make_population()
      },
      extract_cate_outcomes = function(
        connection,
        source,
        population_table,
        study_settings,
        temp_emulation_schema
      ) {
        make_outcomes()
      },
      .package = "OmopCate"
    )
    testthat::local_mocked_bindings(
      getDbCovariateData = function(...) make_covariate_data(),
      .package = "FeatureExtraction"
    )
    cate_data <- getDbCateData(
      connectionDetails = structure(list(), class = "ConnectionDetails"),
      cdmDatabaseSchema = "cdm",
      cohortDatabaseSchema = "results",
      cohortTable = "cohort",
      cateStudySettings = make_study_settings(),
      covariateSettings = make_covariate_settings()
    )
    withr::defer(Andromeda::close(cate_data))
    population_ids <- dplyr::collect(cate_data@population)$rowId
    outcome_ids <- dplyr::collect(cate_data@outcomes)$rowId
    testthat::expect_true(object = is.double(population_ids))
    testthat::expect_true(object = all(outcome_ids %in% population_ids))
    testthat::expect_true(object = resource_state$dropped)
    testthat::expect_true(object = resource_state$disconnected)
  }
)

testthat::test_that(
  desc = "getDbCateData disconnects after an extraction failure",
  code = {
    disconnected_state <- new.env(parent = emptyenv())
    disconnected_state$value <- FALSE
    testthat::local_mocked_bindings(
      connect = function(connectionDetails) structure(list(), class = "fake"),
      disconnect = function(connection) {
        disconnected_state$value <- TRUE
      },
      .package = "DatabaseConnector"
    )
    testthat::local_mocked_bindings(
      extract_cate_population = function(
        connection,
        source,
        study_settings,
        temp_emulation_schema
      ) {
        rlang::abort("population extraction failed")
      },
      .package = "OmopCate"
    )
    testthat::expect_error(
      object = getDbCateData(
        connectionDetails = structure(list(), class = "ConnectionDetails"),
        cdmDatabaseSchema = "cdm",
        cohortDatabaseSchema = "results",
        cohortTable = "cohort",
        cateStudySettings = make_study_settings(),
        covariateSettings = make_covariate_settings()
      ),
      regexp = "population extraction failed"
    )
    testthat::expect_true(object = disconnected_state$value)
  }
)
