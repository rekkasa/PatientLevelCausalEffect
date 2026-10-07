validate_extraction_args <- function(
  connection_details,
  cdm_database_schema,
  cohort_database_schema,
  cohort_table,
  cate_study_settings,
  covariate_settings,
  outcome_database_schema,
  outcome_table,
  temp_emulation_schema
) {
  scalar_text <- function(name, value) {
    if (!is.character(value) || length(value) != 1L ||
        is.na(value) || !nzchar(value)) {
      rlang::abort(
        stringr::str_c(name, " must be a nonempty character scalar.")
      )
    }
  }
  scalar_text("cdmDatabaseSchema", cdm_database_schema)
  scalar_text("cohortDatabaseSchema", cohort_database_schema)
  scalar_text("cohortTable", cohort_table)
  scalar_text("outcomeDatabaseSchema", outcome_database_schema)
  scalar_text("outcomeTable", outcome_table)
  if (!is.null(temp_emulation_schema)) {
    scalar_text("tempEmulationSchema", temp_emulation_schema)
  }
  if (!inherits(cate_study_settings, "CateStudySettings")) {
    rlang::abort("cateStudySettings must inherit from CateStudySettings.")
  }
  if (!inherits(covariate_settings, "covariateSettings")) {
    rlang::abort(
      stringr::str_c(
        "covariateSettings must inherit from FeatureExtraction ",
        "covariateSettings."
      )
    )
  }
  if (!inherits(connection_details, "ConnectionDetails")) {
    rlang::abort(
      stringr::str_c(
        "connectionDetails must inherit from",
        " DatabaseConnector::ConnectionDetails."
      )
    )
  }
  invisible(TRUE)
}

render_cate_sql <- function(
  file_name,
  connection,
  parameters,
  temp_emulation_schema
) {
  sql_path <- system.file(
    "sql",
    "sql_server",
    file_name,
    package = "OmopCate"
  )
  if (!nzchar(sql_path)) {
    sql_path <- file.path("inst", "sql", "sql_server", file_name)
  }
  sql <- stringr::str_c(readLines(sql_path, warn = FALSE), collapse = "\n")
  rendered <- rlang::exec(
    .fn = SqlRender::render,
    sql = sql,
    !!!parameters,
    warnOnMissingParameters = FALSE
  )
  dialect <- tryCatch(connection@dbms, error = function(error) "sql server")
  SqlRender::translate(
    sql = rendered,
    targetDialect = dialect,
    tempEmulationSchema = temp_emulation_schema
  )
}

extract_cate_population <- function(
  connection,
  source,
  study_settings,
  temp_emulation_schema
) {
  parameters <- list(
    cdm_database_schema = source$cdm_database_schema,
    cohort_database_schema = source$cohort_database_schema,
    cohort_table = source$cohort_table,
    target_id = study_settings$targetId,
    comparator_id = study_settings$comparatorId,
    washout_period = study_settings$washoutPeriod,
    first_exposure_only = as.integer(study_settings$firstExposureOnly)
  )
  sql <- render_cate_sql(
    file_name = "CreateCatePopulation.sql",
    connection = connection,
    parameters = parameters,
    temp_emulation_schema = temp_emulation_schema
  )
  DatabaseConnector::querySql(
    connection = connection,
    sql = sql
  )
}

extract_cate_outcomes <- function(
  connection,
  source,
  population_table,
  study_settings,
  temp_emulation_schema
) {
  parameters <- list(
    population_table = population_table,
    outcome_database_schema = source$outcome_database_schema,
    outcome_table = source$outcome_table,
    outcome_ids = study_settings$outcomeIds,
    prior_outcome_lookback = study_settings$priorOutcomeLookback
  )
  sql <- render_cate_sql(
    file_name = "GetCateOutcomes.sql",
    connection = connection,
    parameters = parameters,
    temp_emulation_schema = temp_emulation_schema
  )
  DatabaseConnector::querySql(
    connection = connection,
    sql = sql
  )
}

insert_source_table <- function(
  connection,
  table_name,
  table,
  temp_emulation_schema
) {
  DatabaseConnector::insertTable(
    connection = connection,
    tableName = table_name,
    data = table,
    dropTableIfExists = TRUE,
    createTable = TRUE,
    tempTable = TRUE,
    tempEmulationSchema = temp_emulation_schema,
    camelCaseToSnakeCase = TRUE
  )
}

drop_source_table <- function(connection, table_name) {
  DatabaseConnector::executeSql(
    connection = connection,
    sql = stringr::str_c("DROP TABLE ", table_name),
    progressBar = FALSE
  )
}

#' Extract OMOP CATE data into a local `CateData` object
#'
#' @param connectionDetails DatabaseConnector connection details.
#' @param cdmDatabaseSchema OMOP CDM schema.
#' @param cohortDatabaseSchema Schema containing treatment cohorts.
#' @param cohortTable Treatment cohort table.
#' @param cateStudySettings A `CateStudySettings` object.
#' @param covariateSettings FeatureExtraction covariate settings.
#' @param outcomeDatabaseSchema Schema containing outcome cohorts.
#' @param outcomeTable Outcome cohort table.
#' @param tempEmulationSchema Optional temporary-table emulation schema.
#' @description
#' Identifier columns are finite, nonmissing, whole-valued numeric vectors.
#' @returns An open, locally backed `CateData` object. The source connection
#'   is closed before return; callers own the local Andromeda lifecycle.
#' @section Lifecycle:
#' This extraction interface is experimental and may change before release.
#' @examples
#' \'dontrun\'{
#' getDbCateData(
#'   connectionDetails = connection_details,
#'   cdmDatabaseSchema = "cdm",
#'   cohortDatabaseSchema = "results",
#'   cohortTable = "cohort",
#'   cateStudySettings = study_settings,
#'   covariateSettings = covariate_settings
#' )
#' }
#' @export
getDbCateData <- function(
  connectionDetails,
  cdmDatabaseSchema,
  cohortDatabaseSchema,
  cohortTable,
  cateStudySettings,
  covariateSettings,
  outcomeDatabaseSchema = cohortDatabaseSchema,
  outcomeTable = cohortTable,
  tempEmulationSchema = NULL
) {
  validate_extraction_args(
    connection_details = connectionDetails,
    cdm_database_schema = cdmDatabaseSchema,
    cohort_database_schema = cohortDatabaseSchema,
    cohort_table = cohortTable,
    cate_study_settings = cateStudySettings,
    covariate_settings = covariateSettings,
    outcome_database_schema = outcomeDatabaseSchema,
    outcome_table = outcomeTable,
    temp_emulation_schema = tempEmulationSchema
  )
  connection <- NULL
  covariate_data <- NULL
  population_table <- "#omopcate_population"
  temp_table_created <- FALSE
  ownership_transferred <- FALSE
  withr::defer({
    if (!is.null(connection) && temp_table_created) {
      try(drop_source_table(connection, population_table), silent = TRUE)
    }
    if (!is.null(connection)) {
      try(DatabaseConnector::disconnect(connection), silent = TRUE)
    }
    if (!is.null(covariate_data) && !ownership_transferred) {
      try(Andromeda::close(covariate_data), silent = TRUE)
    }
  })
  with_cate_event(
    event = "extraction",
    fields = list(
      stage = "database",
      outcome_count = length(cateStudySettings$outcomeIds)
    ),
    code = {
      connection <- DatabaseConnector::connect(
        connectionDetails = connectionDetails
      )
      source <- list(
        cdm_database_schema = cdmDatabaseSchema,
        cohort_database_schema = cohortDatabaseSchema,
        cohort_table = cohortTable,
        outcome_database_schema = outcomeDatabaseSchema,
        outcome_table = outcomeTable
      )
      population <- extract_cate_population(
        connection = connection,
        source = source,
        study_settings = cateStudySettings,
        temp_emulation_schema = tempEmulationSchema
      )
      insert_source_table(
        connection = connection,
        table_name = population_table,
        table = population,
        temp_emulation_schema = tempEmulationSchema
      )
      temp_table_created <- TRUE
      outcomes <- extract_cate_outcomes(
        connection = connection,
        source = source,
        population_table = population_table,
        study_settings = cateStudySettings,
        temp_emulation_schema = tempEmulationSchema
      )
      covariate_data <- FeatureExtraction::getDbCovariateData(
        connection = connection,
        cdmDatabaseSchema = cdmDatabaseSchema,
        cohortTable = population_table,
        cohortTableIsTemp = TRUE,
        cohortIds = -1,
        rowIdField = "row_id",
        covariateSettings = covariateSettings,
        tempEmulationSchema = tempEmulationSchema
      )
      covariate_data$population <- population
      covariate_data$outcomes <- outcomes
      population_store <- covariate_data$population
      outcomes_store <- covariate_data$outcomes
      data <- new_cate_data(
        covariate_data = covariate_data,
        population = population_store,
        outcomes = outcomes_store,
        study_settings = cateStudySettings
      )
      validate_cate_data(data = data, purpose = "prediction")
      ownership_transferred <- TRUE
      data
    }
  )
}
