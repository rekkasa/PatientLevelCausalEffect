#' Outcome-neutral OMOP CATE data
#'
#' @slot population Treatment episodes and observation metadata.
#' @slot outcomes Outcome events retained for later outcome selection.
#' @slot studySettings A `CateStudySettings` object.
#' @details Identifier columns are finite, nonmissing, whole-valued base-R
#'   numeric vectors. Population row IDs are unique, and outcome and
#'   covariate row IDs reference the population row IDs.
#' @export
if (!methods::isClass("CovariateData")) {
  methods::setClass(Class = "CovariateData")
}
if (!methods::isClass("CateStudySettings")) {
  methods::setOldClass(Classes = "CateStudySettings")
}
methods::setClass(
  Class = "CateData",
  contains = "CovariateData",
  slots = c(
    population = "ANY",
    outcomes = "ANY",
    studySettings = "CateStudySettings"
  )
)

collect_table <- function(table) {
  if (inherits(table, "data.frame")) {
    return(table)
  }
  dplyr::collect(table)
}

required_columns <- function(table, required, table_name) {
  actual <- names(table)
  if (!identical(actual, required)) {
    rlang::abort(
      stringr::str_c(
        table_name,
        " must have columns: ",
        stringr::str_c(required, collapse = ", ")
      )
    )
  }
}

check_id_column <- function(values, column_name, table_name) {
  valid <- tryCatch(
    {
      validate_row_ids(
        row_ids = values,
        argument_name = stringr::str_c(table_name, "$", column_name),
        require_unique = FALSE
      )
      TRUE
    },
    error = function(error) FALSE
  )
  if (!valid) {
    rlang::abort(
      stringr::str_c(
        table_name,
        "$",
        column_name,
        " must contain nonmissing finite whole-number numeric values."
      )
    )
  }
}

check_cate_data_contract <- function(
  population,
  outcomes,
  covariate_data,
  study_settings,
  population_data = NULL,
  outcomes_data = NULL,
  covariates_data = NULL
) {
  if (!inherits(covariate_data, "CovariateData")) {
    rlang::abort("covariate_data must inherit from CovariateData.")
  }
  if (!inherits(study_settings, "CateStudySettings")) {
    rlang::abort("study_settings must inherit from CateStudySettings.")
  }
  if (is.null(population_data)) {
    population_data <- collect_table(population)
  }
  if (is.null(outcomes_data)) {
    outcomes_data <- collect_table(outcomes)
  }
  if (is.null(covariates_data)) {
    covariates_data <- collect_table(covariate_data$covariates)
  }
  required_columns(
    table = population_data,
    required = c(
      "rowId", "subjectId", "treatment", "cohortDefinitionId",
      "indexDate", "cohortEndDate", "observationPeriodStartDate",
      "observationPeriodEndDate", "followUpEndDate"
    ),
    table_name = "population"
  )
  required_columns(
    table = outcomes_data,
    required = c("rowId", "outcomeId", "outcomeDate", "daysToEvent"),
    table_name = "outcomes"
  )
  check_id_column(population_data$rowId, "rowId", "population")
  check_id_column(population_data$subjectId, "subjectId", "population")
  check_id_column(
    population_data$cohortDefinitionId,
    "cohortDefinitionId",
    "population"
  )
  check_id_column(outcomes_data$rowId, "rowId", "outcomes")
  check_id_column(outcomes_data$outcomeId, "outcomeId", "outcomes")
  if (anyDuplicated(population_data$rowId)) {
    rlang::abort("population$rowId must be unique.")
  }
  if (!is.integer(population_data$treatment) ||
      anyNA(population_data$treatment) ||
      !all(population_data$treatment %in% c(0L, 1L))) {
    rlang::abort("population$treatment must contain only 0L and 1L.")
  }
  population_ids <- population_data$rowId
  if (any(!outcomes_data$rowId %in% population_ids)) {
    rlang::abort("outcomes$rowId must reference population$rowId.")
  }
  if (any(!outcomes_data$outcomeId %in% study_settings$outcomeIds)) {
    rlang::abort("outcomes$outcomeId must occur in studySettings$outcomeIds.")
  }
  required_covariates <- c("rowId", "covariateId", "covariateValue")
  required_columns(
    table = covariates_data,
    required = required_covariates,
    table_name = "covariates"
  )
  check_id_column(covariates_data$rowId, "rowId", "covariates")
  check_id_column(
    covariates_data$covariateId,
    "covariateId",
    "covariates"
  )
  covariate_rows <- covariates_data$rowId
  if (any(!covariate_rows %in% population_ids)) {
    rlang::abort("covariates$rowId must reference population$rowId.")
  }
  covariate_ref <- covariate_data$covariateRef
  if (!is.null(covariate_ref)) {
    covariate_ref_data <- collect_table(covariate_ref)
    if (!is.data.frame(covariate_ref_data) ||
        !"covariateId" %in% names(covariate_ref_data)) {
      rlang::abort(
        "covariateRef must contain a covariateId column."
      )
    }
    validate_covariate_ref_ids(
      covariate_ids = covariate_ref_data$covariateId
    )
  }
  invisible(TRUE)
}

close_local_store <- function(covariate_data) {
  tryCatch(
    Andromeda::close(covariate_data),
    error = function(error) {
      invisible(error)
    }
  )
  invisible(NULL)
}

new_cate_data <- function(
  covariate_data,
  population,
  outcomes,
  study_settings
) {
  tryCatch(
    {
      check_cate_data_contract(
        population = population,
        outcomes = outcomes,
        covariate_data = covariate_data,
        study_settings = study_settings
      )
      methods::new(
        Class = "CateData",
        covariate_data,
        population = population,
        outcomes = outcomes,
        studySettings = study_settings
      )
    },
    error = function(error) {
      close_local_store(covariate_data)
      rlang::abort(conditionMessage(error), parent = error)
    }
  )
}
