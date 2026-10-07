validate_row_ids <- function(
  row_ids,
  argument_name,
  require_unique = TRUE
) {
  valid <- is.numeric(row_ids) &&
    is.null(dim(row_ids)) && is.null(attributes(row_ids)) &&
    !inherits(row_ids, "integer64") && length(row_ids) > 0L &&
    !anyNA(row_ids) && all(is.finite(row_ids)) &&
    all(row_ids == floor(row_ids))
  if (valid && require_unique) {
    valid <- !anyDuplicated(row_ids)
  }
  if (!valid) {
    rlang::abort(
      stringr::str_c(
        argument_name,
        " must be nonempty finite, unique whole-number numeric values."
      )
    )
  }
  invisible(row_ids)
}

validate_covariate_ref_ids <- function(
  covariate_ids
) {
  valid <- is.numeric(covariate_ids) &&
    is.null(dim(covariate_ids)) && is.null(attributes(covariate_ids)) &&
    !inherits(covariate_ids, "integer64") && !anyNA(covariate_ids) &&
    all(is.finite(covariate_ids)) &&
    all(covariate_ids == floor(covariate_ids)) &&
    !anyDuplicated(covariate_ids)
  if (!valid) {
    rlang::abort(
      stringr::str_c(
        "covariateRef$covariateId must contain unique finite ",
        "whole-number numeric values."
      )
    )
  }
  invisible(covariate_ids)
}

validate_binary_values <- function(values, argument_name) {
  valid <- (is.integer(values) || is.double(values)) &&
    is.null(dim(values)) && length(values) > 0L && !anyNA(values) &&
    all(is.finite(values)) && all(values == floor(values)) &&
    all(values %in% c(0, 1))
  if (!valid) {
    rlang::abort(
      stringr::str_c(argument_name, " must contain only 0 and 1.")
    )
  }
  invisible(values)
}

create_feature_schema <- function(covariate_ref) {
  covariate_ref_data <- collect_table(covariate_ref)
  if (!is.data.frame(covariate_ref_data) ||
      !"covariateId" %in% names(covariate_ref_data)) {
    rlang::abort("covariateRef must contain a covariateId column.")
  }
  ids <- covariate_ref_data$covariateId
  validate_covariate_ref_ids(covariate_ids = ids)
  ids <- sort(as.numeric(ids))
  structure(
    list(covariateIds = ids),
    class = "CateFeatureSchema"
  )
}

validate_feature_schema <- function(covariate_ref, feature_schema) {
  if (!inherits(feature_schema, "CateFeatureSchema") ||
      !is.list(feature_schema) || is.null(feature_schema$covariateIds)) {
    rlang::abort("feature_schema must inherit from CateFeatureSchema.")
  }
  reference <- create_feature_schema(covariate_ref)$covariateIds
  expected <- sort(feature_schema$covariateIds)
  if (!identical(reference, expected)) {
    missing_ids <- setdiff(expected, reference)
    unexpected_ids <- setdiff(reference, expected)
    rlang::abort(
      stringr::str_c(
        "Feature schema mismatch; missing IDs: ",
        stringr::str_c(missing_ids, collapse = ", "),
        "; unexpected IDs: ",
        stringr::str_c(unexpected_ids, collapse = ", ")
      )
    )
  }
  invisible(TRUE)
}

validate_probabilities <- function(row_ids, mu0, mu1) {
  validate_row_ids(row_ids = row_ids, argument_name = "row_ids")
  valid <- (is.integer(mu0) || is.double(mu0)) &&
    (is.integer(mu1) || is.double(mu1)) && is.null(dim(mu0)) &&
    is.null(dim(mu1)) && length(mu0) == length(row_ids) &&
    length(mu1) == length(row_ids) && !anyNA(mu0) && !anyNA(mu1) &&
    all(is.finite(mu0)) && all(is.finite(mu1)) &&
    all(mu0 >= 0 & mu0 <= 1) && all(mu1 >= 0 & mu1 <= 1)
  if (!valid) {
    rlang::abort("mu0 and mu1 must be finite numeric probabilities.")
  }
  invisible(TRUE)
}

validate_fitted_state <- function(is_fitted) {
  if (!is.logical(is_fitted) || length(is_fitted) != 1L ||
      is.na(is_fitted) || !identical(is_fitted, TRUE)) {
    rlang::abort("Call fit() before predict().")
  }
  invisible(TRUE)
}

validate_cate_data <- function(
  data,
  purpose = c("training", "prediction"),
  outcome_id = NULL,
  feature_schema = NULL
) {
  purpose <- match.arg(purpose)
  result <- tryCatch(
    {
      if (!methods::is(data, "CateData")) {
        rlang::abort("data must inherit from CateData.")
      }
      population <- collect_table(data@population)
      outcomes <- collect_table(data@outcomes)
      covariates <- collect_table(data$covariates)
      check_cate_data_contract(
        population = data@population,
        outcomes = data@outcomes,
        covariate_data = data,
        study_settings = data@studySettings,
        population_data = population,
        outcomes_data = outcomes,
        covariates_data = covariates
      )
      if (purpose == "training") {
        selected_id <- validate_outcome_id(outcome_id = outcome_id)
        if (!selected_id %in% data@studySettings$outcomeIds ||
            !selected_id %in% outcomes$outcomeId) {
          rlang::abort("outcome_id must occur in study settings and outcomes.")
        }
        validate_binary_values(
          values = population$treatment,
          argument_name = "population$treatment"
        )
        if (!all(c(0, 1) %in% population$treatment)) {
          rlang::abort("population$treatment must contain both treatment arms.")
        }
      }
      if (!is.null(feature_schema)) {
        validate_feature_schema(
          covariate_ref = data$covariateRef,
          feature_schema = feature_schema
        )
      }
      invisible(data)
    },
    error = function(error) {
      log_cate_event(
        level = "error",
        event = "validation.failed",
        fields = list(stage = purpose)
      )
      stop(error = error)
    }
  )
  invisible(result)
}

log_cate_event <- function(
  level = c("info", "warn", "error", "debug"),
  event,
  fields = list()
) {
  level <- match.arg(level)
  valid_event <- is.character(event) && length(event) == 1L &&
    !is.na(event) && stringr::str_detect(
      event,
      "^[a-z][a-z0-9_]*(\\.[a-z][a-z0-9_]*)*$"
    )
  valid_fields <- validate_operational_fields(fields = fields)
  if (!valid_event || !valid_fields) {
    rlang::abort("event and fields must be valid operational metadata.")
  }
  fields <- fields[order(names(fields))]
  field_text <- if (length(fields) == 0L) {
    character()
  } else {
    purrr::map2_chr(
      .x = names(fields),
      .y = fields,
      .f = function(name, value) stringr::str_c(name, "=", value)
    )
  }
  message <- stringr::str_c(
    "OmopCate event=", event,
    if (length(field_text) > 0L) {
      stringr::str_c(" ", stringr::str_c(field_text, collapse = " "))
    } else {
      ""
    }
  )
  logger <- switch(
    level,
    info = ParallelLogger::logInfo,
    warn = ParallelLogger::logWarn,
    error = ParallelLogger::logError,
    debug = ParallelLogger::logDebug
  )
  tryCatch(
    logger(message = message),
    error = function(error) {
      try(
        warning(message = "OmopCate logging failed."),
        silent = TRUE
      )
      invisible(NULL)
    }
  )
  invisible(NULL)
}

validate_operational_fields <- function(
  fields
) {
  is_text_scalar <- function(
    value
  ) {
    is.character(value) &&
      is.null(dim(value)) &&
      length(value) == 1L &&
      !is.na(value) &&
      nzchar(value)
  }
  is_identifier_scalar <- function(
    value
  ) {
    is.numeric(value) &&
      is.null(dim(value)) &&
      length(value) == 1L &&
      !inherits(value, "integer64") &&
      !is.na(value) &&
      is.finite(value) &&
      value == floor(value) &&
      value > 0
  }
  is_count_scalar <- function(
    value
  ) {
    is.numeric(value) &&
      is.null(dim(value)) &&
      length(value) == 1L &&
      !inherits(value, "integer64") &&
      !is.na(value) &&
      is.finite(value) &&
      value == floor(value) &&
      value >= 0
  }
  is_elapsed_scalar <- function(
    value
  ) {
    is.numeric(value) &&
      is.null(dim(value)) &&
      length(value) == 1L &&
      !inherits(value, "integer64") &&
      !is.na(value) &&
      is.finite(value) &&
      value >= 0
  }
  validators <- list(
    learner_type = is_text_scalar,
    outcome_id = is_identifier_scalar,
    stage = is_text_scalar,
    row_count = is_count_scalar,
    feature_count = is_count_scalar,
    outcome_count = is_count_scalar,
    elapsed_seconds = is_elapsed_scalar
  )
  valid <- is.list(fields) &&
    (length(fields) == 0L || !is.null(names(fields))) &&
    !anyNA(names(fields)) &&
    !anyDuplicated(names(fields)) &&
    all(names(fields) %in% names(validators))
  if (valid && length(fields) > 0L) {
    valid <- all(purrr::map_lgl(
      .x = names(fields),
      .f = function(name) rlang::exec(
        .fn = validators[[name]],
        value = fields[[name]]
      )
    ))
  }
  if (!valid) {
    return(FALSE)
  }
  TRUE
}

with_cate_event <- function(event, fields, code) {
  started <- stringr::str_c(event, ".started")
  completed <- stringr::str_c(event, ".completed")
  failed <- stringr::str_c(event, ".failed")
  log_cate_event(level = "info", event = started, fields = fields)
  start_time <- proc.time()[["elapsed"]]
  tryCatch(
    {
      value <- force(code)
      elapsed <- proc.time()[["elapsed"]] - start_time
      log_cate_event(
        level = "info",
        event = completed,
        fields = c(fields, list(elapsed_seconds = elapsed))
      )
      value
    },
    error = function(error) {
      log_cate_event(level = "error", event = failed, fields = fields)
      stop(error = error)
    }
  )
}
