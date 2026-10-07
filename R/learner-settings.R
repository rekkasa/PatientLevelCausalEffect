#' Create binary S-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param modelSettings A binary PatientLevelPrediction modelSettings object.
#' @param hyperParameterSettings Optional hyperparameterSettings object.
#' @param interactionCovariateIds Optional explicit covariate identifiers.
#' @returns A classed `SLearnerSettings` list.
#' @examples
#' model <- structure(
#'   list(fitFunction = "fit", param = list(),
#'        settings = list(modelType = "binary")),
#'   class = "modelSettings"
#' )
#' settings <- createSLearnerSettings(
#'   outcomeId = 30L,
#'   modelSettings = model
#' )
#' stopifnot(inherits(settings, "SLearnerSettings"))
#' @export
createSLearnerSettings <- function(
  outcomeId,
  modelSettings,
  hyperParameterSettings = NULL,
  interactionCovariateIds = NULL
) {
  result <- tryCatch(
    {
      outcome_id <- validate_outcome_id(outcome_id = outcomeId)
      validate_model_settings(
        model_settings = modelSettings,
        argument_name = "modelSettings"
      )
      validate_hyperparameter_settings(
        hyperparameter_settings = hyperParameterSettings,
        argument_name = "hyperParameterSettings"
      )
      interaction_ids <- if (missing(interactionCovariateIds)) {
        NULL
      } else if (is.null(interactionCovariateIds)) {
        rlang::abort(
          "interactionCovariateIds must not be an empty vector."
        )
      } else {
        validate_covariate_ids(
          covariate_ids = interactionCovariateIds,
          argument_name = "interactionCovariateIds"
        )
      }
      settings <- list(
        outcomeId = outcome_id,
        modelSettings = modelSettings,
        hyperParameterSettings = hyperParameterSettings,
        interactionCovariateIds = interaction_ids
      )
      class(settings) <- "SLearnerSettings"
      settings
    },
    error = function(error) {
      log_cate_event(
        level = "error",
        event = "validation.failed",
        fields = list(stage = "settings.s")
      )
      stop(error = error)
    }
  )
  log_cate_event(
    level = "info",
    event = "settings.s.created",
    fields = list(learner_type = "S", outcome_id = result$outcomeId)
  )
  result
}

#' Create binary T-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param targetModelSettings Binary target-arm modelSettings object.
#' @param comparatorModelSettings Binary comparator-arm modelSettings object.
#' @param targetHyperParameterSettings Optional target tuning settings.
#' @param comparatorHyperParameterSettings Optional comparator tuning settings.
#' @returns A classed `TLearnerSettings` list.
#' @examples
#' model <- structure(
#'   list(fitFunction = "fit", param = list(),
#'        settings = list(modelType = "binary")),
#'   class = "modelSettings"
#' )
#' settings <- createTLearnerSettings(
#'   outcomeId = 30L,
#'   targetModelSettings = model,
#'   comparatorModelSettings = model
#' )
#' stopifnot(inherits(settings, "TLearnerSettings"))
#' @export
createTLearnerSettings <- function(
  outcomeId,
  targetModelSettings,
  comparatorModelSettings,
  targetHyperParameterSettings = NULL,
  comparatorHyperParameterSettings = NULL
) {
  result <- tryCatch(
    {
      outcome_id <- validate_outcome_id(outcome_id = outcomeId)
      validate_model_settings(
        model_settings = targetModelSettings,
        argument_name = "targetModelSettings"
      )
      validate_model_settings(
        model_settings = comparatorModelSettings,
        argument_name = "comparatorModelSettings"
      )
      validate_hyperparameter_settings(
        hyperparameter_settings = targetHyperParameterSettings,
        argument_name = "targetHyperParameterSettings"
      )
      validate_hyperparameter_settings(
        hyperparameter_settings = comparatorHyperParameterSettings,
        argument_name = "comparatorHyperParameterSettings"
      )
      settings <- list(
        outcomeId = outcome_id,
        targetModelSettings = targetModelSettings,
        targetHyperParameterSettings = targetHyperParameterSettings,
        comparatorModelSettings = comparatorModelSettings,
        comparatorHyperParameterSettings = comparatorHyperParameterSettings
      )
      class(settings) <- "TLearnerSettings"
      settings
    },
    error = function(error) {
      log_cate_event(
        level = "error",
        event = "validation.failed",
        fields = list(stage = "settings.t")
      )
      stop(error = error)
    }
  )
  log_cate_event(
    level = "info",
    event = "settings.t.created",
    fields = list(learner_type = "T", outcome_id = result$outcomeId)
  )
  result
}

validate_outcome_id <- function(
  outcome_id,
  argument_name = "outcomeId"
) {
  valid <- is.numeric(outcome_id) && is.null(dim(outcome_id)) &&
    length(outcome_id) == 1L && !is.na(outcome_id) &&
    is.finite(outcome_id) && outcome_id == floor(outcome_id) &&
    outcome_id > 0
  if (!valid) {
    rlang::abort(
      stringr::str_c(argument_name, " must be one positive whole number.")
    )
  }
  as.integer(outcome_id)
}

validate_model_settings <- function(model_settings, argument_name) {
  if (!inherits(model_settings, "modelSettings")) {
    rlang::abort(
      stringr::str_c(argument_name, " must inherit from modelSettings.")
    )
  }
  complete <- is.list(model_settings) &&
    all(c("fitFunction", "param", "settings") %in% names(model_settings)) &&
    length(model_settings$fitFunction) > 0L &&
    !is.null(model_settings$param) && !is.null(model_settings$settings)
  if (!complete) {
    rlang::abort(stringr::str_c(argument_name, " is incomplete."))
  }
  if (!identical(model_settings$settings$modelType, "binary")) {
    rlang::abort(
      stringr::str_c(argument_name, " must configure a binary outcome model.")
    )
  }
  invisible(model_settings)
}

validate_hyperparameter_settings <- function(
  hyperparameter_settings,
  argument_name
) {
  if (!is.null(hyperparameter_settings) &&
      !inherits(hyperparameter_settings, "hyperparameterSettings")) {
    rlang::abort(
      stringr::str_c(
        argument_name,
        " must inherit from hyperparameterSettings."
      )
    )
  }
  invisible(hyperparameter_settings)
}

validate_covariate_ids <- function(
  covariate_ids,
  argument_name,
  allow_null = TRUE
) {
  if (is.null(covariate_ids) && allow_null) {
    return(NULL)
  }
  valid <- is.numeric(covariate_ids) && is.null(dim(covariate_ids)) &&
    length(covariate_ids) > 0L && !anyNA(covariate_ids) &&
    all(is.finite(covariate_ids)) &&
    all(covariate_ids == floor(covariate_ids)) &&
    all(covariate_ids > 0) && !anyDuplicated(covariate_ids)
  if (!valid) {
    rlang::abort(
      stringr::str_c(
        argument_name,
        " must contain unique positive whole-number numeric values."
      )
    )
  }
  unclass(as.numeric(covariate_ids))
}
