MetaLearner <- R6::R6Class(
  classname = "MetaLearner",
  private = list(settings = NULL),
  public = list(
    initialize = function(cate_settings) {
      private$settings <- cate_settings
    },
    getSettings = function() {
      private$settings
    },
    isFitted = function() {
      FALSE
    }
  )
)

SLearner <- R6::R6Class(
  classname = "SLearner",
  inherit = MetaLearner
)

TLearner <- R6::R6Class(
  classname = "TLearner",
  inherit = MetaLearner
)

validate_learner_settings <- function(cate_settings) {
  is_s <- inherits(cate_settings, "SLearnerSettings")
  is_t <- inherits(cate_settings, "TLearnerSettings")
  if (is_s == is_t) {
    rlang::abort(
      stringr::str_c(
        "cateSettings must inherit from SLearnerSettings or ",
        "TLearnerSettings."
      )
    )
  }
  if (is_s) {
    validate_outcome_id(outcome_id = cate_settings$outcomeId)
    validate_model_settings(
      model_settings = cate_settings$modelSettings,
      argument_name = "modelSettings"
    )
    validate_hyperparameter_settings(
      hyperparameter_settings = cate_settings$hyperParameterSettings,
      argument_name = "hyperParameterSettings"
    )
    validate_covariate_ids(
      covariate_ids = cate_settings$interactionCovariateIds,
      argument_name = "interactionCovariateIds"
    )
  } else {
    validate_outcome_id(outcome_id = cate_settings$outcomeId)
    validate_model_settings(
      model_settings = cate_settings$targetModelSettings,
      argument_name = "targetModelSettings"
    )
    validate_model_settings(
      model_settings = cate_settings$comparatorModelSettings,
      argument_name = "comparatorModelSettings"
    )
    validate_hyperparameter_settings(
      hyperparameter_settings = cate_settings$targetHyperParameterSettings,
      argument_name = "targetHyperParameterSettings"
    )
    validate_hyperparameter_settings(
      hyperparameter_settings = cate_settings$comparatorHyperParameterSettings,
      argument_name = "comparatorHyperParameterSettings"
    )
  }
  invisible(cate_settings)
}

new_configured_learner <- function(learner_class, cate_settings) {
  learner_class$new(cate_settings = cate_settings)
}

#' Create an unfitted configured CATE learner
#'
#' @param cateSettings An `SLearnerSettings` or `TLearnerSettings` object.
#' @returns A configured, unfitted `SLearner` or `TLearner` R6 object.
#' @details Fitting and prediction methods are intentionally deferred to the
#'   subsequent learner implementation.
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
#' learner <- createCateLearner(cateSettings = settings)
#' stopifnot(!learner$isFitted())
#' @export
createCateLearner <- function(cateSettings) {
  result <- tryCatch(
    {
      validate_learner_settings(cate_settings = cateSettings)
      learner_class <- if (inherits(cateSettings, "SLearnerSettings")) {
        SLearner
      } else {
        TLearner
      }
      new_configured_learner(
        learner_class = learner_class,
        cate_settings = cateSettings
      )
    },
    error = function(error) {
      log_cate_event(
        level = "error",
        event = "validation.failed",
        fields = list(stage = "learner")
      )
      stop(error)
    }
  )
  learner_type <- if (inherits(cateSettings, "SLearnerSettings")) {
    "S"
  } else {
    "T"
  }
  log_cate_event(
    level = "info",
    event = "learner.created",
    fields = list(
      learner_type = learner_type,
      outcome_id = result$getSettings()$outcomeId
    )
  )
  result
}
