make_model_settings <- function(
  model_type = "binary"
) {
  structure(
    list(
      fitFunction = "fit",
      param = list(),
      settings = list(modelType = model_type)
    ),
    class = "modelSettings"
  )
}

testthat::test_that(
  desc = "S learner settings preserve the documented settings record",
  code = {
    model <- make_model_settings()
    expected <- structure(
      list(
        outcomeId = 30L,
        modelSettings = model,
        hyperParameterSettings = NULL,
        interactionCovariateIds = c(1001, 1002)
      ),
      class = "SLearnerSettings"
    )
    settings <- createSLearnerSettings(
      outcomeId = 30,
      modelSettings = model,
      interactionCovariateIds = c(1001, 1002)
    )
    testthat::expect_identical(
      object = settings,
      expected = expected
    )
    testthat::expect_null(object = settings$hyperParameterSettings)
  }
)

testthat::test_that(
  desc = "S learner settings retain valid optional settings and interactions",
  code = {
    tuning <- structure(list(), class = "hyperparameterSettings")
    settings <- createSLearnerSettings(
      outcomeId = 30L,
      modelSettings = make_model_settings(),
      hyperParameterSettings = tuning,
      interactionCovariateIds = c(2, 1)
    )
    testthat::expect_identical(
      object = settings$hyperParameterSettings,
      expected = tuning
    )
    testthat::expect_identical(
      object = settings$interactionCovariateIds,
      expected = c(2, 1)
    )
  }
)

testthat::test_that(
  desc = "S learner settings reject invalid outcome models and interactions",
  code = {
    invalid_outcomes <- list(NULL, 0, -1, 1.5, Inf, c(1, 2))
    purrr::walk(
      .x = invalid_outcomes,
      .f = function(value) {
        testthat::expect_error(
          object = createSLearnerSettings(
            outcomeId = value,
            modelSettings = make_model_settings()
          ),
          regexp = "outcomeId"
        )
      }
    )
    testthat::expect_error(
      object = createSLearnerSettings(
        outcomeId = 30L,
        modelSettings = structure(list(), class = "modelSettings")
      ),
      regexp = "modelSettings"
    )
    testthat::expect_error(
      object = createSLearnerSettings(
        outcomeId = 30L,
        modelSettings = make_model_settings(model_type = "survival")
      ),
      regexp = "binary outcome"
    )
    testthat::expect_error(
      object = createSLearnerSettings(
        outcomeId = 30L,
        modelSettings = make_model_settings(),
        hyperParameterSettings = list()
      ),
      regexp = "hyperParameterSettings"
    )
    invalid_interactions <- list(c(), c(1, 1), c(1, NA), c(1, 1.5), c(0, 1))
    purrr::walk(
      .x = invalid_interactions,
      .f = function(value) {
        testthat::expect_error(
          object = createSLearnerSettings(
            outcomeId = 30L,
            modelSettings = make_model_settings(),
            interactionCovariateIds = value
          ),
          regexp = "interactionCovariateIds"
        )
      }
    )
  }
)

testthat::test_that(
  desc = "T learner settings preserve independent arm configurations",
  code = {
    target <- make_model_settings()
    comparator <- make_model_settings()
    expected <- structure(
      list(
        outcomeId = 30L,
        targetModelSettings = target,
        targetHyperParameterSettings = NULL,
        comparatorModelSettings = comparator,
        comparatorHyperParameterSettings = NULL
      ),
      class = "TLearnerSettings"
    )
    settings <- createTLearnerSettings(
      outcomeId = 30L,
      targetModelSettings = target,
      comparatorModelSettings = comparator
    )
    testthat::expect_identical(object = settings, expected = expected)
    testthat::expect_false(object = "interactionCovariateIds" %in% names(settings))
  }
)

testthat::test_that(
  desc = "T learner settings validate each arm and optional tuning",
  code = {
    tuning <- structure(list(), class = "hyperparameterSettings")
    settings <- createTLearnerSettings(
      outcomeId = 30,
      targetModelSettings = make_model_settings(),
      comparatorModelSettings = make_model_settings(),
      targetHyperParameterSettings = tuning,
      comparatorHyperParameterSettings = tuning
    )
    testthat::expect_identical(
      object = settings$targetHyperParameterSettings,
      expected = tuning
    )
    testthat::expect_error(
      object = createTLearnerSettings(
        outcomeId = c(30L, 40L),
        targetModelSettings = make_model_settings(),
        comparatorModelSettings = make_model_settings()
      ),
      regexp = "outcomeId must be one positive whole number"
    )
    testthat::expect_error(
      object = createTLearnerSettings(
        outcomeId = 30L,
        targetModelSettings = make_model_settings(model_type = "survival"),
        comparatorModelSettings = make_model_settings()
      ),
      regexp = "targetModelSettings"
    )
    testthat::expect_error(
      object = createTLearnerSettings(
        outcomeId = 30L,
        targetModelSettings = make_model_settings(),
        comparatorModelSettings = structure(list(), class = "modelSettings")
      ),
      regexp = "comparatorModelSettings"
    )
  }
)
