make_boundary_model_settings <- function(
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
  desc = "learner factory returns independent configured S learners",
  code = {
    settings <- createSLearnerSettings(
      outcomeId = 30L,
      modelSettings = make_boundary_model_settings()
    )
    learner <- createCateLearner(cateSettings = settings)
    second_learner <- createCateLearner(cateSettings = settings)
    summary <- list(
      class = class(learner),
      outcomeId = learner$getSettings()$outcomeId,
      isFitted = learner$isFitted()
    )
    testthat::expect_identical(
      object = summary,
      expected = list(
        class = c("SLearner", "MetaLearner", "R6"),
        outcomeId = 30L,
        isFitted = FALSE
      )
    )
    testthat::expect_identical(object = learner$getSettings(), expected = settings)
    testthat::expect_false(object = identical(learner, second_learner))
    testthat::expect_false(object = "fit" %in% names(learner))
    testthat::expect_false(object = "predict" %in% names(learner))
  }
)

testthat::test_that(
  desc = "learner factory dispatches T learners and revalidates settings",
  code = {
    settings <- createTLearnerSettings(
      outcomeId = 30L,
      targetModelSettings = make_boundary_model_settings(),
      comparatorModelSettings = make_boundary_model_settings()
    )
    learner <- createCateLearner(cateSettings = settings)
    testthat::expect_s3_class(object = learner, class = "TLearner")
    testthat::expect_s3_class(object = learner, class = "MetaLearner")
    testthat::expect_error(
      object = createCateLearner(cateSettings = list(outcomeId = 30L)),
      regexp = "cateSettings must inherit"
    )
    dual_classed <- settings
    class(dual_classed) <- c("SLearnerSettings", "TLearnerSettings")
    testthat::expect_error(
      object = createCateLearner(cateSettings = dual_classed),
      regexp = "cateSettings"
    )
    settings$outcomeId <- 1.5
    testthat::expect_error(
      object = createCateLearner(cateSettings = settings),
      regexp = "outcomeId"
    )
  }
)
