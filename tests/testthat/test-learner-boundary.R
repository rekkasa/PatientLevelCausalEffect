makeBoundaryModelSettings <- function() {
	createPlpOutcomeModelSettings(modelSettings = structure(
		.Data = list(
			param = list(),
			settings = list(modelType = "binary")
		),
		class = "modelSettings"
	))
}

testthat::test_that(
	desc = "learner factory returns independent configured S learners",
	code = {
		settings <- createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = makeBoundaryModelSettings()
		)
		learner <- createCateLearner(cateSettings = settings)
		secondLearner <- createCateLearner(cateSettings = settings)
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
		testthat::expect_identical(
			object = learner$getSettings(),
			expected = settings
		)
		testthat::expect_false(
			object = identical(x = learner, y = secondLearner)
		)
		testthat::expect_true(object = "fit" %in% names(learner))
		testthat::expect_true(object = "predict" %in% names(learner))
		testthat::expect_true(object = "getModel" %in% names(learner))
	}
)

testthat::test_that(
	desc = "learner factory rejects corrupted and incomplete backend-neutral records",
	code = {
		model <- createGlmnetOutcomeModelSettings()
		settings <- createSLearnerSettings(outcomeId = 30L, outcomeModelSettings = model)
		settings$outcomeModelSettings$lambda <- NULL
		testthat::expect_error(
			object = createCateLearner(cateSettings = settings),
			regexp = "outcomeModelSettings is missing required fields"
		)
		settings <- createSLearnerSettings(outcomeId = 30L, outcomeModelSettings = model)
		settings$interactionCovariateIds <- NULL
		testthat::expect_error(
			object = createCateLearner(cateSettings = settings),
			regexp = "cateSettings must contain all required fields"
		)
		settings <- createTLearnerSettings(
			outcomeId = 30L, targetOutcomeModelSettings = model,
			comparatorOutcomeModelSettings = model
		)
		settings$comparatorOutcomeModelSettings$outcomeType <- "continuous"
		testthat::expect_error(
			object = createCateLearner(cateSettings = settings),
			regexp = "comparatorOutcomeModelSettings must specify a binary outcome model"
		)
	}
)

testthat::test_that(
	desc = "learner factory dispatches T learners and revalidates settings",
	code = {
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeBoundaryModelSettings(),
			comparatorOutcomeModelSettings = makeBoundaryModelSettings()
		)
		learner <- createCateLearner(cateSettings = settings)
		testthat::expect_s3_class(object = learner, class = "TLearner")
		testthat::expect_s3_class(object = learner, class = "MetaLearner")
		testthat::expect_true(object = "getModel" %in% names(learner))
		testthat::expect_error(
			object = createCateLearner(cateSettings = list(outcomeId = 30L)),
			regexp = "cateSettings must inherit"
		)
		dualClassed <- settings
		class(dualClassed) <- c("SLearnerSettings", "TLearnerSettings")
		testthat::expect_error(
			object = createCateLearner(cateSettings = dualClassed),
			regexp = "cateSettings"
		)
		settings$outcomeId <- 1.5
		testthat::expect_error(
			object = createCateLearner(cateSettings = settings),
			regexp = "outcomeId"
		)
		settings <- createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = makeBoundaryModelSettings()
		)
		settings$outcomeModelSettings <- list()
		testthat::expect_error(
			object = createCateLearner(cateSettings = settings),
			regexp = "outcomeModelSettings must be a supported OutcomeModelSettings"
		)
	}
)
