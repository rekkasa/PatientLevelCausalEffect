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
		learner <- createPlceLearner(plceSettings = settings)
		secondLearner <- createPlceLearner(plceSettings = settings)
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
			object = createPlceLearner(plceSettings = settings),
			regexp = "outcomeModelSettings is missing required fields"
		)
		settings <- createSLearnerSettings(outcomeId = 30L, outcomeModelSettings = model)
		settings$interactionCovariateIds <- NULL
		testthat::expect_error(
			object = createPlceLearner(plceSettings = settings),
			regexp = "plceSettings must contain all required fields"
		)
		settings <- createTLearnerSettings(
			outcomeId = 30L, targetOutcomeModelSettings = model,
			comparatorOutcomeModelSettings = model
		)
		settings$comparatorOutcomeModelSettings$outcomeType <- "continuous"
		testthat::expect_error(
			object = createPlceLearner(plceSettings = settings),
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
		learner <- createPlceLearner(plceSettings = settings)
		testthat::expect_s3_class(object = learner, class = "TLearner")
		testthat::expect_s3_class(object = learner, class = "MetaLearner")
		testthat::expect_true(object = "getModel" %in% names(learner))
		testthat::expect_error(
			object = createPlceLearner(plceSettings = list(outcomeId = 30L)),
			regexp = "plceSettings must inherit"
		)
		dualClassed <- settings
		class(dualClassed) <- c("SLearnerSettings", "TLearnerSettings")
		testthat::expect_error(
			object = createPlceLearner(plceSettings = dualClassed),
			regexp = "plceSettings"
		)
		settings$outcomeId <- 1.5
		testthat::expect_error(
			object = createPlceLearner(plceSettings = settings),
			regexp = "outcomeId"
		)
		settings <- createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = makeBoundaryModelSettings()
		)
		settings$outcomeModelSettings <- list()
		testthat::expect_error(
			object = createPlceLearner(plceSettings = settings),
			regexp = "outcomeModelSettings must be a supported OutcomeModelSettings"
		)
	}
)
