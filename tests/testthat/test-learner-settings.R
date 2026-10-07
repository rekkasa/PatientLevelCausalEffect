makeModelSettings <- function(modelType = "binary") {
	structure(
		.Data = list(
			fitFunction = "fit",
			param = list(),
			settings = list(modelType = modelType)
		),
		class = "modelSettings"
	)
}

testthat::test_that(
	desc = "S learner settings preserve the documented settings record",
	code = {
		model <- makeModelSettings()
		expected <- structure(
			.Data = list(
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
		tuning <- structure(.Data = list(), class = "hyperparameterSettings")
		settings <- createSLearnerSettings(
			outcomeId = 30L,
			modelSettings = makeModelSettings(),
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
		invalidOutcomes <- list(NULL, 0, -1, 1.5, Inf, c(1, 2))
		purrr::walk(
			.x = invalidOutcomes,
			.f = function(value) {
				testthat::expect_error(
					object = createSLearnerSettings(
						outcomeId = value,
						modelSettings = makeModelSettings()
					),
					regexp = "outcomeId"
				)
			}
		)
		testthat::expect_error(
			object = createSLearnerSettings(
				outcomeId = 30L,
				modelSettings = structure(.Data = list(), class = "modelSettings")
			),
			regexp = "modelSettings"
		)
		testthat::expect_error(
			object = createSLearnerSettings(
				outcomeId = 30L,
				modelSettings = makeModelSettings(modelType = "survival")
			),
			regexp = "binary outcome"
		)
		testthat::expect_error(
			object = createSLearnerSettings(
				outcomeId = 30L,
				modelSettings = makeModelSettings(),
				hyperParameterSettings = list()
			),
			regexp = "hyperParameterSettings"
		)
		invalidInteractions <- list(
			c(),
			c(1, 1),
			c(1, NA),
			c(1, 1.5),
			c(0, 1)
		)
		purrr::walk(
			.x = invalidInteractions,
			.f = function(value) {
				testthat::expect_error(
					object = createSLearnerSettings(
						outcomeId = 30L,
						modelSettings = makeModelSettings(),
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
		target <- makeModelSettings()
		comparator <- makeModelSettings()
		expected <- structure(
			.Data = list(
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
		testthat::expect_identical(
			object = settings,
			expected = expected
		)
		testthat::expect_false(
			object = "interactionCovariateIds" %in% names(settings)
		)
	}
)

testthat::test_that(
	desc = "T learner settings validate each arm and optional tuning",
	code = {
		tuning <- structure(.Data = list(), class = "hyperparameterSettings")
		settings <- createTLearnerSettings(
			outcomeId = 30,
			targetModelSettings = makeModelSettings(),
			comparatorModelSettings = makeModelSettings(),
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
				targetModelSettings = makeModelSettings(),
				comparatorModelSettings = makeModelSettings()
			),
			regexp = "outcomeId must be one positive whole number"
		)
		testthat::expect_error(
			object = createTLearnerSettings(
				outcomeId = 30L,
				targetModelSettings = makeModelSettings(modelType = "survival"),
				comparatorModelSettings = makeModelSettings()
			),
			regexp = "targetModelSettings"
		)
		testthat::expect_error(
			object = createTLearnerSettings(
				outcomeId = 30L,
				targetModelSettings = makeModelSettings(),
				comparatorModelSettings = structure(
					.Data = list(),
					class = "modelSettings"
				)
			),
			regexp = "comparatorModelSettings"
		)
	}
)
