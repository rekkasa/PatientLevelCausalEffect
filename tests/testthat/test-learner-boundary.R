makeBoundaryModelSettings <- function() {
	createPlpOutcomeModelSettings(modelSettings = structure(
		.Data = list(
			param = list(),
			settings = list(modelType = "binary")
		),
		class = "modelSettings"
	))
}

makeBoundaryXLearnerSettings <- function() {
	outcomeModelSettings <- makeBoundaryModelSettings()
	metaModelSettings <- createLinearRegressionMetaModelSettings(
		prior = Cyclops::createPrior(
			priorType = "laplace",
			variance = 1,
			useCrossValidation = FALSE
		),
		control = Cyclops::createControl(
			cvType = "auto",
			fold = 5L,
			seed = 1L,
			noiseLevel = "silent"
		)
	)
	createXLearnerSettings(
		outcomeId = 30L,
		targetOutcomeModelSettings = outcomeModelSettings,
		comparatorOutcomeModelSettings = outcomeModelSettings,
		weightsModelSettings = outcomeModelSettings,
		targetMetaModelSettings = metaModelSettings,
		comparatorMetaModelSettings = metaModelSettings
	)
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
		model <- makeBoundaryModelSettings()
		settings <- createSLearnerSettings(outcomeId = 30L, outcomeModelSettings = model)
		settings$outcomeModelSettings$modelSettings <- NULL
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
		settings$comparatorOutcomeModelSettings$backend <- "glmnet"
		testthat::expect_error(
			object = createPlceLearner(plceSettings = settings),
			regexp = "comparatorOutcomeModelSettings\\$backend must be plp"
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

testthat::test_that(
	desc = "learner factory creates configured X learners",
	code = {
		settings <- makeBoundaryXLearnerSettings()
		events <- list()
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, list(list(
					level = level,
					event = event,
					fields = fields
				)))
			},
			.package = "PatientLevelCausalEffect"
		)

		learner <- createPlceLearner(plceSettings = settings)
		directLearner <- PatientLevelCausalEffect:::XLearner$new(
			plceSettings = settings
		)

		testthat::expect_identical(
			object = class(learner),
			expected = c("XLearner", "MetaLearner", "R6")
		)
		testthat::expect_s3_class(object = directLearner, class = "XLearner")
		testthat::expect_s3_class(object = learner, class = "MetaLearner")
		testthat::expect_identical(object = learner$getSettings(), expected = settings)
		testthat::expect_identical(object = directLearner$getSettings(), expected = settings)
		testthat::expect_false(object = learner$isFitted())
		testthat::expect_identical(
			object = events,
			expected = list(list(
				level = "info",
				event = "learner.created",
				fields = list(learner_type = "X", outcome_id = 30L)
			))
		)
	}
)

testthat::test_that(
	desc = "XLearner prediction requires a fitted learner",
	code = {
		learner <- createPlceLearner(plceSettings = makeBoundaryXLearnerSettings())
		data <- list(value = "unchanged")
		population <- data.frame(rowId = 1L)

		testthat::expect_error(
			object = learner$predict(data = data, population = population),
			regexp = "Call fit"
		)
		testthat::expect_identical(object = data, expected = list(value = "unchanged"))
		testthat::expect_identical(object = population, expected = data.frame(rowId = 1L))
		testthat::expect_false(object = learner$isFitted())
	}
)

testthat::test_that(
	desc = "X-learner factory logs sanitized validation failures",
	code = {
		settings <- makeBoundaryXLearnerSettings()
		settings$weightsModelSettings$backend <- "glmnet"
		events <- list()
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, list(list(
					level = level,
					event = event,
					fields = fields
				)))
			},
			.package = "PatientLevelCausalEffect"
		)

		testthat::expect_error(
			object = createPlceLearner(plceSettings = settings),
			regexp = "weightsModelSettings"
		)
		testthat::expect_identical(
			object = events,
			expected = list(list(
				level = "error",
				event = "validation.failed",
				fields = list(stage = "learner")
			))
		)
	}
)

testthat::test_that(
	desc = "XLearner construction revalidates settings and rejects ambiguity",
	code = {
		settings <- makeBoundaryXLearnerSettings()
		invalidOutcomeId <- settings
		invalidOutcomeId$outcomeId <- 1.5
		testthat::expect_error(
			object = PatientLevelCausalEffect:::XLearner$new(
				plceSettings = invalidOutcomeId
			),
			regexp = "outcomeId"
		)

		for (field in c(
			"targetOutcomeModelSettings",
			"comparatorOutcomeModelSettings",
			"weightsModelSettings"
		)) {
			invalidSettings <- makeBoundaryXLearnerSettings()
			invalidSettings[[field]]$backend <- "glmnet"
			testthat::expect_error(
				object = PatientLevelCausalEffect:::XLearner$new(
					plceSettings = invalidSettings
				),
				regexp = field
			)
		}

		for (field in c("targetMetaModelSettings", "comparatorMetaModelSettings")) {
			invalidPriorSettings <- makeBoundaryXLearnerSettings()
			invalidPriorSettings[[field]]$prior <- list()
			testthat::expect_error(
				object = PatientLevelCausalEffect:::XLearner$new(
					plceSettings = invalidPriorSettings
				),
				regexp = paste0(field, "\\$prior")
			)

			invalidControlSettings <- makeBoundaryXLearnerSettings()
			invalidControlSettings[[field]]$control <- list()
			testthat::expect_error(
				object = PatientLevelCausalEffect:::XLearner$new(
					plceSettings = invalidControlSettings
				),
				regexp = paste0(field, "\\$control")
			)
		}

		unknownFieldSettings <- makeBoundaryXLearnerSettings()
		unknownFieldSettings$unknown <- TRUE
		testthat::expect_error(
			object = PatientLevelCausalEffect:::XLearner$new(
				plceSettings = unknownFieldSettings
			),
			regexp = "plceSettings"
		)

		missingFieldSettings <- makeBoundaryXLearnerSettings()
		missingFieldSettings$weightsModelSettings <- NULL
		testthat::expect_error(
			object = PatientLevelCausalEffect:::XLearner$new(
				plceSettings = missingFieldSettings
			),
			regexp = "plceSettings"
		)

		duplicateFieldSettings <- c(
			makeBoundaryXLearnerSettings(),
			makeBoundaryXLearnerSettings()["outcomeId"]
		)
		class(duplicateFieldSettings) <- "XLearnerSettings"
		testthat::expect_error(
			object = PatientLevelCausalEffect:::XLearner$new(
				plceSettings = duplicateFieldSettings
			),
			regexp = "plceSettings"
		)

		sLearnerSettings <- createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = makeBoundaryModelSettings()
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::XLearner$new(
				plceSettings = sLearnerSettings
			),
			regexp = "XLearnerSettings"
		)

		tLearnerSettings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeBoundaryModelSettings(),
			comparatorOutcomeModelSettings = makeBoundaryModelSettings()
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::XLearner$new(
				plceSettings = tLearnerSettings
			),
			regexp = "XLearnerSettings"
		)

		ambiguousSettings <- makeBoundaryXLearnerSettings()
		class(ambiguousSettings) <- c("XLearnerSettings", "TLearnerSettings")
		testthat::expect_error(
			object = createPlceLearner(plceSettings = ambiguousSettings),
			regexp = "exactly one"
		)
		testthat::expect_error(
			object = createPlceLearner(plceSettings = structure(
				.Data = list(),
				class = "UnsupportedLearnerSettings"
			)),
			regexp = "exactly one"
		)
	}
)
