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
	outcomeModelSettings <- createGlmnetOutcomeModelSettings(lambda = 0.1)
	metaModelSettings <- createLinearRegressionMetaModelSettings(lambda = 0.1)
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
	desc = "XLearner placeholder methods have no side effects",
	code = {
		learner <- createPlceLearner(plceSettings = makeBoundaryXLearnerSettings())
		data <- list(value = "unchanged")
		population <- data.frame(rowId = 1L)
		outputDirectory <- tempfile(pattern = "x-learner-placeholder-")
		settings <- learner$getSettings()

		testthat::expect_message(
			object = learner$fit(
				data = data,
				outputDirectory = outputDirectory
			),
			regexp = "Not implemented"
		)
		testthat::expect_message(
			object = learner$predict(data = data, population = population),
			regexp = "Not implemented"
		)
		testthat::expect_message(
			object = learner$getModel(),
			regexp = "Not implemented"
		)
		messages <- character()
		withCallingHandlers(
			expr = {
				learner$fit(data = data, outputDirectory = outputDirectory)
				learner$predict(data = data, population = population)
				learner$getModel()
			},
			message = function(condition) {
				messages <<- c(messages, conditionMessage(condition))
				invokeRestart("muffleMessage")
			}
		)
		fitResult <- withVisible(suppressMessages(learner$fit(
			data = data,
			outputDirectory = outputDirectory
		)))
		predictResult <- withVisible(suppressMessages(learner$predict(
			data = data,
			population = population
		)))
		modelResult <- withVisible(suppressMessages(learner$getModel()))

		testthat::expect_null(object = fitResult$value)
		testthat::expect_false(object = fitResult$visible)
		testthat::expect_null(object = predictResult$value)
		testthat::expect_false(object = predictResult$visible)
		testthat::expect_null(object = modelResult$value)
		testthat::expect_false(object = modelResult$visible)
		testthat::expect_identical(
			object = trimws(messages),
			expected = rep("Not implemented", 3L)
		)
		testthat::expect_false(object = file.exists(outputDirectory))
		testthat::expect_identical(object = data, expected = list(value = "unchanged"))
		testthat::expect_identical(object = population, expected = data.frame(rowId = 1L))
		testthat::expect_identical(object = learner$getSettings(), expected = settings)
		testthat::expect_false(object = learner$isFitted())
	}
)

testthat::test_that(
	desc = "X-learner factory logs sanitized validation failures",
	code = {
		settings <- makeBoundaryXLearnerSettings()
		settings$weightsModelSettings$outcomeType <- "continuous"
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
			invalidSettings[[field]]$outcomeType <- "continuous"
			testthat::expect_error(
				object = PatientLevelCausalEffect:::XLearner$new(
					plceSettings = invalidSettings
				),
				regexp = field
			)
		}

		for (field in c("targetMetaModelSettings", "comparatorMetaModelSettings")) {
			invalidSettings <- makeBoundaryXLearnerSettings()
			invalidSettings[[field]]$nfolds <- 2L
			testthat::expect_error(
				object = PatientLevelCausalEffect:::XLearner$new(
					plceSettings = invalidSettings
				),
				regexp = field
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
			outcomeModelSettings = createGlmnetOutcomeModelSettings(lambda = 0.1)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::XLearner$new(
				plceSettings = sLearnerSettings
			),
			regexp = "XLearnerSettings"
		)

		tLearnerSettings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = createGlmnetOutcomeModelSettings(lambda = 0.1),
			comparatorOutcomeModelSettings = createGlmnetOutcomeModelSettings(lambda = 0.1)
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
