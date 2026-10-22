makeModelSettings <- function() {
	structure(.Data = list(), class = c("customModelSettings", "modelSettings"))
}

testthat::test_that(
	desc = "PLP specifications preserve opaque models and optional tuning",
	code = {
		model <- makeModelSettings()
		tuning <- structure(.Data = list(), class = "hyperparameterSettings")
		settings <- createPlpOutcomeModelSettings(
			modelSettings = model, hyperParameterSettings = tuning
		)
		testthat::expect_identical(
			object = settings,
			expected = structure(
				.Data = list(backend = "plp", modelSettings = model, hyperParameterSettings = tuning),
				class = c("PlpOutcomeModelSettings", "OutcomeModelSettings")
			)
		)
		testthat::expect_null(
			object = createPlpOutcomeModelSettings(modelSettings = model)$hyperParameterSettings
		)
		testthat::expect_error(
			object = createPlpOutcomeModelSettings(modelSettings = list()),
			regexp = "modelSettings must inherit"
		)
		testthat::expect_error(
			object = createPlpOutcomeModelSettings(
				modelSettings = model, hyperParameterSettings = list()
			),
			regexp = "hyperParameterSettings"
		)
	}
)

testthat::test_that(
	desc = "glmnet specifications preserve defaults and validate all fields",
	code = {
		settings <- createGlmnetOutcomeModelSettings()
		testthat::expect_identical(
			object = settings,
			expected = structure(
				.Data = list(
					backend = "glmnet", outcomeType = "binary", alpha = 1,
					lambda = NULL, nfolds = 10L, seed = 1L
				),
				class = c("GlmnetOutcomeModelSettings", "OutcomeModelSettings")
			)
		)
		testthat::expect_identical(
			object = createGlmnetOutcomeModelSettings(
				outcomeType = "continuous", alpha = 0, lambda = 0.1, nfolds = 3, seed = 0
			)$outcomeType,
			expected = "continuous"
		)
		invalidFields <- list(
			outcomeType = list(NULL, NA_character_, "other", c("binary", "continuous")),
			alpha = list(NULL, NA_real_, Inf, -0.1, 1.1, c(0, 1), "1", matrix(1), 1i),
			lambda = list(NA_real_, Inf, 0, -1, numeric(), c(0.1, 0.2), "1"),
			nfolds = list(NULL, NA_real_, Inf, 2, 3.5, .Machine$integer.max + 1, "3"),
			seed = list(NULL, NA_real_, Inf, -1, 1.5, .Machine$integer.max + 1, "1")
		)
		for (field in names(invalidFields)) {
			for (value in invalidFields[[field]]) {
				arguments <- setNames(list(value), field)
				testthat::expect_error(
					object = do.call(what = createGlmnetOutcomeModelSettings, args = arguments),
					regexp = field
				)
			}
		}
	}
)

testthat::test_that(
	desc = "learner settings reject the removed PLP-specific arguments",
	code = {
		testthat::expect_error(
			object = createSLearnerSettings(outcomeId = 30L, modelSettings = makeModelSettings()),
			regexp = "unused argument"
		)
		testthat::expect_error(
			object = createTLearnerSettings(
				outcomeId = 30L, targetModelSettings = makeModelSettings(),
				comparatorModelSettings = makeModelSettings()
			),
			regexp = "unused arguments"
		)
		model <- createGlmnetOutcomeModelSettings()
		testthat::expect_error(
			object = createTLearnerSettings(
				outcomeId = c(30L, 40L), targetOutcomeModelSettings = model,
				comparatorOutcomeModelSettings = model
			),
			regexp = "outcomeId must be one positive whole number"
		)
	}
)

testthat::test_that(
	desc = "specification validators reject missing fields and malformed records",
	code = {
		specifications <- list(
			createPlpOutcomeModelSettings(modelSettings = makeModelSettings()),
			createGlmnetOutcomeModelSettings()
		)
		for (settings in specifications) {
			for (field in names(settings)) {
				malformed <- settings
				malformed[[field]] <- NULL
				testthat::expect_error(
					object = PatientLevelCausalEffect:::validateOutcomeModelSettings(settings = malformed),
					regexp = "missing required fields"
				)
			}
			malformed <- settings
			malformed$backend <- "other"
			testthat::expect_error(
				object = PatientLevelCausalEffect:::validateOutcomeModelSettings(settings = malformed),
				regexp = "backend"
			)
			malformed <- c(settings, settings["backend"])
			class(malformed) <- class(settings)
			testthat::expect_error(
				object = PatientLevelCausalEffect:::validateOutcomeModelSettings(settings = malformed),
				regexp = "OutcomeModelSettings"
			)
		}
		for (settings in list(
			list(), structure(1, class = "OutcomeModelSettings"),
			structure(list(), class = c(
				"PlpOutcomeModelSettings", "GlmnetOutcomeModelSettings", "OutcomeModelSettings"
			))
		)) {
			testthat::expect_error(
				object = PatientLevelCausalEffect:::validateOutcomeModelSettings(settings = settings),
				regexp = "OutcomeModelSettings"
			)
		}
	}
)

testthat::test_that(
	desc = "S learner settings preserve specifications and interaction behavior",
	code = {
		model <- createPlpOutcomeModelSettings(modelSettings = makeModelSettings())
		settings <- createSLearnerSettings(
			outcomeId = 30, outcomeModelSettings = model, interactionCovariateIds = c(2, 1)
		)
		testthat::expect_identical(
			object = settings,
			expected = structure(
				.Data = list(
					outcomeId = 30L, outcomeModelSettings = model, interactionCovariateIds = c(2, 1)
				),
				class = "SLearnerSettings"
			)
		)
		testthat::expect_null(
			object = createSLearnerSettings(
				outcomeId = 30L, outcomeModelSettings = model
			)$interactionCovariateIds
		)
		for (value in list(NULL, 0, -1, 1.5, Inf, c(1, 2))) {
			testthat::expect_error(
				object = createSLearnerSettings(outcomeId = value, outcomeModelSettings = model),
				regexp = "outcomeId"
			)
		}
		for (value in list(NULL, numeric(), c(1, 1), c(1, NA), c(1, 1.5), c(0, 1))) {
			testthat::expect_error(
				object = createSLearnerSettings(
					outcomeId = 30L, outcomeModelSettings = model, interactionCovariateIds = value
				),
				regexp = "interactionCovariateIds"
			)
		}
	}
)

testthat::test_that(
	desc = "T learner settings preserve independent backend specifications",
	code = {
		target <- createPlpOutcomeModelSettings(modelSettings = makeModelSettings())
		comparator <- createGlmnetOutcomeModelSettings()
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = target,
			comparatorOutcomeModelSettings = comparator
		)
		testthat::expect_identical(
			object = settings,
			expected = structure(
				.Data = list(
					outcomeId = 30L, targetOutcomeModelSettings = target,
					comparatorOutcomeModelSettings = comparator
				),
				class = "TLearnerSettings"
			)
		)
		for (invalid in list(list(), makeModelSettings(),
			createGlmnetOutcomeModelSettings(outcomeType = "continuous"))) {
			testthat::expect_error(
				object = createSLearnerSettings(outcomeId = 30L, outcomeModelSettings = invalid),
				regexp = "outcomeModelSettings"
			)
			testthat::expect_error(
				object = createTLearnerSettings(
					outcomeId = 30L, targetOutcomeModelSettings = invalid,
					comparatorOutcomeModelSettings = comparator
				),
				regexp = "targetOutcomeModelSettings"
			)
			testthat::expect_error(
				object = createTLearnerSettings(
					outcomeId = 30L, targetOutcomeModelSettings = target,
					comparatorOutcomeModelSettings = invalid
				),
				regexp = "comparatorOutcomeModelSettings"
			)
		}
	}
)
