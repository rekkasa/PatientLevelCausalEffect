testthat::test_that(desc = "outcome model factory dispatches validated settings without fitting", code = {
	plpSettings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(.Data = list(), class = "modelSettings")
	)
	for (settings in list(
		plpSettings,
		PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.1),
		PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(outcomeType = "continuous")
	)) {
		model <- PatientLevelCausalEffect:::createOutcomeModel(outcomeModelSettings = settings)
		testthat::expect_s3_class(
			object = model,
			class = if (settings$backend == "plp") {
				"PlpOutcomeModel"
			} else {
				"GlmnetOutcomeModel"
			}
		)
		testthat::expect_false(model$isFitted())
		testthat::expect_identical(object = model$getSettings(), expected = settings)
		other <- PatientLevelCausalEffect:::createOutcomeModel(outcomeModelSettings = settings)
		testthat::expect_false(identical(x = model, y = other))
	}
})

testthat::test_that(desc = "outcome model factory validates and forwards treatment IDs", code = {
	glmnetSettings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.1)
	plpSettings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(.Data = list(), class = "modelSettings")
	)
	for (settings in list(glmnetSettings, plpSettings)) {
		model <- PatientLevelCausalEffect:::createOutcomeModel(outcomeModelSettings = settings)
		testthat::expect_false(model$isFitted())
		testthat::expect_identical(object = model$getSettings(), expected = settings)
		for (treatmentCovariateId in list(NULL, 999, 0, -1L)) {
			model <- PatientLevelCausalEffect:::createOutcomeModel(
				outcomeModelSettings = settings,
				treatmentCovariateId = treatmentCovariateId
			)
			testthat::expect_s3_class(
				object = model,
				class = if (settings$backend == "plp") {
					"PlpOutcomeModel"
				} else {
					"GlmnetOutcomeModel"
				}
			)
			testthat::expect_false(model$isFitted())
			testthat::expect_identical(object = model$getSettings(), expected = settings)
		}
	}
	invalidIds <- list(
		NA_real_, NaN, Inf, -Inf, 999.5, c(999, 1000), numeric(),
		"999", TRUE, matrix(999), list(999), structure(999, class = "customId")
	)
	for (settings in list(glmnetSettings, plpSettings)) {
		for (treatmentCovariateId in invalidIds) {
			testthat::expect_error(
				object = PatientLevelCausalEffect:::createOutcomeModel(
					outcomeModelSettings = settings,
					treatmentCovariateId = treatmentCovariateId
				),
				regexp = "treatmentCovariateId must be NULL or one finite whole-number numeric ID"
			)
		}
	}
})

testthat::test_that(desc = "outcome adapters validate optional treatment IDs", code = {
	glmnetSettings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.1)
	plpSettings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(.Data = list(), class = "modelSettings")
	)
	invalidIds <- list(
		NA_real_, NaN, Inf, -Inf, 999.5, c(999, 1000), numeric(),
		"999", TRUE, matrix(999), list(999), structure(999, class = "customId")
	)
	for (treatmentCovariateId in invalidIds) {
		testthat::expect_error(
			object = PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
				outcomeModelSettings = glmnetSettings,
				treatmentCovariateId = treatmentCovariateId
			),
			regexp = "treatmentCovariateId must be NULL or one finite whole-number numeric ID"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::PlpOutcomeModel$new(
				outcomeModelSettings = plpSettings,
				treatmentCovariateId = treatmentCovariateId
			),
			regexp = "treatmentCovariateId must be NULL or one finite whole-number numeric ID"
		)
	}
	for (settings in list(glmnetSettings, plpSettings)) {
		model <- if (settings$backend == "plp") {
			PatientLevelCausalEffect:::PlpOutcomeModel$new(
				outcomeModelSettings = settings,
				treatmentCovariateId = 999
			)
		} else {
			PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
				outcomeModelSettings = settings,
				treatmentCovariateId = 999
			)
		}
		testthat::expect_false(model$isFitted())
		testthat::expect_identical(object = model$getSettings(), expected = settings)
	}
})

testthat::test_that(desc = "outcome model factory rejects malformed and ambiguous specifications", code = {
	glmnetSettings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.1)
	plpSettings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(.Data = list(), class = "modelSettings")
	)
	invalidSettings <- list(
		NULL, list(), "glmnet", unclass(glmnetSettings),
		structure(.Data = list(backend = "glmnet"), class = "OutcomeModelSettings"),
		structure(.Data = glmnetSettings, class = "GlmnetOutcomeModelSettings"),
		structure(
			.Data = glmnetSettings, class = c("UnknownOutcomeModelSettings", "OutcomeModelSettings")
		),
		structure(.Data = glmnetSettings, class = c(
			"PlpOutcomeModelSettings", "GlmnetOutcomeModelSettings", "OutcomeModelSettings"
		)),
		structure(.Data = plpSettings, class = c(
			"GlmnetOutcomeModelSettings", "PlpOutcomeModelSettings", "OutcomeModelSettings"
		)),
		glmnetSettings[setdiff(x = names(glmnetSettings), y = "alpha")],
		plpSettings[setdiff(x = names(plpSettings), y = "modelSettings")]
	)
	for (settings in list(glmnetSettings, plpSettings)) {
		wrongBackend <- settings
		wrongBackend$backend <- if (settings$backend == "glmnet") {
			"plp"
		} else {
			"glmnet"
		}
		duplicateNames <- settings
		names(duplicateNames)[2] <- "backend"
		invalidSettings <- c(invalidSettings, list(wrongBackend, duplicateNames))
	}
	for (field in c("alpha", "lambda", "nfolds", "seed", "outcomeType")) {
		settings <- glmnetSettings
		settings[[field]] <- if (field == "outcomeType") {
			"survival"
		} else {
			NA_real_
		}
		invalidSettings <- c(invalidSettings, list(settings))
	}
	for (field in c("modelSettings", "hyperParameterSettings")) {
		settings <- plpSettings
		settings[[field]] <- list()
		invalidSettings <- c(invalidSettings, list(settings))
	}
	for (settings in invalidSettings) {
		testthat::expect_error(
			object = PatientLevelCausalEffect:::createOutcomeModel(outcomeModelSettings = settings),
			regexp = "outcomeModelSettings"
		)
	}
})
