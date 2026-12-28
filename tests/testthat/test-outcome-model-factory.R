testthat::test_that(desc = "outcome model factory dispatches validated PLP settings without fitting", code = {
	plpSettings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(.Data = list(), class = "modelSettings")
	)
	model <- PatientLevelCausalEffect:::createOutcomeModel(outcomeModelSettings = plpSettings)
	testthat::expect_s3_class(object = model, class = "PlpOutcomeModel")
	testthat::expect_false(model$isFitted())
	testthat::expect_identical(object = model$getSettings(), expected = plpSettings)
	other <- PatientLevelCausalEffect:::createOutcomeModel(outcomeModelSettings = plpSettings)
	testthat::expect_false(identical(x = model, y = other))
})

testthat::test_that(desc = "outcome model factory validates and forwards treatment IDs", code = {
	plpSettings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(.Data = list(), class = "modelSettings")
	)
	model <- PatientLevelCausalEffect:::createOutcomeModel(outcomeModelSettings = plpSettings)
	testthat::expect_false(model$isFitted())
	testthat::expect_identical(object = model$getSettings(), expected = plpSettings)
	for (treatmentCovariateId in list(NULL, 999, 0, -1L)) {
		model <- PatientLevelCausalEffect:::createOutcomeModel(
			outcomeModelSettings = plpSettings,
			treatmentCovariateId = treatmentCovariateId
		)
		testthat::expect_s3_class(object = model, class = "PlpOutcomeModel")
		testthat::expect_false(model$isFitted())
		testthat::expect_identical(object = model$getSettings(), expected = plpSettings)
	}
	invalidIds <- list(
		NA_real_, NaN, Inf, -Inf, 999.5, c(999, 1000), numeric(),
		"999", TRUE, matrix(999), list(999), structure(999, class = "customId")
	)
	for (treatmentCovariateId in invalidIds) {
		testthat::expect_error(
			object = PatientLevelCausalEffect:::createOutcomeModel(
				outcomeModelSettings = plpSettings,
				treatmentCovariateId = treatmentCovariateId
			),
			regexp = "treatmentCovariateId must be NULL or one finite whole-number numeric ID"
		)
	}
})

testthat::test_that(desc = "PLP outcome adapter validates optional treatment IDs", code = {
	plpSettings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(.Data = list(), class = "modelSettings")
	)
	invalidIds <- list(
		NA_real_, NaN, Inf, -Inf, 999.5, c(999, 1000), numeric(),
		"999", TRUE, matrix(999), list(999), structure(999, class = "customId")
	)
	for (treatmentCovariateId in invalidIds) {
		testthat::expect_error(
			object = PatientLevelCausalEffect:::PlpOutcomeModel$new(
				outcomeModelSettings = plpSettings,
				treatmentCovariateId = treatmentCovariateId
			),
			regexp = "treatmentCovariateId must be NULL or one finite whole-number numeric ID"
		)
	}
	model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
		outcomeModelSettings = plpSettings,
		treatmentCovariateId = 999
	)
	testthat::expect_false(model$isFitted())
	testthat::expect_identical(object = model$getSettings(), expected = plpSettings)
})

testthat::test_that(desc = "outcome model factory rejects malformed and unsupported specifications", code = {
	plpSettings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(.Data = list(), class = "modelSettings")
	)
	fakeGlmnetSettings <- structure(
		.Data = list(
			backend = "glmnet",
			outcomeType = "binary",
			alpha = 1,
			lambda = 0.1,
			nfolds = 10L,
			seed = 1L,
			lambdaSelection = "lambda.1se"
		),
		class = c("GlmnetOutcomeModelSettings", "OutcomeModelSettings")
	)
	wrongBackend <- plpSettings
	wrongBackend$backend <- "glmnet"
	otherBackend <- plpSettings
	otherBackend$backend <- "other"
	duplicateNames <- plpSettings
	names(duplicateNames)[2] <- "backend"
	invalidSettings <- list(
		NULL, list(), "plp", "glmnet", unclass(plpSettings),
		fakeGlmnetSettings,
		structure(.Data = list(backend = "glmnet"), class = "OutcomeModelSettings"),
		structure(
			.Data = plpSettings,
			class = c("UnknownOutcomeModelSettings", "OutcomeModelSettings")
		),
		structure(
			.Data = plpSettings,
			class = c("PlpOutcomeModelSettings", "GlmnetOutcomeModelSettings", "OutcomeModelSettings")
		),
		structure(
			.Data = plpSettings,
			class = c("GlmnetOutcomeModelSettings", "PlpOutcomeModelSettings", "OutcomeModelSettings")
		),
		plpSettings[setdiff(x = names(plpSettings), y = "modelSettings")],
		plpSettings[setdiff(x = names(plpSettings), y = "backend")],
		plpSettings[setdiff(x = names(plpSettings), y = "hyperParameterSettings")],
		wrongBackend,
		otherBackend,
		duplicateNames
	)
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
