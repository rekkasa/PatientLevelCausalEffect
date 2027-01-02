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
		model <- createPlpOutcomeModelSettings(modelSettings = makeModelSettings())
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
		settings <- createPlpOutcomeModelSettings(modelSettings = makeModelSettings())
		for (field in c("backend", "modelSettings", "hyperParameterSettings")) {
			malformed <- settings
			malformed[[field]] <- NULL
			testthat::expect_error(
				object = PatientLevelCausalEffect:::validateOutcomeModelSettings(settings = malformed),
				regexp = "missing required fields"
			)
		}
		for (backend in c("other", "glmnet")) {
			malformed <- settings
			malformed$backend <- backend
			testthat::expect_error(
				object = PatientLevelCausalEffect:::validateOutcomeModelSettings(settings = malformed),
				regexp = "backend"
			)
		}
		malformed <- c(settings, settings["backend"])
		class(malformed) <- class(settings)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateOutcomeModelSettings(settings = malformed),
			regexp = "OutcomeModelSettings"
		)
		fakeGlmnet <- structure(
			.Data = list(backend = "glmnet", outcomeType = "binary"),
			class = c("GlmnetOutcomeModelSettings", "OutcomeModelSettings")
		)
		for (invalid in list(
			list(),
			structure(1, class = "OutcomeModelSettings"),
			fakeGlmnet,
			structure(list(), class = c(
				"PlpOutcomeModelSettings", "GlmnetOutcomeModelSettings", "OutcomeModelSettings"
			))
		)) {
			testthat::expect_error(
				object = PatientLevelCausalEffect:::validateOutcomeModelSettings(settings = invalid),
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
	desc = "T learner settings preserve independent PLP specifications",
	code = {
		target <- createPlpOutcomeModelSettings(modelSettings = makeModelSettings())
		comparator <- createPlpOutcomeModelSettings(
			modelSettings = makeModelSettings(),
			hyperParameterSettings = structure(.Data = list(), class = "hyperparameterSettings")
		)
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
		fakeGlmnet <- structure(
			.Data = list(backend = "glmnet", outcomeType = "binary"),
			class = c("GlmnetOutcomeModelSettings", "OutcomeModelSettings")
		)
		for (invalid in list(list(), makeModelSettings(), fakeGlmnet)) {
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

testthat::test_that(
	desc = "linear-regression meta-model settings preserve their Cyclops contract",
	code = {
		settings <- createLinearRegressionMetaModelSettings()
		testthat::expect_identical(
			object = settings,
			expected = structure(
				.Data = list(
					method = "linearRegression",
					prior = Cyclops::createPrior(priorType = "laplace", useCrossValidation = TRUE),
					control = Cyclops::createControl(
						cvType = "auto",
						fold = 10L,
						seed = 1L,
						noiseLevel = "silent"
					),
					normalize = "max"
				),
				class = c("LinearRegressionMetaModelSettings", "MetaModelSettings")
			)
		)

		customControl <- Cyclops::createControl(
			cvType = "auto",
			fold = 5L,
			minCVData = 10L,
			seed = 7L,
			noiseLevel = "silent"
		)
		customPriors <- list(
			Cyclops::createPrior(priorType = "none", useCrossValidation = FALSE),
			Cyclops::createPrior(priorType = "laplace", variance = 2, useCrossValidation = FALSE),
			Cyclops::createPrior(priorType = "normal", variance = 0.5, useCrossValidation = TRUE),
			Cyclops::createPrior(
				priorType = "elasticnet",
				variance = 1,
				laplaceFraction = 0.5,
				useCrossValidation = FALSE
			)
		)
		for (prior in customPriors) {
			for (normalize in c("max", "stdev", "none")) {
				customSettings <- createLinearRegressionMetaModelSettings(
					prior = prior,
					control = customControl,
					normalize = normalize
				)
				testthat::expect_identical(
					object = customSettings,
					expected = structure(
						.Data = list(
							method = "linearRegression",
							prior = prior,
							control = customControl,
							normalize = normalize
						),
						class = c("LinearRegressionMetaModelSettings", "MetaModelSettings")
					)
				)
			}
		}

		for (normalize in list(
			NULL,
			NA_character_,
			"",
			"m",
			"median",
			"q95",
			c("max", "none"),
			1,
			TRUE,
			matrix("max", nrow = 1L, ncol = 1L),
			structure(.Data = "max", class = "custom")
		)) {
			testthat::expect_error(
				object = createLinearRegressionMetaModelSettings(normalize = normalize),
				regexp = "metaModelSettings\\$normalize is invalid"
			)
		}

		invalidPriors <- list(
			NULL,
			list(priorType = "laplace", useCrossValidation = FALSE),
			structure(
				.Data = list(priorType = "laplace", useCrossValidation = FALSE),
				class = "otherPrior"
			)
		)
		for (priorType in list("ridge", NA_character_, character(), c("laplace", "other"))) {
			mutated <- Cyclops::createPrior(priorType = "laplace", useCrossValidation = FALSE)
			mutated$priorType <- priorType
			invalidPriors <- c(invalidPriors, list(mutated))
		}
		for (useCv in list(NA, 1, c(TRUE, FALSE), NULL)) {
			mutated <- Cyclops::createPrior(priorType = "laplace", useCrossValidation = FALSE)
			mutated$useCrossValidation <- useCv
			invalidPriors <- c(invalidPriors, list(mutated))
		}
		for (prior in invalidPriors) {
			testthat::expect_error(
				object = createLinearRegressionMetaModelSettings(prior = prior),
				regexp = "metaModelSettings\\$prior is invalid"
			)
		}

		noneCvPrior <- Cyclops::createPrior(priorType = "none", useCrossValidation = FALSE)
		noneCvPrior$useCrossValidation <- TRUE
		testthat::expect_error(
			object = createLinearRegressionMetaModelSettings(prior = noneCvPrior),
			regexp = "useCrossValidation.*none"
		)

		for (control in list(
			NULL,
			list(fold = 5L, minCVData = 10L),
			structure(.Data = list(fold = 5L, minCVData = 10L), class = "otherControl")
		)) {
			testthat::expect_error(
				object = createLinearRegressionMetaModelSettings(control = control),
				regexp = "metaModelSettings\\$control is invalid"
			)
		}

		cvPrior <- Cyclops::createPrior(priorType = "laplace", useCrossValidation = TRUE)
		for (fold in list(1, 0, 2.5, NA_real_, Inf, "3", NULL)) {
			control <- Cyclops::createControl(cvType = "auto", fold = 5L, noiseLevel = "silent")
			control$fold <- fold
			testthat::expect_error(
				object = createLinearRegressionMetaModelSettings(prior = cvPrior, control = control),
				regexp = "metaModelSettings\\$control\\$fold is invalid"
			)
		}
		for (minCVData in list(0, -1, 1.5, NA_real_, Inf, "10", NULL)) {
			control <- Cyclops::createControl(cvType = "auto", fold = 5L, noiseLevel = "silent")
			control$minCVData <- minCVData
			testthat::expect_error(
				object = createLinearRegressionMetaModelSettings(prior = cvPrior, control = control),
				regexp = "metaModelSettings\\$control\\$minCVData is invalid"
			)
		}

		fixedControl <- Cyclops::createControl(fold = 1L, minCVData = 0L, noiseLevel = "silent")
		testthat::expect_silent(
			createLinearRegressionMetaModelSettings(
				prior = Cyclops::createPrior(priorType = "none", useCrossValidation = FALSE),
				control = fixedControl
			)
		)
	}
)

testthat::test_that(
	desc = "meta-model validation rejects malformed mutable settings",
	code = {
		settings <- createLinearRegressionMetaModelSettings()
		reordered <- settings[c("control", "normalize", "method", "prior")]
		class(reordered) <- class(settings)
		testthat::expect_silent(
			PatientLevelCausalEffect:::validateMetaModelSettings(settings = reordered)
		)

		missingPrior <- settings
		missingPrior$prior <- NULL
		missingControl <- settings
		missingControl$control <- NULL
		missingNormalize <- settings
		missingNormalize$normalize <- NULL
		invalidNormalize <- settings
		invalidNormalize$normalize <- "median"
		unknownField <- settings
		unknownField$unknown <- TRUE
		duplicateField <- c(settings, settings["method"])
		class(duplicateField) <- class(settings)
		invalidMethod <- settings
		invalidMethod$method <- "other"
		invalidClass <- settings
		class(invalidClass) <- c("OtherMetaModelSettings", "MetaModelSettings")
		ambiguousClass <- settings
		class(ambiguousClass) <- c(
			"LinearRegressionMetaModelSettings",
			"RandomForestMetaModelSettings",
			"MetaModelSettings"
		)

		for (invalid in list(
			missingPrior,
			missingControl,
			missingNormalize,
			invalidNormalize,
			unknownField,
			duplicateField,
			invalidMethod,
			invalidClass,
			ambiguousClass
		)) {
			testthat::expect_error(
				object = PatientLevelCausalEffect:::validateMetaModelSettings(
					settings = invalid
				),
				regexp = "metaModelSettings"
			)
		}

		randomForestSettings <- createRandomForestMetaModelSettings()
		randomForestSettings$numberOfTrees <- 0
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateMetaModelSettings(
				settings = randomForestSettings
			),
			regexp = "numberOfTrees"
		)

		missingNumberOfThreads <- createRandomForestMetaModelSettings()
		missingNumberOfThreads$numberOfThreads <- NULL
		missingNumberOfThreads <- missingNumberOfThreads[
			setdiff(names(missingNumberOfThreads), "numberOfThreads")
		]
		class(missingNumberOfThreads) <- c(
			"RandomForestMetaModelSettings", "MetaModelSettings"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateMetaModelSettings(
				settings = missingNumberOfThreads
			),
			regexp = "metaModelSettings"
		)

		duplicateTunable <- createRandomForestMetaModelSettings()
		duplicateTunable$numberOfTrees <- c(100L, 100L)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateMetaModelSettings(
				settings = duplicateTunable
			),
			regexp = "numberOfTrees"
		)
	}
)

testthat::test_that(
	desc = "random-forest meta-model settings preserve their contract",
	code = {
		settings <- createRandomForestMetaModelSettings()
		testthat::expect_identical(
			object = settings,
			expected = structure(
				.Data = list(
					method = "randomForest",
					numberOfTrees = 500L,
					numberOfVariablesToTry = NULL,
					importance = "none",
					minimumNodeSize = 5L,
					minimumTerminalNodeSize = 1L,
					maximumDepth = NULL,
					sampleWithReplacement = TRUE,
					sampleFraction = NULL,
					splitRule = "variance",
					numberOfRandomSplits = 1L,
					maximumStatisticAlpha = 0.5,
					minimumStatisticProportion = 0.1,
					splitSelectionWeights = NULL,
					alwaysSplitCovariateIds = NULL,
					scalePermutationImportance = FALSE,
					calculateLocalImportance = FALSE,
					regularizationFactor = 1,
					regularizationUsesDepth = FALSE,
					calculateOutOfBagError = TRUE,
					seed = 1L,
					numberOfThreads = 1L
				),
				class = c("RandomForestMetaModelSettings", "MetaModelSettings")
			)
		)

		splitSelectionWeights <- c("1" = 0.25, "2" = 0.75)
		alwaysSplitCovariateIds <- c(3, 4)
		custom <- createRandomForestMetaModelSettings(
			numberOfTrees = 2,
			numberOfVariablesToTry = 1,
			importance = "permutation",
			minimumNodeSize = 2,
			minimumTerminalNodeSize = 2,
			maximumDepth = 3,
			sampleWithReplacement = FALSE,
			sampleFraction = 0.8,
			splitRule = "extraTrees",
			numberOfRandomSplits = 2,
			splitSelectionWeights = splitSelectionWeights,
			alwaysSplitCovariateIds = alwaysSplitCovariateIds,
			scalePermutationImportance = TRUE,
			calculateLocalImportance = TRUE,
			regularizationFactor = 0.5,
			regularizationUsesDepth = TRUE,
			calculateOutOfBagError = FALSE,
			seed = 0,
			numberOfThreads = 4
		)
		testthat::expect_identical(object = custom$numberOfTrees, expected = 2L)
		testthat::expect_identical(object = custom$numberOfVariablesToTry, expected = 1L)
		testthat::expect_identical(object = custom$minimumNodeSize, expected = 2L)
		testthat::expect_identical(object = custom$minimumTerminalNodeSize, expected = 2L)
		testthat::expect_identical(object = custom$maximumDepth, expected = 3L)
		testthat::expect_identical(object = custom$numberOfRandomSplits, expected = 2L)
		testthat::expect_identical(object = custom$seed, expected = 0L)
		testthat::expect_identical(object = custom$numberOfThreads, expected = 4L)
		testthat::expect_identical(
			object = custom$splitSelectionWeights,
			expected = splitSelectionWeights
		)
		testthat::expect_identical(
			object = custom$alwaysSplitCovariateIds,
			expected = alwaysSplitCovariateIds
		)

		testthat::expect_null(
			object = createRandomForestMetaModelSettings(numberOfThreads = NULL)$numberOfThreads
		)
		testthat::expect_identical(
			object = createRandomForestMetaModelSettings(maximumDepth = 0L)$maximumDepth,
			expected = 0L
		)
		testthat::expect_identical(
			object = createRandomForestMetaModelSettings(maximumDepth = c(0L, 5L))$maximumDepth,
			expected = c(0L, 5L)
		)

		tuned <- createRandomForestMetaModelSettings(
			numberOfTrees = c(100, 200),
			numberOfVariablesToTry = c(1, 3),
			minimumNodeSize = c(2, 5),
			minimumTerminalNodeSize = c(1, 3),
			maximumDepth = c(0, 4),
			sampleFraction = c(0.6, 0.8),
			regularizationFactor = c(0.5, 1)
		)
		testthat::expect_identical(object = tuned$numberOfTrees, expected = c(100L, 200L))
		testthat::expect_identical(object = tuned$numberOfVariablesToTry, expected = c(1L, 3L))
		testthat::expect_identical(object = tuned$minimumNodeSize, expected = c(2L, 5L))
		testthat::expect_identical(object = tuned$minimumTerminalNodeSize, expected = c(1L, 3L))
		testthat::expect_identical(object = tuned$maximumDepth, expected = c(0L, 4L))
		testthat::expect_identical(object = tuned$sampleFraction, expected = c(0.6, 0.8))
		testthat::expect_identical(object = tuned$regularizationFactor, expected = c(0.5, 1.0))

		testthat::expect_silent(
			createRandomForestMetaModelSettings(
				numberOfTrees = c(100L, 200L),
				sampleWithReplacement = FALSE,
				sampleFraction = NULL
			)
		)
		testthat::expect_silent(
			createRandomForestMetaModelSettings(
				sampleWithReplacement = FALSE,
				sampleFraction = 1
			)
		)
		testthat::expect_silent(
			createRandomForestMetaModelSettings(
				calculateOutOfBagError = FALSE,
				sampleWithReplacement = FALSE,
				sampleFraction = 1
			)
		)

		for (importance in c("none", "impurity", "impurityCorrected", "permutation")) {
			testthat::expect_silent(
				createRandomForestMetaModelSettings(importance = importance)
			)
		}
		for (splitRule in c("variance", "extraTrees", "maxStat")) {
			testthat::expect_silent(
				createRandomForestMetaModelSettings(splitRule = splitRule)
			)
		}
	}
)

testthat::test_that(
	desc = "random-forest meta-model settings reject invalid field values",
	code = {
		classedOne <- structure(.Data = 1, class = "custom")
		matrixOne <- matrix(1L, nrow = 1L, ncol = 1L)
		invalidFields <- list(
			numberOfTrees = list(
				NULL, numeric(), integer(), 0, 1.5, Inf, NA_integer_,
				c(100L, NA_integer_), c(100L, 100L), c(1L, 1),
				classedOne, matrixOne
			),
			numberOfVariablesToTry = list(
				numeric(), 0, 1.5, Inf, NA_real_,
				c(1L, 1L), c(1L, Inf), classedOne, matrixOne
			),
			importance = list(NA_character_, "other", c("none", "impurity")),
			minimumNodeSize = list(
				numeric(), 0, 1.5, NA_real_, Inf,
				c(2L, 2L), classedOne, matrixOne
			),
			minimumTerminalNodeSize = list(
				numeric(), 0, 1.5, NA_real_, Inf,
				c(1L, 1L), classedOne, matrixOne
			),
			maximumDepth = list(
				numeric(), -1, 1.5, Inf, NA_integer_,
				c(0L, 0L), c(0L, -1L), classedOne, matrixOne
			),
			sampleWithReplacement = list(NA, 1, c(TRUE, FALSE)),
			sampleFraction = list(
				numeric(), NA_real_, 0, 1.1, Inf,
				c(0.5, NA_real_), c(0.5, 0.5), c(0.5, 1.2),
				structure(.Data = 0.5, class = "custom"),
				matrix(0.5, nrow = 1L, ncol = 1L)
			),
			splitRule = list(NA_character_, "other", c("variance", "maxStat")),
			numberOfRandomSplits = list(0, 1.5, Inf),
			maximumStatisticAlpha = list(0, 1, Inf),
			minimumStatisticProportion = list(0, 0.5, Inf),
			splitSelectionWeights = list(
				c(0.5),
				c("1" = -0.1),
				c("1" = 0),
				c("1" = 1.1),
				c("1" = 0.2, "1" = 0.8),
				c("01" = 0.2, "1" = 0.8),
				c("invalid" = 0.5),
				structure(.Data = c("101" = 0.5), class = "custom")
			),
			alwaysSplitCovariateIds = list(numeric(), c(0, 1), c(1, 1), c(1, Inf)),
			scalePermutationImportance = list(NA, 1, c(TRUE, FALSE)),
			calculateLocalImportance = list(NA, 1, c(TRUE, FALSE)),
			regularizationFactor = list(
				numeric(), 0, 1.1, Inf, NA_real_,
				c(0.5, 0.5), c(0.5, 0),
				structure(.Data = 0.5, class = "custom"),
				matrix(0.5, nrow = 1L, ncol = 1L)
			),
			regularizationUsesDepth = list(NA, 1, c(TRUE, FALSE)),
			calculateOutOfBagError = list(NA, 1, c(TRUE, FALSE)),
			seed = list(-1, 1.5, Inf),
			numberOfThreads = list(
				0, -1, 1.5, Inf, NA_integer_, c(1L, 2L), "1",
				classedOne, matrixOne
			)
		)
		for (field in names(invalidFields)) {
			for (value in invalidFields[[field]]) {
				arguments <- stats::setNames(list(value), field)
				testthat::expect_error(
					object = do.call(
						what = createRandomForestMetaModelSettings,
						args = arguments
					),
					regexp = field
				)
			}
		}
	}
)

testthat::test_that(
	desc = "random-forest meta-model settings enforce compatibility rules",
	code = {
		testthat::expect_error(
			object = createRandomForestMetaModelSettings(numberOfRandomSplits = 2L),
			regexp = "numberOfRandomSplits"
		)
		testthat::expect_error(
			object = createRandomForestMetaModelSettings(maximumStatisticAlpha = 0.2),
			regexp = "maximumStatisticAlpha"
		)
		testthat::expect_error(
			object = createRandomForestMetaModelSettings(
				minimumStatisticProportion = 0.2
			),
			regexp = "minimumStatisticProportion"
		)
		testthat::expect_error(
			object = createRandomForestMetaModelSettings(scalePermutationImportance = TRUE),
			regexp = "scalePermutationImportance"
		)
		testthat::expect_error(
			object = createRandomForestMetaModelSettings(calculateLocalImportance = TRUE),
			regexp = "calculateLocalImportance"
		)
		testthat::expect_error(
			object = createRandomForestMetaModelSettings(
				splitSelectionWeights = c("1" = 1),
				alwaysSplitCovariateIds = 1
			),
			regexp = "overlapping"
		)
		testthat::expect_error(
			object = createRandomForestMetaModelSettings(
				numberOfTrees = c(100L, 200L),
				calculateOutOfBagError = FALSE
			),
			regexp = "calculateOutOfBagError"
		)
		testthat::expect_error(
			object = createRandomForestMetaModelSettings(
				numberOfTrees = c(100L, 200L),
				sampleWithReplacement = FALSE,
				sampleFraction = 1
			),
			regexp = "sampleFraction"
		)
		testthat::expect_error(
			object = createRandomForestMetaModelSettings(
				sampleWithReplacement = FALSE,
				sampleFraction = c(0.6, 1)
			),
			regexp = "sampleFraction"
		)

		testthat::expect_silent(
			createRandomForestMetaModelSettings(
				splitRule = "extraTrees",
				numberOfRandomSplits = 2L
			)
		)
		testthat::expect_silent(
			createRandomForestMetaModelSettings(
				splitRule = "maxStat",
				maximumStatisticAlpha = 0.2,
				minimumStatisticProportion = 0.2
			)
		)
		testthat::expect_silent(
			createRandomForestMetaModelSettings(
				importance = "permutation",
				scalePermutationImportance = TRUE,
				calculateLocalImportance = TRUE
			)
		)
	}
)

testthat::test_that(
	desc = "X-learner settings preserve valid independent specifications",
	code = {
		events <- list()
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, list(list(level = level, event = event, fields = fields)))
			},
			.package = "PatientLevelCausalEffect"
		)
		targetOutcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = makeModelSettings()
		)
		comparatorOutcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = makeModelSettings(),
			hyperParameterSettings = structure(.Data = list(), class = "hyperparameterSettings")
		)
		weightsModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = makeModelSettings()
		)
		targetMetaModelSettings <- createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "laplace",
				variance = 1,
				useCrossValidation = FALSE
			)
		)
		comparatorMetaModelSettings <- createRandomForestMetaModelSettings()
		inputs <- list(
			targetOutcomeModelSettings = targetOutcomeModelSettings,
			comparatorOutcomeModelSettings = comparatorOutcomeModelSettings,
			weightsModelSettings = weightsModelSettings,
			targetMetaModelSettings = targetMetaModelSettings,
			comparatorMetaModelSettings = comparatorMetaModelSettings
		)

		settings <- createXLearnerSettings(
			outcomeId = 30,
			targetOutcomeModelSettings = targetOutcomeModelSettings,
			comparatorOutcomeModelSettings = comparatorOutcomeModelSettings,
			weightsModelSettings = weightsModelSettings,
			targetMetaModelSettings = targetMetaModelSettings,
			comparatorMetaModelSettings = comparatorMetaModelSettings
		)
		testthat::expect_identical(
			object = settings,
			expected = structure(
				.Data = list(
					outcomeId = 30L,
					targetOutcomeModelSettings = targetOutcomeModelSettings,
					comparatorOutcomeModelSettings = comparatorOutcomeModelSettings,
					weightsModelSettings = weightsModelSettings,
					targetMetaModelSettings = targetMetaModelSettings,
					comparatorMetaModelSettings = comparatorMetaModelSettings
				),
				class = "XLearnerSettings"
			)
		)
		testthat::expect_identical(
			object = list(
				targetOutcomeModelSettings = targetOutcomeModelSettings,
				comparatorOutcomeModelSettings = comparatorOutcomeModelSettings,
				weightsModelSettings = weightsModelSettings,
				targetMetaModelSettings = targetMetaModelSettings,
				comparatorMetaModelSettings = comparatorMetaModelSettings
			),
			expected = inputs
		)
		testthat::expect_identical(
			object = events,
			expected = list(list(
				level = "info",
				event = "settings.x.created",
				fields = list(learner_type = "X", outcome_id = 30L)
			))
		)
	}
)

testthat::test_that(
	desc = "X-learner settings accept PLP settings and shared meta-model settings",
	code = {
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				invisible(NULL)
			},
			.package = "PatientLevelCausalEffect"
		)
		outcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = makeModelSettings()
		)
		metaModelSettings <- createLinearRegressionMetaModelSettings()
		settings <- createXLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = outcomeModelSettings,
			comparatorOutcomeModelSettings = outcomeModelSettings,
			weightsModelSettings = outcomeModelSettings,
			targetMetaModelSettings = metaModelSettings,
			comparatorMetaModelSettings = metaModelSettings
		)
		testthat::expect_identical(
			object = settings$targetMetaModelSettings,
			expected = settings$comparatorMetaModelSettings
		)
		testthat::expect_identical(
			object = settings$targetOutcomeModelSettings,
			expected = settings$weightsModelSettings
		)
	}
)

testthat::test_that(
	desc = "X-learner settings reject invalid settings by argument",
	code = {
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				invisible(NULL)
			},
			.package = "PatientLevelCausalEffect"
		)
		outcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = makeModelSettings()
		)
		metaModelSettings <- createLinearRegressionMetaModelSettings()
		fakeGlmnet <- structure(
			.Data = list(backend = "glmnet", outcomeType = "binary"),
			class = c("GlmnetOutcomeModelSettings", "OutcomeModelSettings")
		)
		arguments <- list(
			outcomeId = 30L,
			targetOutcomeModelSettings = outcomeModelSettings,
			comparatorOutcomeModelSettings = outcomeModelSettings,
			weightsModelSettings = outcomeModelSettings,
			targetMetaModelSettings = metaModelSettings,
			comparatorMetaModelSettings = metaModelSettings
		)
		for (outcomeId in list(NULL, 0, 1.5, Inf, c(1, 2))) {
			invalidArguments <- arguments
			invalidArguments$outcomeId <- outcomeId
			testthat::expect_error(
				object = do.call(what = createXLearnerSettings, args = invalidArguments),
				regexp = "outcomeId"
			)
		}
		for (argumentName in c(
			"targetOutcomeModelSettings",
			"comparatorOutcomeModelSettings",
			"weightsModelSettings"
		)) {
			invalidArguments <- arguments
			invalidArguments[[argumentName]] <- list()
			testthat::expect_error(
				object = do.call(what = createXLearnerSettings, args = invalidArguments),
				regexp = argumentName
			)
			invalidArguments[[argumentName]] <- fakeGlmnet
			testthat::expect_error(
				object = do.call(what = createXLearnerSettings, args = invalidArguments),
				regexp = argumentName
			)
		}
		for (argumentName in c(
			"targetMetaModelSettings",
			"comparatorMetaModelSettings"
		)) {
			invalidArguments <- arguments
			invalidArguments[[argumentName]] <- list()
			testthat::expect_error(
				object = do.call(what = createXLearnerSettings, args = invalidArguments),
				regexp = argumentName
			)
		}
	}
)

testthat::test_that(
	desc = "X-learner settings log sanitized validation failures",
	code = {
		events <- list()
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, list(list(level = level, event = event, fields = fields)))
			},
			.package = "PatientLevelCausalEffect"
		)
		outcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = makeModelSettings()
		)
		metaModelSettings <- createLinearRegressionMetaModelSettings()
		testthat::expect_error(
			object = createXLearnerSettings(
				outcomeId = 0,
				targetOutcomeModelSettings = outcomeModelSettings,
				comparatorOutcomeModelSettings = outcomeModelSettings,
				weightsModelSettings = outcomeModelSettings,
				targetMetaModelSettings = metaModelSettings,
				comparatorMetaModelSettings = metaModelSettings
			),
			regexp = "outcomeId"
		)
		testthat::expect_identical(
			object = events,
			expected = list(list(
				level = "error",
				event = "validation.failed",
				fields = list(stage = "settings.x")
			))
		)
	}
)
