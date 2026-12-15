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
					lambda = NULL, nfolds = 10L, seed = 1L,
					lambdaSelection = "lambda.1se"
				),
				class = c("GlmnetOutcomeModelSettings", "OutcomeModelSettings")
			)
		)
		for (lambdaSelection in c("lambda.1se", "lambda.min")) {
			selected <- createGlmnetOutcomeModelSettings(
				lambdaSelection = lambdaSelection
			)
			testthat::expect_identical(
				object = selected$lambdaSelection,
				expected = lambdaSelection
			)
		}
		testthat::expect_identical(
			object = createGlmnetOutcomeModelSettings(
				"binary", 1, NULL, 10L, 1L, "lambda.min"
			)$lambdaSelection,
			expected = "lambda.min"
		)
		testthat::expect_identical(
			object = createGlmnetOutcomeModelSettings(
				outcomeType = "continuous", alpha = 0, lambda = 0.1, nfolds = 3,
				seed = 0, lambdaSelection = "lambda.min"
			)$outcomeType,
			expected = "continuous"
		)
		invalidFields <- list(
			outcomeType = list(NULL, NA_character_, "other", c("binary", "continuous")),
			alpha = list(NULL, NA_real_, Inf, -0.1, 1.1, c(0, 1), "1", matrix(1), 1i),
			lambda = list(NA_real_, Inf, 0, -1, numeric(), c(0.1, 0.2), "1"),
			nfolds = list(NULL, NA_real_, Inf, 2, 3.5, .Machine$integer.max + 1, "3"),
			seed = list(NULL, NA_real_, Inf, -1, 1.5, .Machine$integer.max + 1, "1"),
			lambdaSelection = list(
				NULL, character(), NA_character_, "", "lambda.m", "Lambda.min",
				c("lambda.min", "lambda.1se"), 1, TRUE, factor("lambda.min"),
				matrix("lambda.min"), c(rule = "lambda.min")
			)
		)
		for (field in names(invalidFields)) {
			for (value in invalidFields[[field]]) {
				arguments <- stats::setNames(list(value), field)
				testthat::expect_error(
					object = do.call(what = createGlmnetOutcomeModelSettings, args = arguments),
					regexp = field
				)
			}
		}
		testthat::expect_error(
			object = createGlmnetOutcomeModelSettings(
				lambda = 0.1, lambdaSelection = "lambda.m"
			),
			regexp = "lambdaSelection must be \"lambda.1se\" or \"lambda.min\""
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
			requiredFields <- if (inherits(x = settings, what = "PlpOutcomeModelSettings")) {
				names(settings)
			} else {
				setdiff(x = names(settings), y = "lambdaSelection")
			}
			for (field in requiredFields) {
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
	desc = "glmnet settings preserve legacy absence and reject mutable invalid selectors",
	code = {
		settings <- createGlmnetOutcomeModelSettings()
		legacy <- settings
		legacy$lambdaSelection <- NULL
		testthat::expect_false(object = "lambdaSelection" %in% names(legacy))
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::validateOutcomeModelSettings(settings = legacy),
			expected = legacy
		)
		explicitNull <- settings
		explicitNull["lambdaSelection"] <- list(NULL)
		testthat::expect_true(object = "lambdaSelection" %in% names(explicitNull))
		testthat::expect_null(object = explicitNull[["lambdaSelection"]])
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateOutcomeModelSettings(
				settings = explicitNull
			),
			regexp = "outcomeModelSettings\\$lambdaSelection must be \"lambda\\.1se\" or \"lambda\\.min\"\\."
		)

		mutated <- settings
		mutated$lambdaSelection <- "lambda.m"
		testthat::expect_error(
			object = createSLearnerSettings(
				outcomeId = 30L, outcomeModelSettings = mutated
			),
			regexp = "outcomeModelSettings\\$lambdaSelection"
		)
		testthat::expect_error(
			object = createTLearnerSettings(
				outcomeId = 30L, targetOutcomeModelSettings = mutated,
				comparatorOutcomeModelSettings = settings
			),
			regexp = "targetOutcomeModelSettings\\$lambdaSelection"
		)
		testthat::expect_error(
			object = createTLearnerSettings(
				outcomeId = 30L, targetOutcomeModelSettings = settings,
				comparatorOutcomeModelSettings = mutated
			),
			regexp = "comparatorOutcomeModelSettings\\$lambdaSelection"
		)
		testthat::expect_error(
			object = createXLearnerSettings(
				outcomeId = 30L,
				targetOutcomeModelSettings = settings,
				comparatorOutcomeModelSettings = settings,
				weightsModelSettings = mutated,
				targetMetaModelSettings = createLinearRegressionMetaModelSettings(),
				comparatorMetaModelSettings = createLinearRegressionMetaModelSettings()
			),
			regexp = "weightsModelSettings\\$lambdaSelection"
		)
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

testthat::test_that(
	desc = "linear-regression meta-model settings preserve their contract",
	code = {
		settings <- createLinearRegressionMetaModelSettings()
		testthat::expect_identical(
			object = settings,
			expected = structure(
				.Data = list(
					method = "linearRegression",
					lambda = NULL,
					nfolds = 10L,
					seed = 1L
				),
				class = c("LinearRegressionMetaModelSettings", "MetaModelSettings")
			)
		)
		testthat::expect_identical(
			object = createLinearRegressionMetaModelSettings(
				lambda = 0.1,
				nfolds = 3,
				seed = 0
			),
			expected = structure(
				.Data = list(
					method = "linearRegression",
					lambda = 0.1,
					nfolds = 3L,
					seed = 0L
				),
				class = c("LinearRegressionMetaModelSettings", "MetaModelSettings")
			)
		)
		invalidFields <- list(
			lambda = list(NA_real_, Inf, 0, -1, c(0.1, 0.2), "0.1"),
			nfolds = list(NULL, NA_real_, Inf, 2, 3.5, .Machine$integer.max + 1, "3"),
			seed = list(NULL, NA_real_, Inf, -1, 1.5, .Machine$integer.max + 1, "1")
		)
		for (field in names(invalidFields)) {
			for (value in invalidFields[[field]]) {
				arguments <- stats::setNames(list(value), field)
				testthat::expect_error(
					object = do.call(
						what = createLinearRegressionMetaModelSettings,
						args = arguments
					),
					regexp = field
				)
			}
		}
	}
)

testthat::test_that(
	desc = "meta-model validation rejects malformed mutable settings",
	code = {
		settings <- createLinearRegressionMetaModelSettings()
		reordered <- settings[c("seed", "method", "lambda", "nfolds")]
		class(reordered) <- class(settings)
		testthat::expect_silent(
			PatientLevelCausalEffect:::validateMetaModelSettings(settings = reordered)
		)

		missingField <- settings
		missingField$lambda <- NULL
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
			missingField,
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
					seed = 1L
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
			seed = 0
		)
		testthat::expect_identical(object = custom$numberOfTrees, expected = 2L)
		testthat::expect_identical(object = custom$numberOfVariablesToTry, expected = 1L)
		testthat::expect_identical(object = custom$minimumNodeSize, expected = 2L)
		testthat::expect_identical(object = custom$minimumTerminalNodeSize, expected = 2L)
		testthat::expect_identical(object = custom$maximumDepth, expected = 3L)
		testthat::expect_identical(object = custom$numberOfRandomSplits, expected = 2L)
		testthat::expect_identical(object = custom$seed, expected = 0L)
		testthat::expect_identical(
			object = custom$splitSelectionWeights,
			expected = splitSelectionWeights
		)
		testthat::expect_identical(
			object = custom$alwaysSplitCovariateIds,
			expected = alwaysSplitCovariateIds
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
		invalidFields <- list(
			numberOfTrees = list(NULL, 0, 1.5, Inf),
			numberOfVariablesToTry = list(0, 1.5, Inf),
			importance = list(NA_character_, "other", c("none", "impurity")),
			minimumNodeSize = list(0, 1.5),
			minimumTerminalNodeSize = list(0, 1.5),
			maximumDepth = list(0, 1.5, Inf),
			sampleWithReplacement = list(NA, 1, c(TRUE, FALSE)),
			sampleFraction = list(NA_real_, 0, 1.1, Inf),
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
				c("invalid" = 0.5)
			),
			alwaysSplitCovariateIds = list(numeric(), c(0, 1), c(1, 1), c(1, Inf)),
			scalePermutationImportance = list(NA, 1, c(TRUE, FALSE)),
			calculateLocalImportance = list(NA, 1, c(TRUE, FALSE)),
			regularizationFactor = list(0, 1.1, Inf),
			regularizationUsesDepth = list(NA, 1, c(TRUE, FALSE)),
			calculateOutOfBagError = list(NA, 1, c(TRUE, FALSE)),
			seed = list(-1, 1.5, Inf)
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
		targetOutcomeModelSettings <- createGlmnetOutcomeModelSettings()
		comparatorOutcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = makeModelSettings()
		)
		weightsModelSettings <- createGlmnetOutcomeModelSettings()
		targetMetaModelSettings <- createLinearRegressionMetaModelSettings(lambda = 0.1)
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
		outcomeModelSettings <- createGlmnetOutcomeModelSettings()
		metaModelSettings <- createLinearRegressionMetaModelSettings()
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
			invalidArguments[[argumentName]] <- createGlmnetOutcomeModelSettings(
				outcomeType = "continuous"
			)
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
		outcomeModelSettings <- createGlmnetOutcomeModelSettings()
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
