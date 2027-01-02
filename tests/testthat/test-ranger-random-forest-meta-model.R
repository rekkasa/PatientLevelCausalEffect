makeRangerFixture <- function(
	rowIds = as.numeric(seq_len(30L)),
	covariateIds = c(101, 102, 103, 104, 100000101),
	missingMeansZero = "Y",
	binaryResponse = FALSE
) {
	nRows <- length(rowIds)
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	if (length(covariateIds) == 0L) {
		covariates <- data.frame(
			rowId = numeric(),
			covariateId = numeric(),
			covariateValue = numeric(),
			stringsAsFactors = FALSE
		)
		covariateRef <- data.frame(
			covariateId = numeric(),
			covariateName = character(),
			analysisId = integer(),
			conceptId = numeric(),
			stringsAsFactors = FALSE
		)
	} else {
		covariates <- do.call(
			what = rbind,
			args = lapply(
				X = seq_along(covariateIds),
				FUN = function(index) {
					values <- if (index == 1L) {
						seq_len(nRows) / nRows
					} else if (index == 2L) {
						as.numeric((seq_len(nRows) %% 2L) == 0L)
					} else if (index == 3L) {
						sin(seq_len(nRows) * 0.7)
					} else if (index == 4L) {
						cos(seq_len(nRows) * 0.5)
					} else {
						as.numeric((seq_len(nRows) %% 3L) == 0L)
					}
					nonZero <- values != 0
					if (!any(nonZero)) {
						return(NULL)
					}
					data.frame(
						rowId = rowIds[nonZero],
						covariateId = rep.int(
							x = covariateIds[[index]],
							times = sum(nonZero)
						),
						covariateValue = as.numeric(values[nonZero]),
						stringsAsFactors = FALSE
					)
				}
			)
		)
		if (is.null(covariates)) {
			covariates <- data.frame(
				rowId = numeric(),
				covariateId = numeric(),
				covariateValue = numeric(),
				stringsAsFactors = FALSE
			)
		}
		covariateRef <- data.frame(
			covariateId = as.numeric(covariateIds),
			covariateName = paste("Feature", covariateIds),
			analysisId = rep.int(x = 1L, times = length(covariateIds)),
			conceptId = seq_along(covariateIds) * 10,
			stringsAsFactors = FALSE
		)
	}
	covariateData$covariates <- covariates
	covariateData$covariateRef <- covariateRef
	covariateData$analysisRef <- data.frame(
		analysisId = 1L,
		analysisName = "Baseline",
		domainId = "Measurement",
		startDay = -30L,
		endDay = -1L,
		isBinary = "N",
		missingMeansZero = missingMeansZero,
		stringsAsFactors = FALSE
	)
	population <- data.frame(
		rowId = rowIds,
		subjectId = rowIds + 1000,
		treatment = rep(x = c(0L, 1L), length.out = nRows),
		cohortDefinitionId = rep(x = c(20L, 10L), length.out = nRows),
		indexDate = as.Date(rep(x = "2020-01-01", times = nRows)),
		cohortEndDate = as.Date(rep(x = "2020-01-20", times = nRows)),
		observationPeriodStartDate = as.Date(rep(x = "2019-01-01", times = nRows)),
		observationPeriodEndDate = as.Date(rep(x = "2020-01-31", times = nRows)),
		followUpEndDate = as.Date(rep(x = "2020-01-20", times = nRows)),
		stringsAsFactors = FALSE
	)
	outcomeRows <- rowIds[seq_len(min(2L, nRows))]
	outcomes <- data.frame(
		rowId = outcomeRows,
		outcomeId = rep.int(x = 30L, times = length(outcomeRows)),
		outcomeDate = as.Date(rep(x = "2020-01-06", times = length(outcomeRows))),
		daysToEvent = rep.int(x = 5L, times = length(outcomeRows)),
		stringsAsFactors = FALSE
	)
	data <- PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData,
		population = population,
		outcomes = outcomes,
		studySettings = PatientLevelCausalEffect::createPlceStudySettings(
			targetId = 10L,
			comparatorId = 20L,
			outcomeIds = 30L,
			riskWindowEnd = 14L
		)
	)
	orderedRowIds <- rev(rowIds)
	y <- if (isTRUE(binaryResponse)) {
		as.numeric(seq_along(orderedRowIds) %% 2L)
	} else {
		idx <- seq_len(nRows)
		pmax(
			-0.95,
			pmin(
				0.95,
				0.4 * (idx / nRows) - 0.3 * sin(idx * 0.7) + 0.2 * ((idx %% 2L) == 0L)
			)
		)[rev(idx)]
	}
	list(
		data = data,
		population = data.frame(rowId = orderedRowIds, stringsAsFactors = FALSE),
		response = data.frame(
			rowId = orderedRowIds,
			value = y,
			stringsAsFactors = FALSE
		)
	)
}

snapshotRangerPlceData <- function(data) {
	list(
		covariates = PatientLevelCausalEffect:::collectTable(data$covariates),
		covariateRef = PatientLevelCausalEffect:::collectTable(data$covariateRef),
		analysisRef = PatientLevelCausalEffect:::collectTable(data$analysisRef),
		population = PatientLevelCausalEffect:::collectTable(data@population),
		outcomes = PatientLevelCausalEffect:::collectTable(data@outcomes)
	)
}

rangerTestDirectory <- function(envir = parent.frame()) {
	path <- tempfile(pattern = "ranger-meta-model-")
	withr::defer(expr = unlink(x = path, recursive = TRUE), envir = envir)
	path
}

# ---------------------------------------------------------------------------
# Unconditional tests (do not require ranger to be installed)
# ---------------------------------------------------------------------------

testthat::test_that(
	desc = "RangerRandomForestMetaModel validates settings and unfitted state",
	code = {
		fixture <- makeRangerFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = 20L
		)
		model <- PatientLevelCausalEffect:::createRandomForestMetaModel(
			metaModelSettings = settings
		)
		testthat::expect_s3_class(object = model, class = "RangerRandomForestMetaModel")
		testthat::expect_false(object = model$isFitted())
		testthat::expect_identical(object = model$getSettings(), expected = settings)
		testthat::expect_error(
			object = model$predict(data = fixture$data, population = fixture$population),
			regexp = "Call fit"
		)
		testthat::expect_error(
			object = model$getTuningResults(),
			regexp = "Call fit"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::RangerRandomForestMetaModel$new(
				metaModelSettings = PatientLevelCausalEffect::createLinearRegressionMetaModelSettings()
			),
			regexp = "RandomForestMetaModelSettings"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::RangerRandomForestMetaModel$new(
				metaModelSettings = list()
			),
			regexp = "MetaModelSettings"
		)
	}
)

testthat::test_that(
	desc = "expandRandomForestGrid produces deterministic Cartesian grid with typed NAs",
	code = {
		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = c(10L, 20L),
			numberOfVariablesToTry = NULL,
			minimumNodeSize = c(5L, 10L),
			minimumTerminalNodeSize = 1L,
			maximumDepth = c(0L, 3L),
			sampleFraction = NULL,
			regularizationFactor = c(0.5, 1)
		)
		grid <- PatientLevelCausalEffect:::expandRandomForestGrid(settings = settings)
		testthat::expect_identical(
			object = names(grid),
			expected = c(
				"numberOfTrees",
				"numberOfVariablesToTry",
				"minimumNodeSize",
				"minimumTerminalNodeSize",
				"maximumDepth",
				"sampleFraction",
				"regularizationFactor"
			)
		)
		testthat::expect_identical(object = nrow(grid), expected = 16L)
		testthat::expect_identical(object = rownames(grid), expected = as.character(seq_len(16L)))
		testthat::expect_true(object = is.integer(grid$numberOfVariablesToTry))
		testthat::expect_true(object = all(is.na(grid$numberOfVariablesToTry)))
		testthat::expect_true(object = is.double(grid$sampleFraction))
		testthat::expect_true(object = all(is.na(grid$sampleFraction)))
		testthat::expect_identical(object = grid$numberOfTrees[1:2], expected = c(10L, 20L))
		testthat::expect_identical(object = unique(grid$maximumDepth), expected = c(0L, 3L))
	}
)

testthat::test_that(
	desc = "resolveRangerCovariateParameters matches numerically and rejects unknown IDs",
	code = {
		fittedIds <- c(101, 102, 100000101)
		withr::with_options(
			new = list(scipen = -5),
			code = {
				columnNames <- as.character(fittedIds)
				settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
					splitSelectionWeights = c("101" = 0.2),
					alwaysSplitCovariateIds = c(100000101)
				)
				resolved <- PatientLevelCausalEffect:::resolveRangerCovariateParameters(
					settings = settings,
					fittedIds = fittedIds,
					columnNames = columnNames
				)
				testthat::expect_identical(
					object = resolved$splitSelectWeights,
					expected = c(0.2, 1, 1)
				)
				testthat::expect_identical(
					object = resolved$alwaysSplitPositions,
					expected = 3L
				)
				testthat::expect_identical(
					object = resolved$alwaysSplitVariables,
					expected = columnNames[[3L]]
				)
			}
		)

		unknownWeightSettings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			splitSelectionWeights = c("999999" = 0.5)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::resolveRangerCovariateParameters(
				settings = unknownWeightSettings,
				fittedIds = fittedIds,
				columnNames = as.character(fittedIds)
			),
			regexp = "splitSelectionWeights.*unknown"
		)

		unknownAlwaysSettings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			alwaysSplitCovariateIds = c(999999)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::resolveRangerCovariateParameters(
				settings = unknownAlwaysSettings,
				fittedIds = fittedIds,
				columnNames = as.character(fittedIds)
			),
			regexp = "alwaysSplitCovariateIds.*unknown"
		)

		testthat::expect_error(
			object = PatientLevelCausalEffect:::resolveRangerCovariateParameters(
				settings = PatientLevelCausalEffect::createRandomForestMetaModelSettings(),
				fittedIds = c(101, 102),
				columnNames = c("dup", "dup")
			),
			regexp = "unique"
		)
	}
)

testthat::test_that(
	desc = "validateRangerFeatureBounds enforces covariate, mtry, always-split, and zero-weight rules",
	code = {
		makeGrid <- function(mtry = NA_integer_) {
			data.frame(
				numberOfTrees = 10L,
				numberOfVariablesToTry = as.integer(mtry),
				minimumNodeSize = 5L,
				minimumTerminalNodeSize = 1L,
				maximumDepth = NA_integer_,
				sampleFraction = NA_real_,
				regularizationFactor = 1,
				stringsAsFactors = FALSE
			)
		}

		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateRangerFeatureBounds(
				grid = makeGrid(),
				columnCount = 0L
			),
			regexp = "at least one covariate"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateRangerFeatureBounds(
				grid = makeGrid(mtry = 6L),
				columnCount = 5L
			),
			regexp = "cannot exceed"
		)
		testthat::expect_true(
			object = PatientLevelCausalEffect:::validateRangerFeatureBounds(
				grid = makeGrid(mtry = 4L),
				columnCount = 5L,
				alwaysSplitPositions = 5L
			)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateRangerFeatureBounds(
				grid = makeGrid(mtry = 5L),
				columnCount = 5L,
				alwaysSplitPositions = 5L
			),
			regexp = "alwaysSplitCovariateIds"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateRangerFeatureBounds(
				grid = makeGrid(mtry = NA_integer_),
				columnCount = 2L,
				alwaysSplitPositions = c(1L, 2L)
			),
			regexp = "alwaysSplitCovariateIds"
		)
		testthat::expect_true(
			object = PatientLevelCausalEffect:::validateRangerFeatureBounds(
				grid = makeGrid(mtry = 2L),
				columnCount = 5L,
				splitSelectWeights = c(0, 1, 1, 0, 1),
				alwaysSplitPositions = 5L
			)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateRangerFeatureBounds(
				grid = makeGrid(mtry = 3L),
				columnCount = 5L,
				splitSelectWeights = c(0, 1, 1, 0, 1),
				alwaysSplitPositions = 5L
			),
			regexp = "Too many zero splitSelectionWeights"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateRangerFeatureBounds(
				grid = makeGrid(mtry = NA_integer_),
				columnCount = 5L,
				splitSelectWeights = c(0, 1, 0, 0, 0)
			),
			regexp = "Too many zero splitSelectionWeights"
		)
	}
)

testthat::test_that(
	desc = "buildRangerFitArguments maps enums, omits unset optionals, and overrides importance",
	code = {
		x <- Matrix::Matrix(data = 1, nrow = 4L, ncol = 2L, sparse = TRUE)
		colnames(x) <- c("101", "102")
		y <- c(0.1, 0.2, 0.3, 0.4)

		defaultSettings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfThreads = NULL
		)
		defaultCandidate <- PatientLevelCausalEffect:::expandRandomForestGrid(defaultSettings)
		defaultArgs <- PatientLevelCausalEffect:::buildRangerFitArguments(
			x = x,
			y = y,
			settings = defaultSettings,
			candidate = defaultCandidate
		)
		for (omitted in c(
			"mtry",
			"max.depth",
			"sample.fraction",
			"split.select.weights",
			"always.split.variables",
			"num.threads"
		)) {
			testthat::expect_false(object = omitted %in% names(defaultArgs))
		}
		testthat::expect_true(object = defaultArgs$write.forest)
		testthat::expect_false(object = defaultArgs$classification)
		testthat::expect_false(object = defaultArgs$verbose)

		zeroDepthCandidate <- defaultCandidate
		zeroDepthCandidate$maximumDepth <- 0L
		zeroDepthArgs <- PatientLevelCausalEffect:::buildRangerFitArguments(
			x = x,
			y = y,
			settings = defaultSettings,
			candidate = zeroDepthCandidate
		)
		testthat::expect_false(object = "max.depth" %in% names(zeroDepthArgs))

		fullSettings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = 30L,
			numberOfVariablesToTry = 1L,
			importance = "permutation",
			minimumNodeSize = 6L,
			minimumTerminalNodeSize = 2L,
			maximumDepth = 4L,
			sampleWithReplacement = FALSE,
			sampleFraction = 0.7,
			splitRule = "extraTrees",
			numberOfRandomSplits = 3L,
			scalePermutationImportance = TRUE,
			calculateLocalImportance = TRUE,
			regularizationFactor = 0.5,
			regularizationUsesDepth = TRUE,
			calculateOutOfBagError = TRUE,
			seed = 42L,
			numberOfThreads = 2L
		)
		fullCandidate <- PatientLevelCausalEffect:::expandRandomForestGrid(fullSettings)
		fullArgs <- PatientLevelCausalEffect:::buildRangerFitArguments(
			x = x,
			y = y,
			settings = fullSettings,
			candidate = fullCandidate,
			splitSelectWeights = c(0.5, 1),
			alwaysSplitVariables = "102",
			overrideImportanceNone = FALSE
		)
		testthat::expect_identical(object = fullArgs$mtry, expected = 1L)
		testthat::expect_identical(object = fullArgs$max.depth, expected = 4L)
		testthat::expect_identical(object = fullArgs$sample.fraction, expected = 0.7)
		testthat::expect_identical(object = fullArgs$splitrule, expected = "extratrees")
		testthat::expect_identical(object = fullArgs$num.random.splits, expected = 3L)
		testthat::expect_identical(object = fullArgs$importance, expected = "permutation")
		testthat::expect_true(object = fullArgs$scale.permutation.importance)
		testthat::expect_true(object = fullArgs$local.importance)
		testthat::expect_identical(object = fullArgs$split.select.weights, expected = c(0.5, 1))
		testthat::expect_identical(object = fullArgs$always.split.variables, expected = "102")
		testthat::expect_identical(object = fullArgs$num.threads, expected = 2L)

		overrideArgs <- PatientLevelCausalEffect:::buildRangerFitArguments(
			x = x,
			y = y,
			settings = fullSettings,
			candidate = fullCandidate,
			overrideImportanceNone = TRUE
		)
		testthat::expect_identical(object = overrideArgs$importance, expected = "none")
		testthat::expect_false(object = overrideArgs$scale.permutation.importance)
		testthat::expect_false(object = overrideArgs$local.importance)

		icSettings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			importance = "impurityCorrected",
			splitRule = "maxStat",
			maximumStatisticAlpha = 0.3,
			minimumStatisticProportion = 0.2
		)
		icArgs <- PatientLevelCausalEffect:::buildRangerFitArguments(
			x = x,
			y = y,
			settings = icSettings,
			candidate = PatientLevelCausalEffect:::expandRandomForestGrid(icSettings)
		)
		testthat::expect_identical(object = icArgs$importance, expected = "impurity_corrected")
		testthat::expect_identical(object = icArgs$splitrule, expected = "maxstat")
		testthat::expect_identical(object = icArgs$alpha, expected = 0.3)
		testthat::expect_identical(object = icArgs$minprop, expected = 0.2)
	}
)

testthat::test_that(
	desc = "validateFittedRangerModel and extractRangerOobMse validate outputs",
	code = {
		validFit <- structure(
			.Data = list(treetype = "Regression", forest = list(), prediction.error = 0.25),
			class = "ranger"
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::validateFittedRangerModel(validFit),
			expected = validFit
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateFittedRangerModel(list()),
			regexp = "regression forest"
		)
		classFit <- validFit
		classFit$treetype <- "Classification"
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateFittedRangerModel(classFit),
			regexp = "regression forest"
		)
		noForestFit <- validFit
		noForestFit$forest <- NULL
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateFittedRangerModel(noForestFit),
			regexp = "regression forest"
		)

		testthat::expect_identical(
			object = PatientLevelCausalEffect:::extractRangerOobMse(validFit, requireFinite = TRUE),
			expected = 0.25
		)
		nanFit <- validFit
		nanFit$prediction.error <- NaN
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::extractRangerOobMse(nanFit, requireFinite = FALSE),
			expected = NA_real_
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::extractRangerOobMse(nanFit, requireFinite = TRUE),
			regexp = "finite out-of-bag"
		)
	}
)

testthat::test_that(
	desc = "RangerRandomForestMetaModel aborts cleanly when ranger is unavailable",
	code = {
		fixture <- makeRangerFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = 10L
		)
		model <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
		outDir <- tempfile(pattern = "ranger-missing-")
		testthat::local_mocked_bindings(
			checkRangerInstalled = function() rlang::abort("ranger missing"),
			.package = "PatientLevelCausalEffect"
		)
		testthat::expect_error(
			object = model$fit(
				data = fixture$data,
				population = fixture$population,
				outputDirectory = outDir,
				response = fixture$response
			),
			regexp = "ranger missing"
		)
		testthat::expect_false(object = dir.exists(outDir))
		testthat::expect_false(object = model$isFitted())
	}
)

testthat::test_that(
	desc = "RangerRandomForestMetaModel mocked tuning handles tie-breaking, importance refit, non-finite OOB, and num.threads",
	code = {
		fixture <- makeRangerFixture(rowIds = as.numeric(seq_len(12L)))
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = c(10L, 20L, 30L),
			importance = "permutation",
			scalePermutationImportance = TRUE,
			calculateLocalImportance = TRUE,
			numberOfThreads = 3L
		)
		recordedFitCalls <- list()
		recordedPredictCalls <- list()
		errorsByTrees <- c("10" = 0.5, "20" = 0.2, "30" = 0.2)
		successEvents <- character()

		local({
			testthat::local_mocked_bindings(
				checkRangerInstalled = function() invisible(NULL),
				logPlceEvent = function(level, event, fields = list()) {
					successEvents <<- c(successEvents, event)
					invisible(NULL)
				},
				fitRangerForest = function(args) {
					recordedFitCalls <<- c(recordedFitCalls, list(args))
					structure(
						.Data = list(
							treetype = "Regression",
							forest = list(id = args$num.trees),
							prediction.error = unname(errorsByTrees[[as.character(args$num.trees)]])
						),
						class = "ranger"
					)
				},
				predictRangerForest = function(args) {
					recordedPredictCalls <<- c(recordedPredictCalls, list(args))
					list(predictions = rep.int(x = 0.1, times = nrow(args$data)))
				},
				.package = "PatientLevelCausalEffect"
			)

			model <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
			outDir <- rangerTestDirectory()
			fitted <- model$fit(
				data = fixture$data,
				population = fixture$population,
				outputDirectory = outDir,
				response = fixture$response
			)
			# 3 candidate evaluations + 1 importance refit on winner (20 trees, first tie).
			testthat::expect_length(object = recordedFitCalls, n = 4L)
			for (i in 1:3) {
				testthat::expect_identical(
					object = recordedFitCalls[[i]]$importance,
					expected = "none"
				)
				testthat::expect_false(
					object = recordedFitCalls[[i]]$scale.permutation.importance
				)
				testthat::expect_false(
					object = recordedFitCalls[[i]]$local.importance
				)
				testthat::expect_identical(
					object = recordedFitCalls[[i]]$num.threads,
					expected = 3L
				)
			}
			testthat::expect_identical(
				object = recordedFitCalls[[4L]]$num.trees,
				expected = 20L
			)
			testthat::expect_identical(
				object = recordedFitCalls[[4L]]$importance,
				expected = "permutation"
			)
			testthat::expect_true(
				object = recordedFitCalls[[4L]]$scale.permutation.importance
			)
			testthat::expect_true(
				object = recordedFitCalls[[4L]]$local.importance
			)
			testthat::expect_identical(object = fitted$forest$id, expected = 20L)
			tuning <- model$getTuningResults()
			testthat::expect_identical(object = tuning$selectedIndex, expected = 2L)
			testthat::expect_identical(object = tuning$bestOobMse, expected = 0.2)
			testthat::expect_identical(
				object = tuning$grid$selected,
				expected = c(FALSE, TRUE, FALSE)
			)

			preds <- model$predict(data = fixture$data, population = fixture$population)
			testthat::expect_length(object = preds, n = nrow(fixture$population))
			testthat::expect_identical(
				object = recordedPredictCalls[[1L]]$num.threads,
				expected = 3L
			)
			testthat::expect_identical(
				object = successEvents,
				expected = c(
					"outcome_model.fit.started",
					"outcome_model.fit.completed",
					"outcome_model.predict.started",
					"outcome_model.predict.completed"
				)
			)
		})

		# Non-finite OOB during tuning aborts and leaves adapter unfitted.
		events <- character()
		local({
			testthat::local_mocked_bindings(
				checkRangerInstalled = function() invisible(NULL),
				logPlceEvent = function(level, event, fields = list()) {
					events <<- c(events, event)
					invisible(NULL)
				},
				fitRangerForest = function(args) {
					structure(
						.Data = list(
							treetype = "Regression",
							forest = list(),
							prediction.error = NaN
						),
						class = "ranger"
					)
				},
				.package = "PatientLevelCausalEffect"
			)
			model <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
			outDir <- rangerTestDirectory()
			testthat::expect_error(
				object = model$fit(
					data = fixture$data,
					population = fixture$population,
					outputDirectory = outDir,
					response = fixture$response
				),
				regexp = "finite out-of-bag"
			)
			testthat::expect_false(object = model$isFitted())
			testthat::expect_false(object = file.exists(file.path(outDir, "model.rds")))
			testthat::expect_identical(
				object = events,
				expected = c("outcome_model.fit.started", "outcome_model.fit.failed")
			)
		})
	}
)

testthat::test_that(
	desc = "RangerRandomForestMetaModel aborts cleanly on missing ranger or invalid predict return during predict",
	code = {
		fixture <- makeRangerFixture(rowIds = as.numeric(seq_len(12L)))
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = 10L
		)
		model <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
		outDir <- rangerTestDirectory()

		local({
			testthat::local_mocked_bindings(
				checkRangerInstalled = function() invisible(NULL),
				fitRangerForest = function(args) {
					structure(
						.Data = list(
							treetype = "Regression",
							forest = list(id = args$num.trees),
							prediction.error = 0.25
						),
						class = "ranger"
					)
				},
				.package = "PatientLevelCausalEffect"
			)
			model$fit(
				data = fixture$data,
				population = fixture$population,
				outputDirectory = outDir,
				response = fixture$response
			)
		})
		testthat::expect_true(object = model$isFitted())

		missingEvents <- character()
		local({
			testthat::local_mocked_bindings(
				checkRangerInstalled = function() rlang::abort("ranger missing"),
				logPlceEvent = function(level, event, fields = list()) {
					missingEvents <<- c(missingEvents, event)
					invisible(NULL)
				},
				.package = "PatientLevelCausalEffect"
			)
			testthat::expect_error(
				object = model$predict(data = fixture$data, population = fixture$population),
				regexp = "ranger missing"
			)
		})
		testthat::expect_identical(
			object = missingEvents,
			expected = c("outcome_model.predict.started", "outcome_model.predict.failed")
		)

		invalidReturnEvents <- character()
		local({
			testthat::local_mocked_bindings(
				checkRangerInstalled = function() invisible(NULL),
				logPlceEvent = function(level, event, fields = list()) {
					invalidReturnEvents <<- c(invalidReturnEvents, event)
					invisible(NULL)
				},
				predictRangerForest = function(args) {
					42
				},
				.package = "PatientLevelCausalEffect"
			)
			testthat::expect_error(
				object = model$predict(data = fixture$data, population = fixture$population),
				regexp = "valid prediction object"
			)
		})
		testthat::expect_identical(
			object = invalidReturnEvents,
			expected = c("outcome_model.predict.started", "outcome_model.predict.failed")
		)
	}
)

# ---------------------------------------------------------------------------
# Live ranger tests (require ranger >= 0.16.0)
# ---------------------------------------------------------------------------

testthat::test_that(
	desc = "RangerRandomForestMetaModel fits single regression forest, persists model.rds, and matches direct predict",
	code = {
		testthat::skip_if_not_installed(pkg = "ranger", minimum_version = "0.16.0")
		fixture <- makeRangerFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		originalData <- snapshotRangerPlceData(fixture$data)
		originalPopulation <- fixture$population
		originalResponse <- fixture$response

		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = 25L,
			seed = 11L,
			numberOfThreads = 1L
		)
		model <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
		outDir <- rangerTestDirectory()
		fitted <- model$fit(
			data = fixture$data,
			population = fixture$population,
			outputDirectory = outDir,
			response = fixture$response
		)
		testthat::expect_s3_class(object = fitted, class = "ranger")
		testthat::expect_identical(object = fitted$treetype, expected = "Regression")
		testthat::expect_true(object = model$isFitted())

		artifactPath <- file.path(outDir, "model.rds")
		testthat::expect_true(object = file.exists(artifactPath))
		artifact <- readRDS(file = artifactPath)
		testthat::expect_identical(
			object = names(artifact),
			expected = c(
				"model",
				"outcomeType",
				"featureSchema",
				"settings",
				"tuningResults"
			)
		)
		testthat::expect_identical(object = artifact$outcomeType, expected = "continuous")
		testthat::expect_s3_class(object = artifact$model, class = "ranger")
		testthat::expect_s3_class(object = artifact$featureSchema, class = "PlceFeatureSchema")
		testthat::expect_identical(object = artifact$settings, expected = settings)
		testthat::expect_identical(object = artifact$tuningResults, expected = model$getTuningResults())
		testthat::expect_identical(object = nrow(artifact$tuningResults$grid), expected = 1L)
		testthat::expect_identical(object = artifact$tuningResults$selectedIndex, expected = 1L)
		testthat::expect_true(object = artifact$tuningResults$grid$selected[[1L]])
		testthat::expect_true(object = is.finite(artifact$tuningResults$bestOobMse))

		preds <- model$predict(data = fixture$data, population = fixture$population)
		testthat::expect_null(object = names(preds))
		testthat::expect_length(object = preds, n = nrow(fixture$population))
		testthat::expect_true(object = all(is.finite(preds)))

		sparse <- PatientLevelCausalEffect::toSparseMatrix(
			data = fixture$data,
			population = fixture$population
		)
		x <- sparse$dataMatrix
		colnames(x) <- as.character(sparse$covariateMap$covariateId)
		direct <- unname(stats::predict(
			object = fitted,
			data = x,
			verbose = FALSE,
			num.threads = 1L
		)$predictions)
		testthat::expect_equal(object = preds, expected = direct)

		# Caller inputs remain unmodified.
		testthat::expect_identical(
			object = snapshotRangerPlceData(fixture$data),
			expected = originalData
		)
		testthat::expect_identical(object = fixture$population, expected = originalPopulation)
		testthat::expect_identical(object = fixture$response, expected = originalResponse)
	}
)

testthat::test_that(
	desc = "RangerRandomForestMetaModel allows unavailable OOB error on single-candidate fits",
	code = {
		testthat::skip_if_not_installed(pkg = "ranger", minimum_version = "0.16.0")
		fixture <- makeRangerFixture()
		withr::defer(expr = Andromeda::close(fixture$data))

		for (settings in list(
			PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				calculateOutOfBagError = FALSE
			),
			PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				sampleWithReplacement = FALSE,
				sampleFraction = 1
			)
		)) {
			model <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
			model$fit(
				data = fixture$data,
				population = fixture$population,
				outputDirectory = rangerTestDirectory(),
				response = fixture$response
			)
			testthat::expect_true(object = model$isFitted())
			testthat::expect_true(object = is.na(model$getTuningResults()$bestOobMse))
		}
	}
)

testthat::test_that(
	desc = "RangerRandomForestMetaModel tunes multi-candidate OOB grid and keeps binary y as regression",
	code = {
		testthat::skip_if_not_installed(pkg = "ranger", minimum_version = "0.16.0")
		fixture <- makeRangerFixture()
		withr::defer(expr = Andromeda::close(fixture$data))

		tunedSettings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = c(15L, 30L),
			maximumDepth = c(0L, 2L),
			importance = "permutation",
			scalePermutationImportance = TRUE,
			calculateLocalImportance = TRUE,
			seed = 7L,
			numberOfThreads = 1L
		)
		model <- PatientLevelCausalEffect:::createRandomForestMetaModel(tunedSettings)
		fitted <- model$fit(
			data = fixture$data,
			population = fixture$population,
			outputDirectory = rangerTestDirectory(),
			response = fixture$response
		)
		testthat::expect_identical(object = fitted$treetype, expected = "Regression")
		testthat::expect_identical(object = fitted$importance.mode, expected = "permutation")
		testthat::expect_false(object = is.null(fitted$variable.importance))
		testthat::expect_false(object = is.null(fitted$variable.importance.local))
		tuning <- model$getTuningResults()
		testthat::expect_identical(object = nrow(tuning$grid), expected = 4L)
		testthat::expect_identical(object = sum(tuning$grid$selected), expected = 1L)
		testthat::expect_true(object = all(is.finite(tuning$grid$oobMse)))
		testthat::expect_equal(
			object = tuning$bestOobMse,
			expected = min(tuning$grid$oobMse)
		)

		binaryFixture <- makeRangerFixture(binaryResponse = TRUE)
		withr::defer(expr = Andromeda::close(binaryFixture$data))
		binModel <- PatientLevelCausalEffect:::createRandomForestMetaModel(
			PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				seed = 3L
			)
		)
		binFit <- binModel$fit(
			data = binaryFixture$data,
			population = binaryFixture$population,
			outputDirectory = rangerTestDirectory(),
			response = binaryFixture$response
		)
		testthat::expect_identical(object = binFit$treetype, expected = "Regression")
	}
)

testthat::test_that(
	desc = "RangerRandomForestMetaModel supports all sparse dgCMatrix ranger options",
	code = {
		testthat::skip_if_not_installed(pkg = "ranger", minimum_version = "0.16.0")
		fixture <- makeRangerFixture()
		withr::defer(expr = Andromeda::close(fixture$data))

		optionSettings <- list(
			variance = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				splitRule = "variance"
			),
			extraTrees = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				splitRule = "extraTrees",
				numberOfRandomSplits = 2L
			),
			maxStat = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				splitRule = "maxStat",
				maximumStatisticAlpha = 0.3,
				minimumStatisticProportion = 0.2
			),
			impurity = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				importance = "impurity"
			),
			impurityCorrected = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				importance = "impurityCorrected"
			),
			permutation = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				importance = "permutation",
				scalePermutationImportance = TRUE,
				calculateLocalImportance = TRUE
			),
			regularized = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				regularizationFactor = 0.5,
				regularizationUsesDepth = TRUE
			),
			splitWeightsZero = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				numberOfVariablesToTry = 3L,
				splitSelectionWeights = c("101" = 0, "102" = 0.5, "104" = 0)
			),
			alwaysLargeId = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				numberOfVariablesToTry = 4L,
				alwaysSplitCovariateIds = c(100000101)
			),
			combinedWeightsAndAlways = PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 15L,
				numberOfVariablesToTry = 2L,
				splitSelectionWeights = c("101" = 0, "102" = 0.5, "104" = 0),
				alwaysSplitCovariateIds = c(100000101)
			)
		)
		for (name in names(optionSettings)) {
			model <- PatientLevelCausalEffect:::createRandomForestMetaModel(
				metaModelSettings = optionSettings[[name]]
			)
			fit <- model$fit(
				data = fixture$data,
				population = fixture$population,
				outputDirectory = rangerTestDirectory(),
				response = fixture$response
			)
			testthat::expect_identical(object = fit$treetype, expected = "Regression")
			# ranger emits an advisory warning when predicting with impurity_corrected.
			preds <- suppressWarnings(
				model$predict(data = fixture$data, population = fixture$population)
			)
			testthat::expect_length(object = preds, n = nrow(fixture$population))
			testthat::expect_true(object = all(is.finite(preds)))
		}

		# Invalid mtry + alwaysSplit fails before outputDirectory is created.
		badDir <- tempfile(pattern = "ranger-bad-mtry-")
		badModel <- PatientLevelCausalEffect:::createRandomForestMetaModel(
			PatientLevelCausalEffect::createRandomForestMetaModelSettings(
				numberOfTrees = 10L,
				numberOfVariablesToTry = 5L,
				alwaysSplitCovariateIds = c(100000101)
			)
		)
		testthat::expect_error(
			object = badModel$fit(
				data = fixture$data,
				population = fixture$population,
				outputDirectory = badDir,
				response = fixture$response
			),
			regexp = "alwaysSplitCovariateIds"
		)
		testthat::expect_false(object = dir.exists(badDir))

		# Zero-covariate design fails before outputDirectory is created.
		zeroFixture <- makeRangerFixture(covariateIds = numeric())
		withr::defer(expr = Andromeda::close(zeroFixture$data))
		zeroDir <- tempfile(pattern = "ranger-zero-cov-")
		zeroModel <- PatientLevelCausalEffect:::createRandomForestMetaModel(
			PatientLevelCausalEffect::createRandomForestMetaModelSettings(numberOfTrees = 10L)
		)
		testthat::expect_error(
			object = zeroModel$fit(
				data = zeroFixture$data,
				population = zeroFixture$population,
				outputDirectory = zeroDir,
				response = zeroFixture$response
			),
			regexp = "at least one covariate"
		)
		testthat::expect_false(object = dir.exists(zeroDir))
	}
)

testthat::test_that(
	desc = "RangerRandomForestMetaModel aligns prediction features and rejects incompatible schemas",
	code = {
		testthat::skip_if_not_installed(pkg = "ranger", minimum_version = "0.16.0")
		fixture <- makeRangerFixture(
			covariateIds = c(101, 102, 103),
			missingMeansZero = "Y"
		)
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = 20L,
			seed = 5L
		)
		model <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
		model$fit(
			data = fixture$data,
			population = fixture$population,
			outputDirectory = rangerTestDirectory(),
			response = fixture$response
		)
		baseline <- model$predict(data = fixture$data, population = fixture$population)

		# 1-row prediction matches corresponding element of full prediction.
		onePop <- fixture$population[1L, , drop = FALSE]
		testthat::expect_equal(
			object = model$predict(data = fixture$data, population = onePop),
			expected = baseline[[1L]]
		)

		# All-zero prediction rows return finite predictions.
		emptyCovData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(emptyCovData))
		emptyCovData$covariates <- PatientLevelCausalEffect:::collectTable(emptyCovData$covariates)[0L, , drop = FALSE]
		zeroPreds <- model$predict(data = emptyCovData, population = fixture$population)
		testthat::expect_length(object = zeroPreds, n = nrow(fixture$population))
		testthat::expect_true(object = all(is.finite(zeroPreds)))

		# Extra prediction-only covariate is ignored.
		extraData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(extraData))
		extraCov <- PatientLevelCausalEffect:::collectTable(extraData$covariates)
		extraRef <- PatientLevelCausalEffect:::collectTable(extraData$covariateRef)
		extraData$covariates <- rbind(
			extraCov,
			data.frame(
				rowId = fixture$population$rowId,
				covariateId = rep.int(x = 999, times = nrow(fixture$population)),
				covariateValue = rep.int(x = 5, times = nrow(fixture$population)),
				stringsAsFactors = FALSE
			)
		)
		extraData$covariateRef <- rbind(
			extraRef,
			data.frame(
				covariateId = 999,
				covariateName = "Extra",
				analysisId = 1L,
				conceptId = 9990,
				stringsAsFactors = FALSE
			)
		)
		testthat::expect_equal(
			object = model$predict(data = extraData, population = fixture$population),
			expected = baseline
		)

		# Absent fitted covariate with missingMeansZero = "Y" matches zeroed covariate.
		absentData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(absentData))
		absentCov <- PatientLevelCausalEffect:::collectTable(absentData$covariates)
		absentRef <- PatientLevelCausalEffect:::collectTable(absentData$covariateRef)
		absentData$covariates <- absentCov[absentCov$covariateId != 103, , drop = FALSE]
		absentData$covariateRef <- absentRef[absentRef$covariateId != 103, , drop = FALSE]
		zeroedData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(zeroedData))
		zeroedData$covariates <- absentCov[absentCov$covariateId != 103, , drop = FALSE]
		testthat::expect_equal(
			object = model$predict(data = absentData, population = fixture$population),
			expected = model$predict(data = zeroedData, population = fixture$population)
		)

		# Conflicting metadata aborts.
		badConceptData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(badConceptData))
		badConceptRef <- PatientLevelCausalEffect:::collectTable(badConceptData$covariateRef)
		badConceptRef$conceptId[1L] <- 777
		badConceptData$covariateRef <- badConceptRef
		testthat::expect_error(
			object = model$predict(data = badConceptData, population = fixture$population),
			regexp = "conceptId"
		)

		# Absent fitted covariate with missingMeansZero = "N" aborts.
		strictFixture <- makeRangerFixture(
			covariateIds = c(101, 102, 103),
			missingMeansZero = "N"
		)
		withr::defer(expr = Andromeda::close(strictFixture$data))
		strictModel <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
		strictModel$fit(
			data = strictFixture$data,
			population = strictFixture$population,
			outputDirectory = rangerTestDirectory(),
			response = strictFixture$response
		)
		strictAbsentData <- PatientLevelCausalEffect:::copyPlceData(strictFixture$data)
		withr::defer(expr = Andromeda::close(strictAbsentData))
		strictCov <- PatientLevelCausalEffect:::collectTable(strictAbsentData$covariates)
		strictRef <- PatientLevelCausalEffect:::collectTable(strictAbsentData$covariateRef)
		strictAbsentData$covariates <- strictCov[strictCov$covariateId != 103, , drop = FALSE]
		strictAbsentData$covariateRef <- strictRef[strictRef$covariateId != 103, , drop = FALSE]
		testthat::expect_error(
			object = strictModel$predict(
				data = strictAbsentData,
				population = strictFixture$population
			),
			regexp = "missingMeansZero"
		)
	}
)

testthat::test_that(
	desc = "RangerRandomForestMetaModel is invariant to scipen changes between fit and predict",
	code = {
		testthat::skip_if_not_installed(pkg = "ranger", minimum_version = "0.16.0")
		fixture <- makeRangerFixture(
			covariateIds = c(101, 102, 100000)
		)
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = 20L,
			seed = 17L,
			numberOfThreads = 1L
		)

		baseline <- withr::with_options(
			new = list(scipen = 999),
			code = {
				baseModel <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
				baseModel$fit(
					data = fixture$data,
					population = fixture$population,
					outputDirectory = rangerTestDirectory(),
					response = fixture$response
				)
				baseModel$predict(data = fixture$data, population = fixture$population)
			}
		)

		for (fitScipen in c(0, -5)) {
			model <- PatientLevelCausalEffect:::createRandomForestMetaModel(settings)
			withr::with_options(
				new = list(scipen = fitScipen),
				code = {
					model$fit(
						data = fixture$data,
						population = fixture$population,
						outputDirectory = rangerTestDirectory(),
						response = fixture$response
					)
				}
			)
			preds <- withr::with_options(
				new = list(scipen = 999),
				code = {
					model$predict(data = fixture$data, population = fixture$population)
				}
			)
			testthat::expect_equal(object = preds, expected = baseline)
		}
	}
)
