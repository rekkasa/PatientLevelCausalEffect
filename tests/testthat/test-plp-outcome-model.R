makeOutcomeModelSettings <- function() {
	structure(
		.Data = list(
			param = list(),
			settings = list(modelType = "binary")
		),
		class = "modelSettings"
	)
}

makeOutcomeModelData <- function(covariateIds = c(101, 102)) {
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariates <- expand.grid(
		rowId = c(1, 2, 3, 4),
		covariateId = covariateIds
	)
	covariates <- covariates[order(covariates$rowId, covariates$covariateId), ]
	covariateData[["covariates"]] <- data.frame(
		rowId = as.numeric(covariates$rowId),
		covariateId = as.numeric(covariates$covariateId),
		covariateValue = rep(1, nrow(covariates))
	)
	covariateData[["covariateRef"]] <- data.frame(
		covariateId = as.numeric(covariateIds)
	)
	population <- data.frame(
		rowId = c(1, 2, 3, 4),
		subjectId = c(101, 102, 103, 104),
		treatment = c(1L, 1L, 0L, 0L),
		cohortDefinitionId = c(10, 10, 20, 20),
		indexDate = as.Date(rep("2020-01-01", 4)),
		cohortEndDate = as.Date(rep("2020-01-20", 4)),
		observationPeriodStartDate = as.Date(rep("2019-01-01", 4)),
		observationPeriodEndDate = as.Date(rep("2020-01-31", 4)),
		followUpEndDate = as.Date(rep("2020-01-20", 4))
	)
	outcomes <- data.frame(
		rowId = c(1, 3),
		outcomeId = c(30, 30),
		outcomeDate = as.Date(c("2020-01-06", "2020-01-06")),
		daysToEvent = c(5L, 5L)
	)
	OmopCate:::newCateData(
		covariateData = covariateData,
		population = population,
		outcomes = outcomes,
		studySettings = createCateStudySettings(
			targetId = 10L,
			comparatorId = 20L,
			outcomeIds = 30L,
			riskWindowEnd = 14L
		)
	)
}

makeOutcomeModelPopulation <- function() {
	data.frame(
		rowId = c(1, 2, 3, 4),
		treatment = c(1L, 1L, 0L, 0L),
		outcomeCount = c(1L, 0L, 1L, 0L),
		timeAtRisk = rep(14L, 4),
		daysToEvent = c(5L, NA_integer_, 5L, NA_integer_),
		survivalTime = c(5L, 14L, 5L, 14L)
	)
}

makeMockTrainData <- function(plpData, population) {
	list(
		covariateData = plpData$covariateData,
		labels = population,
		folds = data.frame(rowId = population$rowId, index = 1L)
	)
}

testthat::test_that(
	desc = "PlpOutcomeModel validates construction settings and state",
	code = {
		modelSettings <- makeOutcomeModelSettings()
		hyperParameterSettings <- structure(
			list(search = "grid"),
			class = "hyperparameterSettings"
		)
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = modelSettings,
			hyperParameterSettings = hyperParameterSettings
		)
		testthat::expect_false(object = model$isFitted())
		testthat::expect_identical(
			object = model$getSettings(),
			expected = list(
				modelSettings = modelSettings,
				hyperParameterSettings = hyperParameterSettings
			)
		)
		opaqueSettings <- structure(list(), class = "modelSettings")
		testthat::expect_identical(
			object = OmopCate:::PlpOutcomeModel$new(
				modelSettings = opaqueSettings
			)$getSettings()$modelSettings,
			expected = opaqueSettings
		)
		testthat::expect_error(
			object = OmopCate:::PlpOutcomeModel$new(
				modelSettings = list()
			),
			regexp = "must inherit from modelSettings"
		)
		testthat::expect_error(
			object = OmopCate:::PlpOutcomeModel$new(
				modelSettings = modelSettings,
				hyperParameterSettings = list()
			),
			regexp = "hyperParameterSettings"
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel fits PLP data without mutating caller inputs",
	code = {
		cateData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(cateData))
		population <- makeOutcomeModelPopulation()
		originalPopulation <- population
		originalCovariates <- OmopCate:::collectTable(cateData$covariates)
		fitArguments <- NULL
		splitPopulation <- NULL
		defaultHyperParameters <- structure(
			list(search = "grid"),
			class = "hyperparameterSettings"
		)
		fittedModel <- structure(list(id = 1L), class = "plpModel")
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				splitPopulation <<- population
				list(Train = makeMockTrainData(
					plpData = plpData,
					population = population
				))
			},
			createHyperparameterSettings = function() defaultHyperParameters,
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				fitArguments <<- list(
					trainData = trainData,
					modelSettings = modelSettings,
					hyperparameterSettings = hyperparameterSettings,
					analysisId = analysisId,
					analysisPath = analysisPath
				)
				fittedModel
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings()
		)
		result <- model$fit(
			data = cateData,
			population = population,
			outputDirectory = outputDirectory
		)
		testthat::expect_identical(object = result, expected = fittedModel)
		testthat::expect_true(object = model$isFitted())
		testthat::expect_true(object = dir.exists(outputDirectory))
		testthat::expect_identical(
			object = fitArguments$modelSettings,
			expected = makeOutcomeModelSettings()
		)
		testthat::expect_identical(
			object = fitArguments$hyperparameterSettings,
			expected = defaultHyperParameters
		)
		testthat::expect_identical(object = fitArguments$analysisId, expected = 1L)
		testthat::expect_true(
			object = all(c("subjectId", "cohortStartDate") %in% names(
				splitPopulation
			))
		)
		testthat::expect_identical(
			object = splitPopulation$subjectId,
			expected = c(101, 102, 103, 104)
		)
		testthat::expect_identical(
			object = splitPopulation$cohortStartDate,
			expected = as.Date(rep("2020-01-01", 4))
		)
		testthat::expect_type(
			object = splitPopulation$outcomeCount,
			type = "double"
		)
		testthat::expect_identical(
			object = splitPopulation$outcomeCount,
			expected = c(1, 0, 1, 0)
		)
		testthat::expect_s3_class(
			object = attr(splitPopulation, "metaData")$populationSettings,
			class = "populationSettings"
		)
		testthat::expect_identical(object = population, expected = originalPopulation)
		testthat::expect_identical(
			object = OmopCate:::collectTable(cateData$covariates),
			expected = originalCovariates
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel accepts selected one-arm T-learner populations",
	code = {
		cateData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(cateData))
		population <- makeOutcomeModelPopulation()
		population <- population[population$treatment == 1L, ]
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeMockTrainData(
					plpData = plpData,
					population = population
				))
			},
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				structure(list(), class = "plpModel")
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings()
		)
		testthat::expect_s3_class(
			object = model$fit(
				data = cateData,
				population = population,
				outputDirectory = outputDirectory
			),
			class = "plpModel"
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel forwards explicit settings to an empty directory",
	code = {
		cateData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(cateData))
		population <- makeOutcomeModelPopulation()
		explicitHyperParameters <- structure(
			list(search = "custom"),
			class = "hyperparameterSettings"
		)
		receivedHyperParameters <- NULL
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeMockTrainData(
					plpData = plpData,
					population = population
				))
			},
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				receivedHyperParameters <<- hyperparameterSettings
				structure(list(), class = "plpModel")
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		dir.create(outputDirectory)
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings(),
			hyperParameterSettings = explicitHyperParameters
		)
		testthat::expect_s3_class(
			object = model$fit(
				data = cateData,
				population = population,
				outputDirectory = outputDirectory
			),
			class = "plpModel"
		)
		testthat::expect_identical(
			object = receivedHyperParameters,
			expected = explicitHyperParameters
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel validates fitting inputs and output directories",
	code = {
		cateData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(cateData))
		population <- makeOutcomeModelPopulation()
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings()
		)
		missingColumn <- population[, setdiff(names(population), "timeAtRisk")]
		testthat::expect_error(
			object = model$fit(
				data = cateData,
				population = missingColumn,
				outputDirectory = tempfile(pattern = "plp-outcome-model-")
			),
			regexp = "columns"
		)
		unmatchedRows <- population
		unmatchedRows$rowId[1] <- 99
		testthat::expect_error(
			object = model$fit(
				data = cateData,
				population = unmatchedRows,
				outputDirectory = tempfile(pattern = "plp-outcome-model-")
			),
			regexp = "reference rows"
		)
		populatedDirectory <- tempfile(pattern = "plp-outcome-model-")
		dir.create(populatedDirectory)
		file.create(file.path(populatedDirectory, "existing.txt"))
		withr::defer(expr = unlink(populatedDirectory, recursive = TRUE))
		fitCalled <- FALSE
		testthat::local_mocked_bindings(
			fitPlp = function(...) {
				fitCalled <<- TRUE
				structure(list(), class = "plpModel")
			},
			.package = "PatientLevelPrediction"
		)
		testthat::expect_error(
			object = model$fit(
				data = cateData,
				population = population,
				outputDirectory = populatedDirectory
			),
			regexp = "empty"
		)
		testthat::expect_false(object = fitCalled)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel prediction preserves row order and retained horizon",
	code = {
		cateData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(cateData))
		trainingPopulation <- makeOutcomeModelPopulation()
		predictArguments <- NULL
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeMockTrainData(
					plpData = plpData,
					population = population
				))
			},
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				structure(list(), class = "plpModel")
			},
			predictPlp = function(plpModel, plpData, population, timepoint) {
				predictArguments <<- list(
					population = population,
					timepoint = timepoint
				)
				data.frame(rowId = c(3, 1), value = c(1.2, -0.2))
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings()
		)
		model$fit(
			data = cateData,
			population = trainingPopulation,
			outputDirectory = outputDirectory
		)
		predictionPopulation <- data.frame(rowId = c(1, 3))
		testthat::expect_identical(
			object = model$predictRisk(
				data = cateData,
				population = predictionPopulation
			),
			expected = c(-0.2, 1.2)
		)
		testthat::expect_identical(
			object = predictArguments$timepoint,
			expected = 14L
		)
		testthat::expect_identical(
			object = predictionPopulation,
			expected = data.frame(rowId = c(1, 3))
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel rejects invalid predictions and feature schemas",
	code = {
		cateData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(cateData))
		trainingPopulation <- makeOutcomeModelPopulation()
		predictions <- data.frame(rowId = c(1, 3), value = c(0.2, 0.8))
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeMockTrainData(
					plpData = plpData,
					population = population
				))
			},
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				structure(list(), class = "plpModel")
			},
			predictPlp = function(plpModel, plpData, population, timepoint) predictions,
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings()
		)
		testthat::expect_error(
			object = model$predictRisk(
				data = cateData,
				population = data.frame(rowId = 1)
			),
			regexp = "Call fit"
		)
		model$fit(
			data = cateData,
			population = trainingPopulation,
			outputDirectory = outputDirectory
		)
		mismatchedData <- makeOutcomeModelData(covariateIds = c(101, 999))
		withr::defer(expr = Andromeda::close(mismatchedData))
		testthat::expect_error(
			object = model$predictRisk(
				data = mismatchedData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "Feature schema mismatch"
		)
		predictions <- data.frame(rowId = c(1, 3), value = c(0.2, Inf))
		testthat::expect_error(
			object = model$predictRisk(
				data = cateData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "finite numeric"
		)
		predictions <- data.frame(rowId = c(1, 1), value = c(0.2, 0.8))
		testthat::expect_error(
			object = model$predictRisk(
				data = cateData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "PLP predictions\\$rowId"
		)
		predictions <- data.frame(rowId = 1, value = 0.2)
		testthat::expect_error(
			object = model$predictRisk(
				data = cateData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "one result"
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel preserves fitted state after a failed refit",
	code = {
		cateData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(cateData))
		population <- makeOutcomeModelPopulation()
		fitCount <- 0L
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeMockTrainData(
					plpData = plpData,
					population = population
				))
			},
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				fitCount <<- fitCount + 1L
				if (fitCount == 2L) {
					rlang::abort("PLP fitting failed")
				}
				structure(list(id = fitCount), class = "plpModel")
			},
			predictPlp = function(plpModel, plpData, population, timepoint) {
				data.frame(rowId = population$rowId, value = plpModel$id / 10)
			},
			.package = "PatientLevelPrediction"
		)
		firstDirectory <- tempfile(pattern = "plp-outcome-model-")
		secondDirectory <- tempfile(pattern = "plp-outcome-model-")
		thirdDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(firstDirectory, recursive = TRUE))
		withr::defer(expr = unlink(secondDirectory, recursive = TRUE))
		withr::defer(expr = unlink(thirdDirectory, recursive = TRUE))
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings()
		)
		model$fit(
			data = cateData,
			population = population,
			outputDirectory = firstDirectory
		)
		testthat::expect_error(
			object = model$fit(
				data = cateData,
				population = population,
				outputDirectory = secondDirectory
			),
			regexp = "PLP fitting failed"
		)
		testthat::expect_true(object = model$isFitted())
		testthat::expect_identical(
			object = model$predictRisk(
				data = cateData,
				population = data.frame(rowId = c(1, 3))
			),
			expected = c(0.1, 0.1)
		)
		model$fit(
			data = cateData,
			population = population,
			outputDirectory = thirdDirectory
		)
		testthat::expect_identical(
			object = model$predictRisk(
				data = cateData,
				population = data.frame(rowId = c(1, 3))
			),
			expected = c(0.3, 0.3)
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel logs fitting and prediction lifecycle events",
	code = {
		cateData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(cateData))
		population <- makeOutcomeModelPopulation()
		events <- character()
		testthat::local_mocked_bindings(
			logCateEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "OmopCate"
		)
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeMockTrainData(
					plpData = plpData,
					population = population
				))
			},
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				structure(list(), class = "plpModel")
			},
			predictPlp = function(plpModel, plpData, population, timepoint) {
				data.frame(rowId = population$rowId, value = 0.5)
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings()
		)
		model$fit(
			data = cateData,
			population = population,
			outputDirectory = outputDirectory
		)
		model$predictRisk(
			data = cateData,
			population = data.frame(rowId = c(1, 3))
		)
		testthat::expect_error(
			object = model$fit(
				data = cateData,
				population = population[, setdiff(names(population), "timeAtRisk")],
				outputDirectory = outputDirectory
			),
			regexp = "columns"
		)
		unfittedModel <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings()
		)
		testthat::expect_error(
			object = unfittedModel$predictRisk(
				data = cateData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "Call fit"
		)
		testthat::expect_identical(
			object = events,
			expected = c(
				"outcome_model.fit.started",
				"outcome_model.fit.completed",
				"outcome_model.predict.started",
				"outcome_model.predict.completed",
				"outcome_model.fit.started",
				"outcome_model.fit.failed",
				"outcome_model.predict.started",
				"outcome_model.predict.failed"
			)
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel keeps logging failures out of PLP operations",
	code = {
		cateData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(cateData))
		population <- makeOutcomeModelPopulation()
		testthat::local_mocked_bindings(
			logCateEvent = function(...) rlang::abort("logger failed"),
			.package = "OmopCate"
		)
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeMockTrainData(
					plpData = plpData,
					population = population
				))
			},
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				structure(list(), class = "plpModel")
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- OmopCate:::PlpOutcomeModel$new(
			modelSettings = makeOutcomeModelSettings()
		)
		testthat::expect_s3_class(
			object = model$fit(
				data = cateData,
				population = population,
				outputDirectory = outputDirectory
			),
			class = "plpModel"
		)
	}
)
