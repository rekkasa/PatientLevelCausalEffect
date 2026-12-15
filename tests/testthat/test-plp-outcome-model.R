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
		covariateId = as.numeric(covariateIds),
		covariateName = paste0("Covariate ", covariateIds),
		analysisId = rep.int(1, times = length(covariateIds)),
		conceptId = rep.int(0, times = length(covariateIds)),
		stringsAsFactors = FALSE
	)
	covariateData[["analysisRef"]] <- data.frame(
		analysisId = 1,
		analysisName = "Analysis 1",
		domainId = "Condition",
		startDay = 0,
		endDay = 0,
		isBinary = "Y",
		missingMeansZero = "Y",
		stringsAsFactors = FALSE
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
	PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData,
		population = population,
		outcomes = outcomes,
		studySettings = createPlceStudySettings(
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
		settings <- createPlpOutcomeModelSettings(
			modelSettings = modelSettings,
			hyperParameterSettings = hyperParameterSettings
		)
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(outcomeModelSettings = settings)
		testthat::expect_false(object = model$isFitted())
		testthat::expect_identical(
			object = model$getSettings(),
			expected = settings
		)
		opaqueSettings <- structure(list(), class = "modelSettings")
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::PlpOutcomeModel$new(
				outcomeModelSettings = createPlpOutcomeModelSettings(modelSettings = opaqueSettings)
			)$getSettings()$modelSettings,
			expected = opaqueSettings
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::PlpOutcomeModel$new(
				outcomeModelSettings = list()
			),
			regexp = "outcomeModelSettings"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::PlpOutcomeModel$new(
				outcomeModelSettings = modelSettings
			),
			regexp = "outcomeModelSettings"
		)
		wrongBackend <- settings
		wrongBackend$backend <- "glmnet"
		testthat::expect_error(
			object = PatientLevelCausalEffect:::PlpOutcomeModel$new(outcomeModelSettings = wrongBackend),
			regexp = "outcomeModelSettings"
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel fits PLP data without mutating caller inputs",
	code = {
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		population <- makeOutcomeModelPopulation()
		originalPopulation <- population
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		fitArguments <- NULL
		saveArguments <- NULL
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
			savePlpModel = function(plpModel, dirPath) {
				saveArguments <<- list(plpModel = plpModel, dirPath = dirPath)
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		result <- model$fit(
			data = plceData,
			population = population,
			outputDirectory = outputDirectory
		)
		testthat::expect_identical(object = result, expected = fittedModel)
		testthat::expect_identical(
			object = saveArguments,
			expected = list(plpModel = fittedModel, dirPath = file.path(outputDirectory, "model"))
		)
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
			object = PatientLevelCausalEffect:::collectTable(plceData$covariates),
			expected = originalCovariates
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel accepts selected one-arm T-learner populations",
	code = {
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		population <- makeOutcomeModelPopulation()
		population <- population[population$treatment == 1L, ]
		testthat::local_mocked_bindings(
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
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
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		testthat::expect_s3_class(
			object = model$fit(
				data = plceData,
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
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		population <- makeOutcomeModelPopulation()
		explicitHyperParameters <- structure(
			list(search = "custom"),
			class = "hyperparameterSettings"
		)
		receivedHyperParameters <- NULL
		testthat::local_mocked_bindings(
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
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
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings(),
				hyperParameterSettings = explicitHyperParameters
			)
		)
		testthat::expect_s3_class(
			object = model$fit(
				data = plceData,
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
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		population <- makeOutcomeModelPopulation()
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		missingColumn <- population[, setdiff(names(population), "timeAtRisk")]
		testthat::expect_error(
			object = model$fit(
				data = plceData,
				population = missingColumn,
				outputDirectory = tempfile(pattern = "plp-outcome-model-")
			),
			regexp = "columns"
		)
		unmatchedRows <- population
		unmatchedRows$rowId[1] <- 99
		testthat::expect_error(
			object = model$fit(
				data = plceData,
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
				data = plceData,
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
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		trainingPopulation <- makeOutcomeModelPopulation()
		predictArguments <- NULL
		testthat::local_mocked_bindings(
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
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
				data.frame(rowId = c(3, 1), value = c(0.8, 0.2))
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		model$fit(
			data = plceData,
			population = trainingPopulation,
			outputDirectory = outputDirectory
		)
		predictionPopulation <- data.frame(rowId = c(1, 3))
		testthat::expect_identical(
			object = model$predict(
				data = plceData,
				population = predictionPopulation
			),
			expected = c(0.2, 0.8)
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
	desc = "PlpOutcomeModel projects private copies onto fitted references",
	code = {
		plceData <- makeOutcomeModelData(covariateIds = c(101, 102))
		withr::defer(expr = Andromeda::close(plceData))
		predictionData <- makeOutcomeModelData(covariateIds = c(101, 103))
		withr::defer(expr = Andromeda::close(predictionData))
		predictionCovariates <- PatientLevelCausalEffect:::collectTable(
			predictionData$covariates
		)
		extraRows <- predictionCovariates$covariateId == 103
		predictionCovariates$covariateValue[extraRows] <- c(5, 6, 7, 8)[
			predictionCovariates$rowId[extraRows]
		]
		predictionData[["covariates"]] <- predictionCovariates
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			predictionData$covariates
		)
		originalReference <- PatientLevelCausalEffect:::collectTable(
			predictionData$covariateRef
		)
		originalAnalysis <- PatientLevelCausalEffect:::collectTable(
			predictionData$analysisRef
		)
		projected <- list()
		testthat::local_mocked_bindings(
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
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
				projected$covariateRef <<- PatientLevelCausalEffect:::collectTable(
					plpData$covariateData$covariateRef
				)
				projected$covariates <<- PatientLevelCausalEffect:::collectTable(
					plpData$covariateData$covariates
				)
				projected$analysisRef <<- PatientLevelCausalEffect:::collectTable(
					plpData$covariateData$analysisRef
				)
				projected$timepoint <<- timepoint
				data.frame(rowId = rev(population$rowId), value = c(0.8, 0.2))
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		model$fit(
			data = plceData,
			population = makeOutcomeModelPopulation(),
			outputDirectory = outputDirectory
		)
		testthat::expect_identical(
			object = model$predict(
				data = predictionData,
				population = data.frame(rowId = c(4, 1))
			),
			expected = c(0.2, 0.8)
		)
		testthat::expect_identical(
			object = projected$covariateRef,
			expected = PatientLevelCausalEffect:::collectTable(plceData$covariateRef)
		)
		testthat::expect_identical(
			object = projected$analysisRef,
			expected = PatientLevelCausalEffect:::collectTable(plceData$analysisRef)
		)
		testthat::expect_identical(
			object = projected$covariates,
			expected = originalCovariates[originalCovariates$covariateId == 101, ]
		)
		testthat::expect_identical(object = projected$timepoint, expected = 14L)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(predictionData$covariates),
			expected = originalCovariates
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(predictionData$covariateRef),
			expected = originalReference
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(predictionData$analysisRef),
			expected = originalAnalysis
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel closes private copies after backend prediction errors",
	code = {
		plceData <- makeOutcomeModelData(covariateIds = c(101, 102))
		withr::defer(expr = Andromeda::close(plceData))
		predictionData <- makeOutcomeModelData(covariateIds = c(101, 103))
		withr::defer(expr = Andromeda::close(predictionData))
		projectedCopy <- NULL
		testthat::local_mocked_bindings(
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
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
				projectedCopy <<- plpData$covariateData
				rlang::abort("simulated backend prediction failure")
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		model$fit(
			data = plceData,
			population = makeOutcomeModelPopulation(),
			outputDirectory = outputDirectory
		)
		testthat::expect_error(
			object = model$predict(
				data = predictionData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "simulated backend prediction failure"
		)
		testthat::expect_false(object = is.null(projectedCopy))
		testthat::expect_false(object = DBI::dbIsValid(projectedCopy))
		testthat::expect_true(object = DBI::dbIsValid(plceData))
		testthat::expect_true(object = model$isFitted())
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel rejects invalid predictions and malformed inputs",
	code = {
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		trainingPopulation <- makeOutcomeModelPopulation()
		predictions <- data.frame(rowId = c(1, 3), value = c(0.2, 0.8))
		testthat::local_mocked_bindings(
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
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
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		testthat::expect_error(
			object = model$predict(
				data = plceData,
				population = data.frame(rowId = 1)
			),
			regexp = "Call fit"
		)
		model$fit(
			data = plceData,
			population = trainingPopulation,
			outputDirectory = outputDirectory
		)
		mismatchedData <- makeOutcomeModelData(covariateIds = c(101, 102))
		withr::defer(expr = Andromeda::close(mismatchedData))
		orphanCovariates <- PatientLevelCausalEffect:::collectTable(
			mismatchedData$covariates
		)
		orphanCovariates$covariateId[1] <- 999
		mismatchedData[["covariates"]] <- orphanCovariates
		testthat::expect_error(
			object = model$predict(
				data = mismatchedData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "covariateRef"
		)
		malformedData <- makeOutcomeModelData(covariateIds = c(101, 102))
		withr::defer(expr = Andromeda::close(malformedData))
		malformedReference <- PatientLevelCausalEffect:::collectTable(
			malformedData$covariateRef
		)
		malformedData[["covariateRef"]] <- rbind(
			malformedReference,
			malformedReference
		)
		testthat::expect_error(
			object = model$predict(
				data = malformedData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "covariateRef"
		)
		for (values in list(c(-0.2, 0.8), c(0.2, 1.2))) {
			predictions <- data.frame(rowId = c(1, 3), value = values)
			testthat::expect_error(
				object = model$predict(data = plceData, population = data.frame(rowId = c(1, 3))),
				regexp = "probabilit|\\[0, 1\\]"
			)
		}
		predictions <- data.frame(rowId = c(1, 3), value = c(0.2, Inf))
		testthat::expect_error(
			object = model$predict(
				data = plceData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "finite numeric"
		)
		predictions <- data.frame(rowId = c(1, 1), value = c(0.2, 0.8))
		testthat::expect_error(
			object = model$predict(
				data = plceData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "predictions\\$rowId"
		)
		predictions <- data.frame(rowId = 1, value = 0.2)
		testthat::expect_error(
			object = model$predict(
				data = plceData,
				population = data.frame(rowId = c(1, 3))
			),
			regexp = "one result"
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel preserves fitted state after a failed refit",
	code = {
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		population <- makeOutcomeModelPopulation()
		fitCount <- 0L
		testthat::local_mocked_bindings(
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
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
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		model$fit(
			data = plceData,
			population = population,
			outputDirectory = firstDirectory
		)
		testthat::expect_error(
			object = model$fit(
				data = plceData,
				population = population,
				outputDirectory = secondDirectory
			),
			regexp = "PLP fitting failed"
		)
		testthat::expect_true(object = model$isFitted())
		testthat::expect_identical(
			object = model$predict(
				data = plceData,
				population = data.frame(rowId = c(1, 3))
			),
			expected = c(0.1, 0.1)
		)
		model$fit(
			data = plceData,
			population = population,
			outputDirectory = thirdDirectory
		)
		testthat::expect_identical(
			object = model$predict(
				data = plceData,
				population = data.frame(rowId = c(1, 3))
			),
			expected = c(0.3, 0.3)
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel logs fitting and prediction lifecycle events",
	code = {
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		population <- makeOutcomeModelPopulation()
		events <- character()
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "PatientLevelCausalEffect"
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
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-outcome-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		model$fit(
			data = plceData,
			population = population,
			outputDirectory = outputDirectory
		)
		model$predict(
			data = plceData,
			population = data.frame(rowId = c(1, 3))
		)
		testthat::expect_error(
			object = model$fit(
				data = plceData,
				population = population[, setdiff(names(population), "timeAtRisk")],
				outputDirectory = outputDirectory
			),
			regexp = "columns"
		)
		unfittedModel <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		testthat::expect_error(
			object = unfittedModel$predict(
				data = plceData,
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
	desc = "PlpOutcomeModel preserves real PLP Cyclops logistic probabilities and row order",
	code = {
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		covariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		covariateValues <- c(-2, -1, 1, 2)
		selectedCovariate <- covariates$covariateId == 101
		covariates$covariateValue[selectedCovariate] <-
			covariateValues[covariates$rowId[selectedCovariate]]
		plceData[["covariates"]] <- covariates
		population <- makeOutcomeModelPopulation()
		modelSettings <- makeOutcomeModelSettings()
		modelSettings$settings$cyclopsModelType <- "logistic"
		modelSettings$settings$predict <- PatientLevelPrediction:::predictCyclops
		fittedModel <- structure(
			.Data = list(
				modelDesign = list(modelSettings = modelSettings),
				model = list(
					coefficients = data.frame(covariateIds = c(101, 102), betas = c(0.8, -0.4)),
					modelType = "logistic"
				),
				preprocessing = list()
			),
			class = "plpModel",
			modelType = "binary"
		)
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeMockTrainData(plpData = plpData, population = population))
			},
			fitPlp = function(...) fittedModel,
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
			.package = "PatientLevelPrediction"
		)
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(modelSettings = modelSettings)
		)
		outputDirectory <- tempfile(pattern = "plp-logistic-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		model$fit(data = plceData, population = population, outputDirectory = outputDirectory)
		predictionPopulation <- data.frame(rowId = c(4, 3, 2, 1))
		testthat::expect_equal(
			object = model$predict(data = plceData, population = predictionPopulation),
			expected = stats::plogis(q = 0.8 * rev(covariateValues) - 0.4)
		)
		changedData <- makeOutcomeModelData(covariateIds = c(101, 103))
		withr::defer(expr = Andromeda::close(changedData))
		changedCovariates <- PatientLevelCausalEffect:::collectTable(
			changedData$covariates
		)
		sharedRows <- changedCovariates$covariateId == 101
		changedCovariates$covariateValue[sharedRows] <-
			covariateValues[changedCovariates$rowId[sharedRows]]
		extraRows <- changedCovariates$covariateId == 103
		changedCovariates$covariateValue[extraRows] <-
			c(5, 6, 7, 8)[changedCovariates$rowId[extraRows]]
		changedData[["covariates"]] <- changedCovariates
		changedReference <- PatientLevelCausalEffect:::collectTable(
			changedData$covariateRef
		)
		testthat::expect_equal(
			object = model$predict(data = changedData, population = predictionPopulation),
			expected = stats::plogis(q = 0.8 * rev(covariateValues))
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$covariates),
			expected = covariates
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(changedData$covariates),
			expected = changedCovariates
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(changedData$covariateRef),
			expected = changedReference
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel preserves all fitted state when saving fails",
	code = {
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		changedData <- makeOutcomeModelData(covariateIds = c(101, 999))
		withr::defer(expr = Andromeda::close(changedData))
		changedData@studySettings$riskWindowEnd <- 20L
		population <- makeOutcomeModelPopulation()
		failSave <- TRUE
		fitCount <- 0L
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeMockTrainData(plpData = plpData, population = population))
			},
			fitPlp = function(...) {
				fitCount <<- fitCount + 1L
				structure(list(id = fitCount), class = "plpModel")
			},
			savePlpModel = function(plpModel, dirPath) {
				if (failSave) {
					rlang::abort("PLP saving failed")
				}
			},
			predictPlp = function(plpModel, plpData, population, timepoint) {
				testthat::expect_identical(object = timepoint, expected = 14L)
				data.frame(rowId = population$rowId, value = plpModel$id / 10)
			},
			.package = "PatientLevelPrediction"
		)
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		directories <- vapply(seq_len(3), function(index) tempfile(pattern = "plp-save-"), "")
		withr::defer(expr = unlink(directories, recursive = TRUE))
		testthat::expect_error(
			object = model$fit(data = plceData, population = population, outputDirectory = directories[1]),
			regexp = "PLP saving failed"
		)
		testthat::expect_false(object = model$isFitted())
		failSave <- FALSE
		model$fit(data = plceData, population = population, outputDirectory = directories[2])
		failSave <- TRUE
		testthat::expect_error(
			object = model$fit(data = changedData, population = population, outputDirectory = directories[3]),
			regexp = "PLP saving failed"
		)
		testthat::expect_true(object = model$isFitted())
		testthat::expect_identical(
			object = model$predict(data = plceData, population = data.frame(rowId = c(1, 3))),
			expected = c(0.2, 0.2)
		)
		testthat::expect_identical(
			object = model$predict(data = changedData, population = data.frame(rowId = c(1, 3))),
			expected = c(0.2, 0.2)
		)
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel keeps logging failures out of PLP operations",
	code = {
		plceData <- makeOutcomeModelData()
		withr::defer(expr = Andromeda::close(plceData))
		population <- makeOutcomeModelPopulation()
		testthat::local_mocked_bindings(
			logPlceEvent = function(...) rlang::abort("logger failed"),
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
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
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = makeOutcomeModelSettings()
			)
		)
		testthat::expect_s3_class(
			object = model$fit(
				data = plceData,
				population = population,
				outputDirectory = outputDirectory
			),
			class = "plpModel"
		)
	}
)

makeRidgeModelSettings <- function(seed = 1L) {
	settings <- PatientLevelPrediction::setRidgeRegression()
	settings$settings$seed <- as.integer(seed)
	settings
}

makePlpRidgeIntegrationData <- function(rowCount = 240L) {
	rowIds <- as.numeric(seq_len(rowCount))
	treatment <- rep(x = c(0L, 1L), length.out = rowCount)
	x1 <- rep(x = c(-1.5, -0.5, 0.5, 1.5), length.out = rowCount)
	x2 <- rep(x = c(0.8, -0.8, 0.3, -0.3), length.out = rowCount)
	uniform <- (rowIds * 0.6180339887498949) %% 1
	labels <- as.integer(uniform < stats::plogis(0.6 * x1 + 0.8 * treatment))
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L, aggregated = FALSE, temporal = FALSE
	)
	covariateData[["covariates"]] <- data.frame(
		rowId = rep(x = rowIds, times = 2L),
		covariateId = rep(x = c(101, 102), each = rowCount),
		covariateValue = c(x1, x2)
	)
	covariateData[["covariateRef"]] <- data.frame(
		covariateId = c(101, 102),
		covariateName = c("Feature 101", "Feature 102"),
		analysisId = c(1, 1),
		conceptId = c(0, 0),
		stringsAsFactors = FALSE
	)
	covariateData[["analysisRef"]] <- data.frame(
		analysisId = 1, analysisName = "Baseline", domainId = "Measurement",
		startDay = -30, endDay = -1, isBinary = "N", missingMeansZero = "Y",
		stringsAsFactors = FALSE
	)
	population <- data.frame(
		rowId = rowIds,
		subjectId = rowIds + 1000,
		treatment = treatment,
		cohortDefinitionId = ifelse(test = treatment == 1L, yes = 10, no = 20),
		indexDate = as.Date(rep(x = "2020-01-01", times = rowCount)),
		cohortEndDate = as.Date(rep(x = "2020-02-01", times = rowCount)),
		observationPeriodStartDate = as.Date(rep(x = "2019-01-01", times = rowCount)),
		observationPeriodEndDate = as.Date(rep(x = "2020-03-01", times = rowCount)),
		followUpEndDate = as.Date(rep(x = "2020-02-01", times = rowCount))
	)
	outcomes <- data.frame(
		rowId = rowIds[labels == 1L],
		outcomeId = 30,
		outcomeDate = as.Date("2020-01-06"),
		daysToEvent = 5L
	)
	PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData,
		population = population,
		outcomes = outcomes,
		studySettings = createPlceStudySettings(
			targetId = 10L, comparatorId = 20L, outcomeIds = 30L, riskWindowEnd = 14L
		)
	)
}

testthat::test_that(
	desc = "preparePlpTreatmentSettings appends treatment to a fit-local Ridge copy",
	code = {
		exclusions <- list(
			c(0), c(2, 5), c("0", "2"), NULL, numeric(0), character(0), 0L
		)
		for (exclude in exclusions) {
			settings <- makeRidgeModelSettings()
			settings$param$priorParams$exclude <- exclude
			original <- unserialize(serialize(settings, connection = NULL))
			prepared <- PatientLevelCausalEffect:::preparePlpTreatmentSettings(
				modelSettings = settings,
				treatmentCovariateId = 999
			)
			expectedExclude <- if (is.character(exclude)) {
				c(exclude, "999")
			} else {
				c(if (is.null(exclude)) numeric() else as.numeric(exclude), 999)
			}
			testthat::expect_identical(
				object = prepared$param$priorParams$exclude,
				expected = expectedExclude
			)
			testthat::expect_identical(
				object = anyDuplicated(prepared$param$priorParams$exclude),
				expected = 0L
			)
			testthat::expect_identical(object = class(prepared), expected = class(settings))
			testthat::expect_identical(
				object = attributes(prepared), expected = attributes(settings)
			)
			testthat::expect_identical(object = settings, expected = original)
		}
		for (exclude in list(c(0, 999), c("0", "999"))) {
			settings <- makeRidgeModelSettings()
			settings$param$priorParams$exclude <- exclude
			original <- unserialize(serialize(settings, connection = NULL))
			testthat::expect_identical(
				object = PatientLevelCausalEffect:::preparePlpTreatmentSettings(
					modelSettings = settings,
					treatmentCovariateId = 999
				),
				expected = original
			)
		}
		settings <- makeRidgeModelSettings()
		settings$param$priorParams$exclude <- list("invalid")
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::preparePlpTreatmentSettings(
				modelSettings = settings,
				treatmentCovariateId = NULL
			),
			expected = settings
		)
		lassoSettings <- PatientLevelPrediction::setLassoLogisticRegression()
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::preparePlpTreatmentSettings(
				modelSettings = lassoSettings,
				treatmentCovariateId = 999
			),
			expected = lassoSettings
		)
		opaqueSettings <- structure(.Data = list(), class = "modelSettings")
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::preparePlpTreatmentSettings(
				modelSettings = opaqueSettings,
				treatmentCovariateId = 999
			),
			expected = opaqueSettings
		)
	}
)

testthat::test_that(
	desc = "preparePlpTreatmentSettings rejects malformed Ridge settings and selections",
	code = {
		malformedSettings <- list(
			local({
				settings <- makeRidgeModelSettings()
				settings$fitFunction <- "fitClassifier"
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param$priorParams$priorType <- "laplace"
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param <- list()
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param$priorParams <- "invalid"
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param$priorParams$exclude <- list(0)
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param$priorParams$exclude <- NA_real_
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param$priorParams$exclude <- c(0, NA_real_)
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param$priorParams$exclude <- factor(0)
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param$priorParams$exclude <- matrix(0)
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param$priorParams$exclude <- TRUE
				settings
			}),
			local({
				settings <- makeRidgeModelSettings()
				settings$param$priorParams$exclude <- data.frame(0)
				settings
			})
		)
		for (settings in malformedSettings) {
			testthat::expect_error(
				object = PatientLevelCausalEffect:::preparePlpTreatmentSettings(
					modelSettings = settings,
					treatmentCovariateId = 999
				),
				regexp = "Unsupported PLP Ridge settings for treatment exemption"
			)
		}
		validIncludes <- list(c(999, 101), "999", numeric(0), character(0), NULL)
		for (includeCovariateIds in validIncludes) {
			settings <- makeRidgeModelSettings()
			settings$param$includeCovariateIds <- includeCovariateIds
			prepared <- PatientLevelCausalEffect:::preparePlpTreatmentSettings(
				modelSettings = settings,
				treatmentCovariateId = 999
			)
			testthat::expect_identical(
				object = prepared$param$includeCovariateIds,
				expected = includeCovariateIds
			)
			testthat::expect_identical(
				object = prepared$param$priorParams$exclude,
				expected = c(0, 999)
			)
		}
		invalidIncludes <- list(
			c(101, 102), "101", list(999), matrix(999), NA_real_,
			factor("999"), TRUE
		)
		for (includeCovariateIds in invalidIncludes) {
			settings <- makeRidgeModelSettings()
			settings$param$includeCovariateIds <- includeCovariateIds
			testthat::expect_error(
				object = PatientLevelCausalEffect:::preparePlpTreatmentSettings(
					modelSettings = settings,
					treatmentCovariateId = 999
				),
				regexp = "PLP Ridge includeCovariateIds must include the treatment covariate"
			)
		}
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel forwards fit-local Ridge treatment exclusions",
	code = {
		plceData <- makeOutcomeModelData(covariateIds = c(101, 999))
		withr::defer(expr = Andromeda::close(plceData))
		population <- makeOutcomeModelPopulation()
		ridgeSettings <- makeRidgeModelSettings()
		originalRidge <- unserialize(serialize(ridgeSettings, connection = NULL))
		receivedModelSettings <- NULL
		fittedModel <- structure(list(), class = "plpModel")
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
				receivedModelSettings <<- modelSettings
				fittedModel
			},
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "plp-ridge-exemption-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

		defaultModel <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = ridgeSettings
			)
		)
		defaultModel$fit(
			data = plceData, population = population, outputDirectory = outputDirectory
		)
		testthat::expect_identical(
			object = receivedModelSettings$param$priorParams$exclude,
			expected = 0
		)

		secondDirectory <- tempfile(pattern = "plp-ridge-exemption-")
		withr::defer(expr = unlink(secondDirectory, recursive = TRUE))
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = ridgeSettings
			),
			treatmentCovariateId = 999
		)
		model$fit(
			data = plceData, population = population, outputDirectory = secondDirectory
		)
		expectedSettings <- originalRidge
		expectedSettings$param$priorParams$exclude <- c(0, 999)
		testthat::expect_identical(
			object = receivedModelSettings, expected = expectedSettings
		)
		testthat::expect_identical(
			object = model$getSettings()$modelSettings, expected = originalRidge
		)
		testthat::expect_identical(
			object = ridgeSettings, expected = originalRidge
		)

		for (settings in list(
			PatientLevelPrediction::setLassoLogisticRegression(),
			makeOutcomeModelSettings()
		)) {
			receivedModelSettings <- NULL
			thirdDirectory <- tempfile(pattern = "plp-nonridge-")
			withr::defer(expr = unlink(thirdDirectory, recursive = TRUE))
			nonRidgeModel <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
				outcomeModelSettings = createPlpOutcomeModelSettings(
					modelSettings = settings
				),
				treatmentCovariateId = 999
			)
			nonRidgeModel$fit(
				data = plceData,
				population = population,
				outputDirectory = thirdDirectory
			)
			testthat::expect_identical(
				object = receivedModelSettings, expected = settings
			)
		}

		missingFixture <- makeOutcomeModelData(covariateIds = c(101, 102))
		withr::defer(expr = Andromeda::close(missingFixture))
		called <- FALSE
		testthat::local_mocked_bindings(
			fitPlp = function(...) {
				called <<- TRUE
				fittedModel
			},
			.package = "PatientLevelPrediction"
		)
		missingModel <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = ridgeSettings
			),
			treatmentCovariateId = 999
		)
		fourthDirectory <- tempfile(pattern = "plp-missing-treatment-")
		withr::defer(expr = unlink(fourthDirectory, recursive = TRUE))
		testthat::expect_error(
			object = missingModel$fit(
				data = missingFixture,
				population = population,
				outputDirectory = fourthDirectory
			),
			regexp = "treatmentCovariateId must identify exactly one fitted feature"
		)
		testthat::expect_false(object = called)
		testthat::expect_false(object = missingModel$isFitted())
	}
)

testthat::test_that(
	desc = "PlpOutcomeModel real Ridge fit records the treatment exclusion",
	code = {
		plceData <- makePlpRidgeIntegrationData()
		withr::defer(expr = Andromeda::close(plceData))
		preparedData <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = plceData)
		withr::defer(expr = Andromeda::close(preparedData))
		population <- PatientLevelCausalEffect:::deriveTrainingPopulation(
			data = preparedData,
			outcomeId = 30L
		)
		ridgeSettings <- makeRidgeModelSettings(seed = 1L)
		originalRidge <- unserialize(serialize(ridgeSettings, connection = NULL))
		model <- PatientLevelCausalEffect:::PlpOutcomeModel$new(
			outcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = ridgeSettings
			),
			treatmentCovariateId = 999
		)
		outputDirectory <- tempfile(pattern = "plp-ridge-integration-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		fittedModel <- model$fit(
			data = preparedData,
			population = population,
			outputDirectory = outputDirectory
		)
		testthat::expect_s3_class(object = fittedModel, class = "plpModel")
		testthat::expect_true(object = model$isFitted())
		testthat::expect_identical(
			object = as.numeric(
				fittedModel$modelDesign$modelSettings$param$priorParams$exclude
			),
			expected = c(0, 999)
		)
		testthat::expect_true(object = "999" %in%
			as.character(fittedModel$model$coefficients$covariateIds))
		testthat::expect_identical(
			object = model$getSettings()$modelSettings,
			expected = originalRidge
		)
		savedDesign <- ParallelLogger::loadSettingsFromJson(
			fileName = file.path(outputDirectory, "model", "modelDesign.json")
		)
		testthat::expect_identical(
			object = as.numeric(savedDesign$modelSettings$param$priorParams$exclude),
			expected = c(0, 999)
		)
		predictions <- model$predict(
			data = preparedData,
			population = data.frame(rowId = c(1, 2, 3, 4))
		)
		testthat::expect_true(object = all(is.finite(predictions)))
		testthat::expect_true(object = all(predictions >= 0 & predictions <= 1))
	}
)
