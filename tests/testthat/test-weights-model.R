makeWeightsModelFixture <- function() {
	rowIds <- as.numeric(seq_len(24L))
	treatment <- rep(x = c(0L, 1L), times = 12L)
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateData$covariates <- data.frame(
		rowId = rep(x = rowIds, times = 2L),
		covariateId = rep(x = c(101, 102), each = length(rowIds)),
		covariateValue = c(
			seq(from = -2, to = 2, length.out = length(rowIds)),
			cos(rowIds)
		)
	)
	covariateData$covariateRef <- data.frame(
		covariateId = c(101, 102),
		covariateName = c("Feature 101", "Feature 102"),
		analysisId = c(1L, 1L),
		conceptId = c(0, 0)
	)
	covariateData$analysisRef <- data.frame(
		analysisId = 1L,
		analysisName = "Baseline",
		domainId = "Measurement",
		startDay = -30L,
		endDay = -1L,
		isBinary = "N",
		missingMeansZero = "Y"
	)
	population <- data.frame(
		rowId = rowIds,
		subjectId = rowIds + 1000,
		treatment = treatment,
		cohortDefinitionId = ifelse(
			test = treatment == 1L,
			yes = 10,
			no = 20
		),
		indexDate = as.Date(rep(x = "2020-01-01", times = length(rowIds))),
		cohortEndDate = as.Date(rep(x = "2020-01-20", times = length(rowIds))),
		observationPeriodStartDate = as.Date(rep(x = "2019-01-01", times = length(rowIds))),
		observationPeriodEndDate = as.Date(rep(x = "2020-01-31", times = length(rowIds))),
		followUpEndDate = as.Date(rep(x = "2020-01-20", times = length(rowIds)))
	)
	clinicalOutcome <- as.integer(rowIds %% 3L == 0L)
	outcomes <- data.frame(
		rowId = rowIds[clinicalOutcome == 1L],
		outcomeId = rep.int(30L, times = sum(clinicalOutcome)),
		outcomeDate = as.Date(rep(
			x = "2020-01-06",
			times = sum(clinicalOutcome)
		)),
		daysToEvent = rep.int(5L, times = sum(clinicalOutcome))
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
	populationOrder <- rev(seq_along(rowIds))
	trainingOutcome <- as.integer(rowIds %% 4L == 0L)
	trainingPopulation <- data.frame(
		rowId = rowIds[populationOrder],
		treatment = treatment[populationOrder],
		outcomeCount = trainingOutcome[populationOrder],
		timeAtRisk = rep.int(14L, times = length(rowIds)),
		daysToEvent = ifelse(
			test = trainingOutcome[populationOrder] == 1L,
			yes = 5L,
			no = NA_integer_
		),
		survivalTime = ifelse(
			test = trainingOutcome[populationOrder] == 1L,
			yes = 5L,
			no = 14L
		),
		pseudoOutcome = seq(from = -1, to = 1, length.out = length(rowIds)),
		stringsAsFactors = FALSE
	)
	list(data = data, population = trainingPopulation)
}

makeWeightsModelSettings <- function() {
	PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.01)
}

makeWeightsModelPlpSettings <- function() {
	PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(
			.Data = list(
				param = list(),
				settings = list(modelType = "binary")
			),
			class = "modelSettings"
		)
	)
}

testthat::test_that(
	desc = "fitWeightsModel builds synthetic treatment labels without input mutation",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		originalPopulation <- fixture$population
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			fixture$data$covariates
		)
		originalReference <- PatientLevelCausalEffect:::collectTable(
			fixture$data$covariateRef
		)
		calls <- new.env(parent = emptyenv())
		calls$fitCount <- 0L
		calls$predictCount <- 0L
		predictions <- rep(x = c(0, 1, 0.25, 0.75), length.out = nrow(fixture$population))
		rawModel <- structure(list(name = "weights"), class = "glmnet")
		adapter <- list(
			fit = function(data, population, outputDirectory) {
				calls$fitCount <- calls$fitCount + 1L
				calls$fit <- list(
					data = data,
					population = population,
					outputDirectory = outputDirectory
				)
				rawModel
			},
			predict = function(data, population) {
				calls$predictCount <- calls$predictCount + 1L
				calls$predict <- list(data = data, population = population)
				predictions
			},
			isFitted = function() TRUE
		)
		class(adapter) <- "GlmnetOutcomeModel"
		events <- character()
		testthat::local_mocked_bindings(
			createOutcomeModel = function(outcomeModelSettings) {
				calls$settings <- outcomeModelSettings
				adapter
			},
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "PatientLevelCausalEffect"
		)
		outputDirectory <- tempfile(pattern = "weights-model-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

		result <- PatientLevelCausalEffect:::fitWeightsModel(
			data = fixture$data,
			settings = makeWeightsModelSettings(),
			population = fixture$population,
			outputDirectory = outputDirectory
		)

		expectedSyntheticPopulation <- data.frame(
			rowId = fixture$population$rowId,
			treatment = fixture$population$treatment,
			outcomeCount = fixture$population$treatment,
			timeAtRisk = rep.int(1L, times = nrow(fixture$population)),
			daysToEvent = ifelse(
				test = fixture$population$treatment == 1L,
				yes = 1L,
				no = NA_integer_
			),
			survivalTime = rep.int(1L, times = nrow(fixture$population)),
			stringsAsFactors = FALSE
		)
		expectedScores <- data.frame(
			rowId = fixture$population$rowId,
			treatment = fixture$population$treatment,
			propensityScore = predictions,
			stringsAsFactors = FALSE
		)
		testthat::expect_identical(object = calls$fitCount, expected = 1L)
		testthat::expect_identical(object = calls$predictCount, expected = 1L)
		testthat::expect_identical(object = calls$fit$data, expected = fixture$data)
		testthat::expect_identical(
			object = calls$fit$population,
			expected = expectedSyntheticPopulation
		)
		testthat::expect_identical(
			object = calls$predict$population,
			expected = fixture$population[, "rowId", drop = FALSE]
		)
		testthat::expect_true(object = dir.exists(outputDirectory))
		testthat::expect_identical(object = names(result), expected = c(
			"weightsModel",
			"fittedModel",
			"propensityScores"
		))
		testthat::expect_identical(object = result$weightsModel, expected = adapter)
		testthat::expect_identical(object = result$fittedModel, expected = rawModel)
		testthat::expect_identical(object = result$propensityScores, expected = expectedScores)
		testthat::expect_true(object = result$weightsModel$isFitted())
		testthat::expect_identical(object = fixture$population, expected = originalPopulation)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates),
			expected = originalCovariates
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(fixture$data$covariateRef),
			expected = originalReference
		)
		testthat::expect_silent(
			PatientLevelCausalEffect:::collectTable(fixture$data$covariates)
		)
		testthat::expect_identical(object = events, expected = character())
	}
)

testthat::test_that(
	desc = "fitWeightsModel fits a binary PLP weights model through its adapter",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		calls <- new.env(parent = emptyenv())
		calls$splitCount <- 0L
		calls$fitCount <- 0L
		calls$predictCount <- 0L
		calls$saveCount <- 0L
		rawModel <- structure(list(name = "weights"), class = "plpModel")
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				calls$splitCount <- calls$splitCount + 1L
				calls$population <- population
				list(Train = list(covariateData = plpData$covariateData))
			},
			createHyperparameterSettings = function() {
				structure(list(), class = "hyperparameterSettings")
			},
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				calls$fitCount <- calls$fitCount + 1L
				rawModel
			},
			savePlpModel = function(plpModel, dirPath) {
				calls$saveCount <- calls$saveCount + 1L
				invisible(NULL)
			},
			predictPlp = function(plpModel, plpData, population, timepoint) {
				calls$predictCount <- calls$predictCount + 1L
				data.frame(
					rowId = rev(population$rowId),
					value = rev(population$rowId) / 100
				)
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "weights-model-plp-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

		result <- PatientLevelCausalEffect:::fitWeightsModel(
			data = fixture$data,
			settings = makeWeightsModelPlpSettings(),
			population = fixture$population,
			outputDirectory = outputDirectory
		)

		expectedSyntheticPopulation <- data.frame(
			rowId = fixture$population$rowId,
			treatment = fixture$population$treatment,
			outcomeCount = as.numeric(fixture$population$treatment),
			timeAtRisk = rep.int(1L, times = nrow(fixture$population)),
			daysToEvent = ifelse(
				test = fixture$population$treatment == 1L,
				yes = 1L,
				no = NA_integer_
			),
			survivalTime = rep.int(1L, times = nrow(fixture$population)),
			stringsAsFactors = FALSE
		)
		testthat::expect_identical(object = calls$splitCount, expected = 1L)
		testthat::expect_identical(object = calls$fitCount, expected = 1L)
		testthat::expect_identical(object = calls$saveCount, expected = 1L)
		testthat::expect_identical(object = calls$predictCount, expected = 1L)
		testthat::expect_identical(
			object = calls$population[names(expectedSyntheticPopulation)],
			expected = expectedSyntheticPopulation
		)
		testthat::expect_s3_class(object = result$weightsModel, class = "PlpOutcomeModel")
		testthat::expect_true(object = result$weightsModel$isFitted())
		testthat::expect_identical(object = result$fittedModel, expected = rawModel)
		testthat::expect_identical(
			object = result$propensityScores$rowId,
			expected = fixture$population$rowId
		)
		testthat::expect_equal(
			object = result$propensityScores$propensityScore,
			expected = fixture$population$rowId / 100
		)
	}
)

testthat::test_that(
	desc = "fitWeightsModel fits and persists a binary glmnet weights model",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		outputDirectory <- tempfile(pattern = "weights-model-glmnet-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

		result <- PatientLevelCausalEffect:::fitWeightsModel(
			data = fixture$data,
			settings = makeWeightsModelSettings(),
			population = fixture$population,
			outputDirectory = outputDirectory
		)

		artifact <- readRDS(file = file.path(outputDirectory, "model.rds"))
		predictions <- result$weightsModel$predict(
			data = fixture$data,
			population = fixture$population[, "rowId", drop = FALSE]
		)
		testthat::expect_s3_class(object = result$weightsModel, class = "GlmnetOutcomeModel")
		testthat::expect_true(object = result$weightsModel$isFitted())
		testthat::expect_s3_class(object = result$fittedModel, class = "glmnet")
		testthat::expect_identical(object = result$fittedModel, expected = artifact$model)
		testthat::expect_identical(
			object = result$propensityScores$propensityScore,
			expected = predictions
		)
		testthat::expect_true(object = all(
			result$propensityScores$propensityScore >= 0 &
				result$propensityScores$propensityScore <= 1
		))
	}
)

testthat::test_that(
	desc = "fitWeightsModel validates settings, populations, and treatment leakage",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- makeWeightsModelSettings()
		invalidPopulations <- list(
			missingColumn = fixture$population[, setdiff(
				names(fixture$population),
				"timeAtRisk"
			)],
			oneTreatmentArm = transform(
				`_data` = fixture$population,
				treatment = rep.int(0L, times = nrow(fixture$population))
			),
			duplicateRowId = transform(
				`_data` = fixture$population,
				rowId = replace(rowId, list = 2L, values = rowId[1L])
			),
			unmatchedRowId = transform(
				`_data` = fixture$population,
				rowId = replace(rowId, list = 1L, values = 999)
			),
			invalidTreatment = transform(
				`_data` = fixture$population,
				treatment = replace(treatment, list = 1L, values = 2L)
			)
		)
		for (invalidPopulation in invalidPopulations) {
			outputDirectory <- tempfile(pattern = "weights-model-invalid-population-")
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitWeightsModel(
					data = fixture$data,
					settings = settings,
					population = invalidPopulation,
					outputDirectory = outputDirectory
				)
			)
			testthat::expect_false(object = dir.exists(outputDirectory))
		}
		for (invalidSettings in list(
			PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
				outcomeType = "continuous",
				lambda = 0.01
			),
			PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
				lambda = 0.01
			)
		)) {
			outputDirectory <- tempfile(pattern = "weights-model-invalid-settings-")
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitWeightsModel(
					data = fixture$data,
					settings = invalidSettings,
					population = fixture$population,
					outputDirectory = outputDirectory
				),
				regexp = "binary|OutcomeModelSettings"
			)
			testthat::expect_false(object = dir.exists(outputDirectory))
		}
		leakageCases <- list(
			covariates = function(data) {
				covariates <- PatientLevelCausalEffect:::collectTable(data$covariates)
				covariates$covariateId[1L] <- 999
				data$covariates <- covariates
				data
			},
			covariateId = function(data) {
				covariateRef <- PatientLevelCausalEffect:::collectTable(data$covariateRef)
				covariateRef$covariateId[1L] <- 999
				data$covariateRef <- covariateRef
				data
			},
			covariateAnalysisId = function(data) {
				covariateRef <- PatientLevelCausalEffect:::collectTable(data$covariateRef)
				covariateRef$analysisId[1L] <- 999
				data$covariateRef <- covariateRef
				data
			},
			analysisId = function(data) {
				analysisRef <- PatientLevelCausalEffect:::collectTable(data$analysisRef)
				analysisRef$analysisId[1L] <- 999
				data$analysisRef <- analysisRef
				data
			},
			covariateName = function(data) {
				covariateRef <- PatientLevelCausalEffect:::collectTable(data$covariateRef)
				covariateRef$covariateName[1L] <- "Treatment"
				data$covariateRef <- covariateRef
				data
			},
			analysisName = function(data) {
				analysisRef <- PatientLevelCausalEffect:::collectTable(data$analysisRef)
				analysisRef$analysisName[1L] <- "Treatment"
				data$analysisRef <- analysisRef
				data
			}
		)
		for (leakageCase in leakageCases) {
			leakageFixture <- makeWeightsModelFixture()
			withr::defer(expr = Andromeda::close(leakageFixture$data))
			leakageData <- leakageCase(leakageFixture$data)
			outputDirectory <- tempfile(pattern = "weights-model-treatment-leakage-")
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitWeightsModel(
					data = leakageData,
					settings = settings,
					population = leakageFixture$population,
					outputDirectory = outputDirectory
				),
				regexp = "Treatment covariate metadata or identifiers already exist"
			)
			testthat::expect_false(object = dir.exists(outputDirectory))
		}
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitWeightsModel(
				data = list(),
				settings = settings,
				population = fixture$population,
				outputDirectory = tempfile(pattern = "weights-model-invalid-data-")
			),
			regexp = "PlceData"
		)
	}
)

testthat::test_that(
	desc = "fitWeightsModel validates output directories before constructing adapters",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		calls <- new.env(parent = emptyenv())
		calls$factoryCount <- 0L
		calls$fitCount <- 0L
		adapter <- list(
			fit = function(data, population, outputDirectory) {
				calls$fitCount <- calls$fitCount + 1L
				structure(list(), class = "glmnet")
			},
			predict = function(data, population) rep.int(0.5, times = nrow(population))
		)
		class(adapter) <- "GlmnetOutcomeModel"
		testthat::local_mocked_bindings(
			createOutcomeModel = function(outcomeModelSettings) {
				calls$factoryCount <- calls$factoryCount + 1L
				adapter
			},
			.package = "PatientLevelCausalEffect"
		)
		emptyDirectory <- tempfile(pattern = "weights-model-empty-")
		dir.create(emptyDirectory)
		withr::defer(expr = unlink(emptyDirectory, recursive = TRUE))
		testthat::expect_silent(PatientLevelCausalEffect:::fitWeightsModel(
			data = fixture$data,
			settings = makeWeightsModelSettings(),
			population = fixture$population,
			outputDirectory = emptyDirectory
		))
		testthat::expect_identical(object = calls$factoryCount, expected = 1L)
		testthat::expect_identical(object = calls$fitCount, expected = 1L)

		populatedDirectory <- tempfile(pattern = "weights-model-populated-")
		dir.create(populatedDirectory)
		file.create(file.path(populatedDirectory, "existing.txt"))
		withr::defer(expr = unlink(populatedDirectory, recursive = TRUE))
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitWeightsModel(
				data = fixture$data,
				settings = makeWeightsModelSettings(),
				population = fixture$population,
				outputDirectory = populatedDirectory
			),
			regexp = "empty"
		)
		testthat::expect_true(
			object = file.exists(file.path(populatedDirectory, "existing.txt"))
		)
		testthat::expect_identical(object = calls$factoryCount, expected = 1L)
		testthat::expect_identical(object = calls$fitCount, expected = 1L)

		filePath <- tempfile(pattern = "weights-model-file-")
		file.create(filePath)
		withr::defer(expr = unlink(filePath))
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitWeightsModel(
				data = fixture$data,
				settings = makeWeightsModelSettings(),
				population = fixture$population,
				outputDirectory = filePath
			),
			regexp = "directory"
		)
		testthat::expect_identical(object = calls$factoryCount, expected = 1L)
		testthat::expect_identical(object = calls$fitCount, expected = 1L)
	}
)

testthat::test_that(
	desc = "fitWeightsModel rejects invalid propensity scores without input mutation",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		originalPopulation <- fixture$population
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			fixture$data$covariates
		)
		invalidPredictions <- list(
			"not numeric",
			matrix(data = rep.int(0.5, times = nrow(fixture$population)), ncol = 1L),
			rep.int(0.5, times = nrow(fixture$population) - 1L),
			replace(
				rep.int(0.5, times = nrow(fixture$population)),
				list = 1L,
				values = NA_real_
			),
			replace(
				rep.int(0.5, times = nrow(fixture$population)),
				list = 1L,
				values = Inf
			),
			replace(
				rep.int(0.5, times = nrow(fixture$population)),
				list = 1L,
				values = -0.1
			),
			replace(
				rep.int(0.5, times = nrow(fixture$population)),
				list = 1L,
				values = 1.1
			)
		)
		prediction <- NULL
		adapter <- list(
			fit = function(data, population, outputDirectory) {
				structure(list(), class = "glmnet")
			},
			predict = function(data, population) prediction
		)
		class(adapter) <- "GlmnetOutcomeModel"
		testthat::local_mocked_bindings(
			createOutcomeModel = function(outcomeModelSettings) adapter,
			.package = "PatientLevelCausalEffect"
		)
		for (prediction in invalidPredictions) {
			outputDirectory <- tempfile(pattern = "weights-model-invalid-predictions-")
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitWeightsModel(
					data = fixture$data,
					settings = makeWeightsModelSettings(),
					population = fixture$population,
					outputDirectory = outputDirectory
				),
				regexp = "predictions|probabilities"
			)
			testthat::expect_true(object = dir.exists(outputDirectory))
			unlink(outputDirectory, recursive = TRUE)
		}
		testthat::expect_identical(object = fixture$population, expected = originalPopulation)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates),
			expected = originalCovariates
		)
		testthat::expect_silent(
			PatientLevelCausalEffect:::collectTable(fixture$data$covariates)
		)
	}
)

testthat::test_that(
	desc = "fitWeightsModel propagates adapter fitting and prediction failures",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		originalPopulation <- fixture$population
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			fixture$data$covariates
		)
		fitFailure <- structure(
			.Data = list(message = "weights fitting failed", call = NULL),
			class = c("weightsModelTestError", "error", "condition")
		)
		failingFitAdapter <- list(
			fit = function(data, population, outputDirectory) stop(fitFailure),
			predict = function(data, population) rep.int(0.5, times = nrow(population))
		)
		class(failingFitAdapter) <- "GlmnetOutcomeModel"
		testthat::local_mocked_bindings(
			createOutcomeModel = function(outcomeModelSettings) failingFitAdapter,
			.package = "PatientLevelCausalEffect"
		)
		fitDirectory <- tempfile(pattern = "weights-model-fit-failure-")
		withr::defer(expr = unlink(fitDirectory, recursive = TRUE))
		caught <- tryCatch(
			expr = PatientLevelCausalEffect:::fitWeightsModel(
				data = fixture$data,
				settings = makeWeightsModelSettings(),
				population = fixture$population,
				outputDirectory = fitDirectory
			),
			error = identity
		)
		testthat::expect_identical(object = caught, expected = fitFailure)
		testthat::expect_true(object = dir.exists(fitDirectory))
		testthat::expect_identical(object = fixture$population, expected = originalPopulation)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates),
			expected = originalCovariates
		)

		predictionFailure <- structure(
			.Data = list(message = "weights prediction failed", call = NULL),
			class = c("weightsModelTestError", "error", "condition")
		)
		failingPredictionAdapter <- list(
			fit = function(data, population, outputDirectory) {
				structure(list(), class = "glmnet")
			},
			predict = function(data, population) stop(predictionFailure)
		)
		class(failingPredictionAdapter) <- "GlmnetOutcomeModel"
		testthat::local_mocked_bindings(
			createOutcomeModel = function(outcomeModelSettings) failingPredictionAdapter,
			.package = "PatientLevelCausalEffect"
		)
		predictionDirectory <- tempfile(pattern = "weights-model-prediction-failure-")
		withr::defer(expr = unlink(predictionDirectory, recursive = TRUE))
		caught <- tryCatch(
			expr = PatientLevelCausalEffect:::fitWeightsModel(
				data = fixture$data,
				settings = makeWeightsModelSettings(),
				population = fixture$population,
				outputDirectory = predictionDirectory
			),
			error = identity
		)
		testthat::expect_identical(object = caught, expected = predictionFailure)
		testthat::expect_true(object = dir.exists(predictionDirectory))
		testthat::expect_identical(object = fixture$population, expected = originalPopulation)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates),
			expected = originalCovariates
		)
		testthat::expect_silent(
			PatientLevelCausalEffect:::collectTable(fixture$data$covariates)
		)
	}
)

testthat::test_that(
	desc = "fitWeightsModel rejects closed data and malformed settings",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- makeWeightsModelSettings()
		closedFixture <- makeWeightsModelFixture()
		Andromeda::close(closedFixture$data)
		closedDirectory <- tempfile(pattern = "weights-model-closed-data-")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitWeightsModel(
				data = closedFixture$data,
				settings = settings,
				population = closedFixture$population,
				outputDirectory = closedDirectory
			)
		)
		testthat::expect_false(object = dir.exists(closedDirectory))

		for (invalidSettings in list(
			list(),
			structure(list(backend = "other"), class = c(
				"UnsupportedOutcomeModelSettings",
				"OutcomeModelSettings"
			))
		)) {
			outputDirectory <- tempfile(pattern = "weights-model-malformed-settings-")
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitWeightsModel(
					data = fixture$data,
					settings = invalidSettings,
					population = fixture$population,
					outputDirectory = outputDirectory
				),
				regexp = "settings|OutcomeModelSettings"
			)
			testthat::expect_false(object = dir.exists(outputDirectory))
		}
	}
)

testthat::test_that(
	desc = "fitWeightsModel creates nested directories and rejects invalid paths",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		calls <- new.env(parent = emptyenv())
		calls$factoryCount <- 0L
		adapter <- list(
			fit = function(data, population, outputDirectory) {
				structure(list(), class = "glmnet")
			},
			predict = function(data, population) rep.int(0.5, times = nrow(population))
		)
		class(adapter) <- "GlmnetOutcomeModel"
		testthat::local_mocked_bindings(
			createOutcomeModel = function(outcomeModelSettings) {
				calls$factoryCount <- calls$factoryCount + 1L
				adapter
			},
			.package = "PatientLevelCausalEffect"
		)
		baseDirectory <- tempfile(pattern = "weights-model-nested-")
		outputDirectory <- file.path(baseDirectory, "one", "two", "weights")
		withr::defer(expr = unlink(baseDirectory, recursive = TRUE))
		testthat::expect_silent(PatientLevelCausalEffect:::fitWeightsModel(
			data = fixture$data,
			settings = makeWeightsModelSettings(),
			population = fixture$population,
			outputDirectory = outputDirectory
		))
		testthat::expect_true(object = dir.exists(outputDirectory))
		testthat::expect_identical(object = calls$factoryCount, expected = 1L)

		invalidPaths <- list(NULL, character(), NA_character_, "", 1L)
		for (invalidPath in invalidPaths) {
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitWeightsModel(
					data = fixture$data,
					settings = makeWeightsModelSettings(),
					population = fixture$population,
					outputDirectory = invalidPath
				),
				regexp = "outputDirectory"
			)
		}
		testthat::expect_identical(object = calls$factoryCount, expected = 1L)
	}
)

testthat::test_that(
	desc = "fitWeightsModel propagates persistence failures and preserves artifacts",
	code = {
		fixture <- makeWeightsModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		originalPopulation <- fixture$population
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			fixture$data$covariates
		)
		outputDirectory <- tempfile(pattern = "weights-model-persistence-failure-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		failedDirectory <- outputDirectory
		realGlmnet <- glmnet::glmnet
		testthat::local_mocked_bindings(
			glmnet = function(...) {
				fittedModel <- realGlmnet(...)
				dir.create(path = file.path(failedDirectory, "model.rds"))
				fittedModel
			},
			.package = "glmnet"
		)

		caught <- suppressWarnings(tryCatch(
			expr = PatientLevelCausalEffect:::fitWeightsModel(
				data = fixture$data,
				settings = makeWeightsModelSettings(),
				population = fixture$population,
				outputDirectory = outputDirectory
			),
			error = identity
		))

		testthat::expect_s3_class(object = caught, class = "error")
		testthat::expect_true(
			object = dir.exists(file.path(outputDirectory, "model.rds"))
		)
		testthat::expect_identical(object = fixture$population, expected = originalPopulation)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates),
			expected = originalCovariates
		)
	}
)
