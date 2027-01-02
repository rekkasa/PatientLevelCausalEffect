makeMetaModelFixture <- function() {
	rowIds <- as.numeric(seq_len(12L))
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateData$covariates <- data.frame(
		rowId = rep(x = rowIds, times = 2L),
		covariateId = rep(x = c(101, 102), each = length(rowIds)),
		covariateValue = c(rowIds, sin(rowIds)),
		stringsAsFactors = FALSE
	)
	covariateData$covariateRef <- data.frame(
		covariateId = c(101, 102),
		covariateName = c("Feature 101", "Feature 102"),
		analysisId = c(1L, 1L),
		conceptId = c(0, 0),
		stringsAsFactors = FALSE
	)
	covariateData$analysisRef <- data.frame(
		analysisId = 1L,
		analysisName = "Baseline",
		domainId = "Measurement",
		startDay = -30L,
		endDay = -1L,
		isBinary = "N",
		missingMeansZero = "Y",
		stringsAsFactors = FALSE
	)
	population <- data.frame(
		rowId = rowIds,
		subjectId = rowIds + 1000,
		treatment = rep(x = c(0L, 1L), times = 6L),
		cohortDefinitionId = rep(x = c(20L, 10L), times = 6L),
		indexDate = as.Date(rep(x = "2020-01-01", times = length(rowIds))),
		cohortEndDate = as.Date(rep(x = "2020-01-20", times = length(rowIds))),
		observationPeriodStartDate = as.Date(
			rep(x = "2019-01-01", times = length(rowIds))
		),
		observationPeriodEndDate = as.Date(
			rep(x = "2020-01-31", times = length(rowIds))
		),
		followUpEndDate = as.Date(rep(x = "2020-01-20", times = length(rowIds)))
	)
	outcomes <- data.frame(
		rowId = rowIds[c(2L, 4L, 7L, 9L)],
		outcomeId = rep.int(x = 30L, times = 4L),
		outcomeDate = as.Date(rep(x = "2020-01-06", times = 4L)),
		daysToEvent = rep.int(x = 5L, times = 4L)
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
	metaPopulation <- data.frame(
		rowId = rev(rowIds),
		treatment = rev(population$treatment),
		pseudoOutcome = seq(from = -1, to = 1, length.out = length(rowIds)),
		stringsAsFactors = FALSE
	)
	list(data = data, population = metaPopulation)
}

metaModelTestDirectory <- function(envir = parent.frame()) {
	path <- tempfile(pattern = "meta-model-")
	withr::defer(expr = unlink(x = path, recursive = TRUE), envir = envir)
	path
}

testthat::test_that(
	desc = "fitMetaModel fits an ordered continuous Cyclops linear model",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		originalPopulation <- fixture$population
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			fixture$data$covariates
		)
		settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "laplace",
				variance = 1,
				useCrossValidation = FALSE
			),
			control = Cyclops::createControl(noiseLevel = "silent")
		)
		originalSettings <- settings
		outputDirectory <- metaModelTestDirectory()

		result <- PatientLevelCausalEffect:::fitMetaModel(
			data = fixture$data,
			settings = settings,
			population = fixture$population,
			outputDirectory = outputDirectory
		)

		artifact <- readRDS(file = file.path(outputDirectory, "model.rds"))
		testthat::expect_identical(
			object = names(result),
			expected = c("metaModel", "fittedModel")
		)
		testthat::expect_s3_class(
			object = result$metaModel,
			class = "CyclopsLinearMetaModel"
		)
		testthat::expect_s3_class(object = result$fittedModel, class = "cyclopsFit")
		testthat::expect_identical(
			object = result$fittedModel$return_flag,
			expected = "SUCCESS"
		)
		testthat::expect_true(object = result$metaModel$isFitted())
		testthat::expect_identical(
			object = result$metaModel$getSettings(),
			expected = settings
		)
		testthat::expect_s3_class(object = artifact$model, class = "cyclopsFit")
		testthat::expect_identical(
			object = artifact$model$return_flag,
			expected = "SUCCESS"
		)
		testthat::expect_identical(
			object = stats::coef(artifact$model),
			expected = stats::coef(result$fittedModel)
		)
		testthat::expect_identical(object = artifact$outcomeType, expected = "continuous")
		testthat::expect_true(object = is.data.frame(artifact$featureScales))
		testthat::expect_identical(
			object = names(artifact$featureScales),
			expected = c("covariateId", "scale")
		)
		testthat::expect_equal(
			object = artifact$featureScales,
			expected = data.frame(
				covariateId = c(101, 102),
				scale = c(12, max(abs(sin(seq_len(12L))))),
				stringsAsFactors = FALSE
			)
		)

		rawCovariates <- PatientLevelCausalEffect:::extractCyclopsCovariates(
			data = fixture$data,
			population = fixture$population,
			featureSchema = artifact$featureSchema
		)
		scaledCovariates <- PatientLevelCausalEffect:::applyCyclopsFeatureScales(
			covariates = rawCovariates,
			featureScales = artifact$featureScales
		)
		rawPredictions <- stats::predict(
			object = result$fittedModel,
			newOutcomes = data.frame(
				rowId = as.numeric(fixture$population$rowId),
				stringsAsFactors = FALSE
			),
			newCovariates = scaledCovariates
		)
		expectedPredictions <- PatientLevelCausalEffect:::alignCyclopsPredictions(
			predictions = rawPredictions,
			requestedRowIds = fixture$population$rowId
		)
		expectedInSample <- PatientLevelCausalEffect:::alignCyclopsPredictions(
			predictions = stats::predict(object = result$fittedModel),
			requestedRowIds = fixture$population$rowId
		)
		modelPredictions <- result$metaModel$predict(
			data = fixture$data,
			population = fixture$population[, "rowId", drop = FALSE]
		)
		testthat::expect_equal(object = modelPredictions, expected = expectedPredictions)
		testthat::expect_equal(
			object = modelPredictions,
			expected = expectedInSample,
			tolerance = 1e-10
		)
		testthat::expect_identical(object = fixture$population, expected = originalPopulation)
		testthat::expect_identical(object = settings, expected = originalSettings)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates),
			expected = originalCovariates
		)
		predictionData <- PatientLevelCausalEffect:::copyPlceData(data = fixture$data)
		withr::defer(expr = Andromeda::close(predictionData))
		covariates <- PatientLevelCausalEffect:::collectTable(predictionData$covariates)
		covariates$covariateValue[covariates$covariateId == 101] <- 100
		predictionData$covariates <- covariates
		predictions <- result$metaModel$predict(
			data = predictionData,
			population = fixture$population[, "rowId", drop = FALSE]
		)
		testthat::expect_true(object = all(is.finite(predictions)))
		testthat::expect_true(object = any(predictions < -1 | predictions > 1))
	}
)

testthat::test_that(
	desc = "fitMetaModel supports cross-validation",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "laplace",
				useCrossValidation = TRUE
			),
			control = Cyclops::createControl(
				cvType = "auto",
				fold = 3L,
				minCVData = 3L,
				seed = 11L,
				noiseLevel = "silent"
			)
		)
		outputDirectory <- metaModelTestDirectory()

		result <- PatientLevelCausalEffect:::fitMetaModel(
			data = fixture$data,
			settings = settings,
			population = fixture$population,
			outputDirectory = outputDirectory
		)

		testthat::expect_s3_class(object = result$fittedModel, class = "cyclopsFit")
		testthat::expect_identical(
			object = result$fittedModel$return_flag,
			expected = "SUCCESS"
		)
		artifact <- readRDS(file = file.path(outputDirectory, "model.rds"))
		testthat::expect_s3_class(object = artifact$model, class = "cyclopsFit")
		testthat::expect_identical(
			object = artifact$model$return_flag,
			expected = "SUCCESS"
		)
		testthat::expect_identical(
			object = stats::coef(artifact$model),
			expected = stats::coef(result$fittedModel)
		)
	}
)

testthat::test_that(
	desc = "fitMetaModel rejects invalid settings and populations before artifacts",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "laplace",
				variance = 1,
				useCrossValidation = FALSE
			),
			control = Cyclops::createControl(noiseLevel = "silent")
		)
		invalidPopulations <- list(
			notDataFrame = list(rowId = 1, pseudoOutcome = 0),
			empty = data.frame(rowId = numeric(), pseudoOutcome = numeric()),
			missingRowId = fixture$population[, "pseudoOutcome", drop = FALSE],
			missingPseudoOutcome = fixture$population[, "rowId", drop = FALSE],
			duplicateRowId = transform(
				`_data` = fixture$population,
				rowId = replace(x = rowId, list = 2L, values = rowId[1L])
			),
			fractionalRowId = transform(
				`_data` = fixture$population,
				rowId = replace(x = rowId, list = 1L, values = 1.5)
			),
			missingRowIdValue = transform(
				`_data` = fixture$population,
				rowId = replace(x = rowId, list = 1L, values = NA_real_)
			),
			nonFiniteRowId = transform(
				`_data` = fixture$population,
				rowId = replace(x = rowId, list = 1L, values = Inf)
			),
			unmatchedRowId = transform(
				`_data` = fixture$population,
				rowId = replace(x = rowId, list = 1L, values = 999)
			),
			nonnumericPseudoOutcome = transform(
				`_data` = fixture$population,
				pseudoOutcome = as.character(pseudoOutcome)
			),
			missingPseudoOutcomeValue = transform(
				`_data` = fixture$population,
				pseudoOutcome = replace(x = pseudoOutcome, list = 1L, values = NA_real_)
			),
			nonFinitePseudoOutcome = transform(
				`_data` = fixture$population,
				pseudoOutcome = replace(x = pseudoOutcome, list = 1L, values = Inf)
			),
			outOfRangePseudoOutcome = transform(
				`_data` = fixture$population,
				pseudoOutcome = replace(x = pseudoOutcome, list = 1L, values = 1.1)
			)
		)
		for (population in invalidPopulations) {
			outputDirectory <- tempfile(pattern = "meta-model-invalid-population-")
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitMetaModel(
					data = fixture$data,
					settings = settings,
					population = population,
					outputDirectory = outputDirectory
				),
				regexp = "population|pseudoOutcome|rowId"
			)
			testthat::expect_false(object = dir.exists(outputDirectory))
		}

		for (invalidSettings in list(list())) {
			outputDirectory <- tempfile(pattern = "meta-model-invalid-settings-")
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitMetaModel(
					data = fixture$data,
					settings = invalidSettings,
					population = fixture$population,
					outputDirectory = outputDirectory
				),
				regexp = "MetaModelSettings"
			)
			testthat::expect_false(object = dir.exists(outputDirectory))
		}
		invalidPriorSettings <- settings
		invalidPriorSettings$prior <- list()
		outputDirectory <- tempfile(pattern = "meta-model-invalid-settings-")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = fixture$data,
				settings = invalidPriorSettings,
				population = fixture$population,
				outputDirectory = outputDirectory
			),
			regexp = "prior"
		)
		testthat::expect_false(object = dir.exists(outputDirectory))

		invalidControlSettings <- settings
		invalidControlSettings$control <- list()
		outputDirectory <- tempfile(pattern = "meta-model-invalid-settings-")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = fixture$data,
				settings = invalidControlSettings,
				population = fixture$population,
				outputDirectory = outputDirectory
			),
			regexp = "control"
		)
		testthat::expect_false(object = dir.exists(outputDirectory))
	}
)

testthat::test_that(
	desc = "fitMetaModel rejects invalid data and fits single-covariate designs",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = try(Andromeda::close(fixture$data), silent = TRUE))
		settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "laplace",
				variance = 1,
				useCrossValidation = FALSE
			),
			control = Cyclops::createControl(noiseLevel = "silent")
		)

		invalidDataDirectory <- tempfile(pattern = "meta-model-invalid-data-")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = list(),
				settings = settings,
				population = fixture$population,
				outputDirectory = invalidDataDirectory
			),
			regexp = "PlceData"
		)
		testthat::expect_false(object = dir.exists(invalidDataDirectory))

		Andromeda::close(fixture$data)
		closedDataDirectory <- tempfile(pattern = "meta-model-closed-data-")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = fixture$data,
				settings = settings,
				population = fixture$population,
				outputDirectory = closedDataDirectory
			)
		)
		testthat::expect_false(object = dir.exists(closedDataDirectory))

		oneFeatureFixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(oneFeatureFixture$data))
		covariates <- PatientLevelCausalEffect:::collectTable(oneFeatureFixture$data$covariates)
		covariateRef <- PatientLevelCausalEffect:::collectTable(oneFeatureFixture$data$covariateRef)
		oneFeatureFixture$data$covariates <- covariates[
			covariates$covariateId == 101,
			,
			drop = FALSE
		]
		oneFeatureFixture$data$covariateRef <- covariateRef[
			covariateRef$covariateId == 101,
			,
			drop = FALSE
		]
		oneFeatureDirectory <- metaModelTestDirectory()
		result <- PatientLevelCausalEffect:::fitMetaModel(
			data = oneFeatureFixture$data,
			settings = settings,
			population = oneFeatureFixture$population,
			outputDirectory = oneFeatureDirectory
		)
		testthat::expect_s3_class(object = result$fittedModel, class = "cyclopsFit")
		testthat::expect_identical(
			object = result$fittedModel$return_flag,
			expected = "SUCCESS"
		)
		testthat::expect_true(object = file.exists(file.path(oneFeatureDirectory, "model.rds")))
	}
)

testthat::test_that(
	desc = "fitMetaModel validates output directories and retained adapter state",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "laplace",
				variance = 1,
				useCrossValidation = FALSE
			),
			control = Cyclops::createControl(noiseLevel = "silent")
		)
		filePath <- tempfile(pattern = "meta-model-file-")
		file.create(filePath)
		withr::defer(expr = unlink(filePath))
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = fixture$data,
				settings = settings,
				population = fixture$population,
				outputDirectory = filePath
			),
			regexp = "directory"
		)

		populatedDirectory <- tempfile(pattern = "meta-model-populated-")
		dir.create(populatedDirectory)
		existingFile <- file.path(populatedDirectory, "existing.txt")
		writeLines(text = "preserve", con = existingFile)
		withr::defer(expr = unlink(populatedDirectory, recursive = TRUE))
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = fixture$data,
				settings = settings,
				population = fixture$population,
				outputDirectory = populatedDirectory
			),
			regexp = "empty"
		)
		testthat::expect_identical(object = readLines(existingFile), expected = "preserve")

		adapter <- list(
			fit = function(...) structure(list(), class = "cyclopsFit"),
			isFitted = function() FALSE
		)
		testthat::local_mocked_bindings(
			createLinearMetaModel = function(metaModelSettings) adapter,
			.package = "PatientLevelCausalEffect"
		)
		outputDirectory <- metaModelTestDirectory()
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = fixture$data,
				settings = settings,
				population = fixture$population,
				outputDirectory = outputDirectory
			),
			regexp = "did not retain"
		)
	}
)

testthat::test_that(
	desc = "fitMetaModel propagates backend failures after directory creation",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "laplace",
				variance = 1,
				useCrossValidation = FALSE
			),
			control = Cyclops::createControl(noiseLevel = "silent")
		)
		failure <- structure(
			.Data = list(message = "meta-model backend failure", call = NULL),
			class = c("metaModelTestError", "error", "condition")
		)
		testthat::local_mocked_bindings(
			fitCyclopsModel = function(...) stop(failure),
			.package = "Cyclops"
		)
		outputDirectory <- metaModelTestDirectory()
		caught <- tryCatch(
			expr = PatientLevelCausalEffect:::fitMetaModel(
				data = fixture$data,
				settings = settings,
				population = fixture$population,
				outputDirectory = outputDirectory
			),
			error = identity
		)
		testthat::expect_identical(object = caught, expected = failure)
		testthat::expect_true(object = dir.exists(outputDirectory))
		testthat::expect_false(object = file.exists(file.path(outputDirectory, "model.rds")))
	}
)

testthat::test_that(
	desc = "fitMetaModel dispatches RandomForestMetaModelSettings and enforces isFitted",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = c(20L, 40L),
			seed = 7L
		)
		outputDirectory <- metaModelTestDirectory()
		observed <- list(
			created = 0L,
			settings = NULL,
			outputDirectory = NULL,
			response = NULL
		)
		fakeModel <- structure(list(treetype = "Regression"), class = "ranger")
		fakeAdapter <- list(
			fit = function(data, population, outputDirectory, response) {
				observed$outputDirectory <<- outputDirectory
				observed$response <<- response
				fakeModel
			},
			isFitted = function() TRUE
		)
		testthat::local_mocked_bindings(
			createRandomForestMetaModel = function(metaModelSettings) {
				observed$created <<- observed$created + 1L
				observed$settings <<- metaModelSettings
				fakeAdapter
			},
			.package = "PatientLevelCausalEffect"
		)

		result <- PatientLevelCausalEffect:::fitMetaModel(
			data = fixture$data,
			settings = settings,
			population = fixture$population,
			outputDirectory = outputDirectory
		)
		testthat::expect_identical(object = observed$created, expected = 1L)
		testthat::expect_identical(object = observed$settings, expected = settings)
		testthat::expect_identical(
			object = observed$outputDirectory,
			expected = outputDirectory
		)
		testthat::expect_identical(
			object = observed$response,
			expected = data.frame(
				rowId = fixture$population$rowId,
				value = fixture$population$pseudoOutcome,
				stringsAsFactors = FALSE
			)
		)
		testthat::expect_identical(object = result$metaModel, expected = fakeAdapter)
		testthat::expect_identical(object = result$fittedModel, expected = fakeModel)

		unfittedAdapter <- list(
			fit = function(...) fakeModel,
			isFitted = function() FALSE
		)
		testthat::local_mocked_bindings(
			createRandomForestMetaModel = function(metaModelSettings) unfittedAdapter,
			.package = "PatientLevelCausalEffect"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = fixture$data,
				settings = settings,
				population = fixture$population,
				outputDirectory = metaModelTestDirectory()
			),
			regexp = "did not retain"
		)
	}
)

testthat::test_that(
	desc = "fitMetaModel fits a tuned ranger random-forest meta-model",
	code = {
		testthat::skip_if_not_installed(pkg = "ranger", minimum_version = "0.16.0")
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		originalPopulation <- fixture$population
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			fixture$data$covariates
		)
		settings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings(
			numberOfTrees = c(25L, 50L),
			minimumNodeSize = 3L,
			seed = 42L,
			numberOfThreads = 1L
		)
		originalSettings <- settings
		outputDirectory <- metaModelTestDirectory()

		result <- PatientLevelCausalEffect:::fitMetaModel(
			data = fixture$data,
			settings = settings,
			population = fixture$population,
			outputDirectory = outputDirectory
		)

		artifact <- readRDS(file = file.path(outputDirectory, "model.rds"))
		testthat::expect_identical(
			object = names(result),
			expected = c("metaModel", "fittedModel")
		)
		testthat::expect_s3_class(
			object = result$metaModel,
			class = "RangerRandomForestMetaModel"
		)
		testthat::expect_s3_class(object = result$fittedModel, class = "ranger")
		testthat::expect_identical(
			object = result$fittedModel$treetype,
			expected = "Regression"
		)
		testthat::expect_true(object = result$metaModel$isFitted())
		testthat::expect_identical(
			object = result$metaModel$getSettings(),
			expected = settings
		)
		testthat::expect_true(
			object = all(
				c("model", "outcomeType", "featureSchema", "settings", "tuningResults") %in%
					names(artifact)
			)
		)
		testthat::expect_s3_class(object = artifact$model, class = "ranger")
		testthat::expect_identical(
			object = artifact$outcomeType,
			expected = "continuous"
		)
		testthat::expect_s3_class(
			object = artifact$featureSchema,
			class = "PlceFeatureSchema"
		)
		testthat::expect_identical(object = artifact$settings, expected = settings)
		testthat::expect_identical(
			object = artifact$tuningResults,
			expected = result$metaModel$getTuningResults()
		)
		testthat::expect_identical(
			object = nrow(artifact$tuningResults$grid),
			expected = 2L
		)
		testthat::expect_true(
			object = is.finite(artifact$tuningResults$bestOobMse)
		)

		modelPredictions <- result$metaModel$predict(
			data = fixture$data,
			population = fixture$population[, "rowId", drop = FALSE]
		)
		reorderedPopulation <- fixture$population[
			rev(seq_len(nrow(fixture$population))),
			"rowId",
			drop = FALSE
		]
		reorderedPredictions <- result$metaModel$predict(
			data = fixture$data,
			population = reorderedPopulation
		)
		testthat::expect_true(
			object = is.numeric(modelPredictions) &&
				is.null(names(modelPredictions)) &&
				length(modelPredictions) == nrow(fixture$population) &&
				all(is.finite(modelPredictions))
		)
		testthat::expect_equal(
			object = reorderedPredictions,
			expected = rev(modelPredictions)
		)

		testthat::expect_identical(
			object = fixture$population,
			expected = originalPopulation
		)
		testthat::expect_identical(object = settings, expected = originalSettings)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates),
			expected = originalCovariates
		)
	}
)
