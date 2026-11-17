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
	desc = "fitMetaModel fits an ordered continuous linear glmnet model",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		originalPopulation <- fixture$population
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			fixture$data$covariates
		)
		settings <- PatientLevelCausalEffect:::createLinearRegressionMetaModelSettings(
			lambda = 0.05,
			nfolds = 3L,
			seed = 17L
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
		testthat::expect_s3_class(object = result$metaModel, class = "GlmnetOutcomeModel")
		testthat::expect_s3_class(object = result$fittedModel, class = "glmnet")
		testthat::expect_true(object = result$metaModel$isFitted())
		testthat::expect_identical(
			object = result$metaModel$getSettings(),
			expected = PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
				outcomeType = "continuous",
				alpha = 1,
				lambda = 0.05,
				nfolds = 3L,
				seed = 17L
			)
		)
		testthat::expect_identical(object = artifact$model, expected = result$fittedModel)
		testthat::expect_equal(
			object = result$metaModel$predict(
				data = fixture$data,
				population = fixture$population[, "rowId", drop = FALSE]
			),
			expected = as.numeric(stats::predict(
				object = result$fittedModel,
				newx = {
					x <- PatientLevelCausalEffect::toSparseMatrix(
						data = fixture$data,
						population = fixture$population
					)$dataMatrix
					colnames(x) <- c("101", "102")
					x
				},
				s = settings$lambda,
				type = "response"
			))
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
		settings <- PatientLevelCausalEffect:::createLinearRegressionMetaModelSettings(
			lambda = NULL,
			nfolds = 3L,
			seed = 11L
		)
		outputDirectory <- metaModelTestDirectory()

		result <- PatientLevelCausalEffect:::fitMetaModel(
			data = fixture$data,
			settings = settings,
			population = fixture$population,
			outputDirectory = outputDirectory
		)

		testthat::expect_s3_class(object = result$fittedModel, class = "cv.glmnet")
		testthat::expect_identical(
			object = readRDS(file = file.path(outputDirectory, "model.rds"))$selectedLambda,
			expected = result$fittedModel$lambda.1se
		)
	}
)

testthat::test_that(
	desc = "fitMetaModel rejects invalid settings and populations before artifacts",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect:::createLinearRegressionMetaModelSettings(
			lambda = 0.05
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

		randomForestSettings <- PatientLevelCausalEffect::createRandomForestMetaModelSettings()
		for (invalidSettings in list(randomForestSettings, list())) {
			outputDirectory <- tempfile(pattern = "meta-model-invalid-settings-")
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitMetaModel(
					data = fixture$data,
					settings = invalidSettings,
					population = fixture$population,
					outputDirectory = outputDirectory
				),
				regexp = "LinearRegressionMetaModelSettings|MetaModelSettings"
			)
			testthat::expect_false(object = dir.exists(outputDirectory))
		}
		invalidSettings <- settings
		invalidSettings$lambda <- 0
		outputDirectory <- tempfile(pattern = "meta-model-invalid-settings-")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = fixture$data,
				settings = invalidSettings,
				population = fixture$population,
				outputDirectory = outputDirectory
			),
			regexp = "lambda"
		)
		testthat::expect_false(object = dir.exists(outputDirectory))

		invalidNfolds <- settings
		invalidNfolds$nfolds <- 2L
		invalidSeed <- settings
		invalidSeed$seed <- -1L
		for (invalidSettings in list(invalidNfolds, invalidSeed)) {
			outputDirectory <- tempfile(pattern = "meta-model-invalid-settings-")
			testthat::expect_error(
				object = PatientLevelCausalEffect:::fitMetaModel(
					data = fixture$data,
					settings = invalidSettings,
					population = fixture$population,
					outputDirectory = outputDirectory
				),
				regexp = "nfolds|seed"
			)
			testthat::expect_false(object = dir.exists(outputDirectory))
		}
	}
)

testthat::test_that(
	desc = "fitMetaModel rejects invalid data and insufficient covariates",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = try(Andromeda::close(fixture$data), silent = TRUE))
		settings <- PatientLevelCausalEffect:::createLinearRegressionMetaModelSettings(
			lambda = 0.05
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
		oneFeatureDirectory <- tempfile(pattern = "meta-model-one-feature-")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::fitMetaModel(
				data = oneFeatureFixture$data,
				settings = settings,
				population = oneFeatureFixture$population,
				outputDirectory = oneFeatureDirectory
			),
			regexp = "at least two"
		)
		testthat::expect_false(object = dir.exists(oneFeatureDirectory))
	}
)

testthat::test_that(
	desc = "fitMetaModel validates output directories and retained adapter state",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect:::createLinearRegressionMetaModelSettings(
			lambda = 0.05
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
			fit = function(...) structure(list(), class = "glmnet"),
			isFitted = function() FALSE
		)
		testthat::local_mocked_bindings(
			createOutcomeModel = function(outcomeModelSettings) adapter,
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
		testthat::expect_true(object = dir.exists(outputDirectory))
	}
)

testthat::test_that(
	desc = "fitMetaModel propagates backend failures after directory creation",
	code = {
		fixture <- makeMetaModelFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect:::createLinearRegressionMetaModelSettings(
			lambda = 0.05
		)
		failure <- structure(
			.Data = list(message = "meta-model backend failure", call = NULL),
			class = c("metaModelTestError", "error", "condition")
		)
		testthat::local_mocked_bindings(
			glmnet = function(...) stop(failure),
			.package = "glmnet"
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
