makeSLearnerModelSettings <- function(
	modelType = "binary",
	cyclopsModelType = NULL
) {
	settings <- list(modelType = modelType)
	if (!is.null(cyclopsModelType)) {
		settings$cyclopsModelType <- cyclopsModelType
	}
	createPlpOutcomeModelSettings(modelSettings = structure(
		.Data = list(
			param = list(),
			settings = settings
		),
		class = "modelSettings"
	))
}

makeSLearnerData <- function(covariateIds = c(101, 102)) {
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateRows <- expand.grid(
		rowId = c(1, 2, 3, 4),
		covariateId = covariateIds,
		KEEP.OUT.ATTRS = FALSE,
		stringsAsFactors = FALSE
	)
	covariateData$covariates <- data.frame(
		rowId = as.numeric(covariateRows$rowId),
		covariateId = as.numeric(covariateRows$covariateId),
		covariateValue = rep(1, nrow(covariateRows))
	)
	covariateData$covariateRef <- data.frame(
		covariateId = as.numeric(covariateIds),
		covariateName = paste0("Covariate ", covariateIds),
		analysisId = as.numeric(seq_along(covariateIds)),
		conceptId = rep(0, length(covariateIds)),
		stringsAsFactors = FALSE
	)
	covariateData$analysisRef <- data.frame(
		analysisId = as.numeric(seq_along(covariateIds)),
		analysisName = paste0("Analysis ", covariateIds),
		domainId = rep("Condition", length(covariateIds)),
		startDay = rep(0, length(covariateIds)),
		endDay = rep(0, length(covariateIds)),
		isBinary = rep("Y", length(covariateIds)),
		missingMeansZero = rep("Y", length(covariateIds)),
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

makeSLearnerMockTrainData <- function(plpData, population) {
	list(
		covariateData = plpData$covariateData,
		labels = population,
		folds = data.frame(rowId = population$rowId, index = 1L)
	)
}

testthat::test_that(
	desc = "SLearner uses direct non-Cyclops probability predictions",
	code = {
		plceData <- makeSLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		fitContainsTreatment <- FALSE
		savedPath <- NULL
		events <- character()
		fittedModel <- structure(list(id = 1L), class = "plpModel")
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeSLearnerMockTrainData(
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
				covariates <- dplyr::collect(trainData$covariateData$covariates)
				fitContainsTreatment <<- 999 %in% covariates$covariateId
				fittedModel
			},
			savePlpModel = function(plpModel, dirPath) {
				savedPath <<- dirPath
				dir.create(path = dirPath, recursive = TRUE)
				file.create(file.path(dirPath, "mock-model"))
				dirPath
			},
			predictPlp = function(plpModel, plpData, population, timepoint) {
				covariates <- dplyr::collect(plpData$covariateData$covariates)
				treatmentRows <- covariates$rowId[
					covariates$covariateId == 999
				]
				allTreated <- all(population$rowId %in% treatmentRows)
				riskByRowId <- if (allTreated) {
					c("1" = 0.1, "4" = 0.2)
				} else {
					c("1" = 0.4, "4" = 0.5)
				}
				returnedRowIds <- rev(population$rowId)
				data.frame(
					rowId = returnedRowIds,
					value = unname(riskByRowId[as.character(returnedRowIds)])
				)
			},
			.package = "PatientLevelPrediction"
		)
		settings <- createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = makeSLearnerModelSettings()
		)
		learner <- createPlceLearner(plceSettings = settings)
		outputDirectory <- tempfile(pattern = "s-learner-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

		testthat::expect_false(object = learner$isFitted())
		testthat::expect_error(
			object = learner$getModel(),
			regexp = "Call fit"
		)
		testthat::expect_identical(
			object = learner$fit(
				data = plceData,
				outputDirectory = outputDirectory
			),
			expected = learner
		)
		testthat::expect_true(object = learner$isFitted())
		testthat::expect_identical(
			object = learner$getModel(),
			expected = fittedModel
		)
		testthat::expect_true(object = fitContainsTreatment)
		testthat::expect_identical(
			object = savedPath,
			expected = file.path(outputDirectory, "model")
		)
		testthat::expect_true(object = file.exists(file.path(savedPath, "mock-model")))
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$covariates),
			expected = originalCovariates
		)

		predictionPopulation <- data.frame(
			rowId = c(4, 1),
			unused = c("a", "b")
		)
		result <- learner$predict(data = plceData, population = predictionPopulation)
		testthat::expect_equal(
			object = result,
			expected = data.frame(
				rowId = c(4, 1),
				mu0 = c(0.5, 0.4),
				mu1 = c(0.2, 0.1),
				plce = c(0.3, 0.3)
			)
		)
		testthat::expect_identical(
			object = predictionPopulation,
			expected = data.frame(
				rowId = c(4, 1),
				unused = c("a", "b")
			)
		)
		testthat::expect_true(object = all(c(
			"s_learner.fit.started",
			"s_learner.fit.completed",
			"s_learner.predict.started",
			"s_learner.predict.completed"
		) %in% events))
	}
)

testthat::test_that(
	desc = "SLearner preserves Cyclops logistic probabilities when calculating PLCE",
	code = {
		plceData <- makeSLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		fittedModel <- structure(list(id = 1L), class = "plpModel")
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeSLearnerMockTrainData(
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
				fittedModel
			},
			savePlpModel = function(plpModel, dirPath) {
				dir.create(path = dirPath, recursive = TRUE)
				dirPath
			},
			predictPlp = function(plpModel, plpData, population, timepoint) {
				covariates <- dplyr::collect(plpData$covariateData$covariates)
				treatmentRows <- covariates$rowId[
					covariates$covariateId == 999
				]
				allTreated <- all(population$rowId %in% treatmentRows)
				riskByRowId <- if (allTreated) {
					c("1" = 0.2, "4" = 0.1)
				} else {
					c("1" = 0.9, "4" = 0.8)
				}
				returnedRowIds <- rev(population$rowId)
				data.frame(
					rowId = returnedRowIds,
					value = unname(riskByRowId[as.character(returnedRowIds)])
				)
			},
			.package = "PatientLevelPrediction"
		)
		settings <- createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = makeSLearnerModelSettings(
				cyclopsModelType = "logistic"
			)
		)
		learner <- createPlceLearner(plceSettings = settings)
		outputDirectory <- tempfile(pattern = "s-learner-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)

		result <- learner$predict(
			data = plceData,
			population = data.frame(rowId = c(4, 1))
		)
		testthat::expect_equal(
			object = result,
			expected = data.frame(
				rowId = c(4, 1),
				mu0 = c(0.8, 0.9),
				mu1 = c(0.1, 0.2),
				plce = c(0.7, 0.7)
			)
		)
	}
)

testthat::test_that(
	desc = "SLearner warns for unsupported interactions and preserves fitted state",
	code = {
		plceData <- makeSLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		fitCount <- 0L
		saveCount <- 0L
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeSLearnerMockTrainData(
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
				structure(list(id = fitCount), class = "plpModel")
			},
			savePlpModel = function(plpModel, dirPath) {
				saveCount <<- saveCount + 1L
				if (saveCount == 2L) {
					rlang::abort("model saving failed")
				}
				dir.create(path = dirPath, recursive = TRUE)
				dirPath
			},
			.package = "PatientLevelPrediction"
		)
		settings <- createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = makeSLearnerModelSettings(),
			interactionCovariateIds = 9999L
		)
		learner <- createPlceLearner(plceSettings = settings)
		firstDirectory <- tempfile(pattern = "s-learner-")
		secondDirectory <- tempfile(pattern = "s-learner-")
		withr::defer(expr = unlink(firstDirectory, recursive = TRUE))
		withr::defer(expr = unlink(secondDirectory, recursive = TRUE))

		testthat::expect_warning(
			object = learner$fit(
				data = plceData,
				outputDirectory = firstDirectory
			),
			regexp = "interactions are not yet supported"
		)
		firstModel <- learner$getModel()
		testthat::expect_warning(
			object = testthat::expect_error(
				learner$fit(
					data = plceData,
					outputDirectory = secondDirectory
				),
				regexp = "model saving failed"
			),
			regexp = "interactions are not yet supported"
		)
		testthat::expect_true(object = learner$isFitted())
		testthat::expect_identical(object = learner$getModel(), expected = firstModel)
	}
)

testthat::test_that(
	desc = "SLearner aligns changed prediction schemas and rejects invalid row IDs",
	code = {
		plceData <- makeSLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = makeSLearnerModelSettings()
		)
		unfittedLearner <- createPlceLearner(plceSettings = settings)
		testthat::expect_error(
			object = unfittedLearner$predict(
				data = plceData,
				population = data.frame(rowId = 1)
			),
			regexp = "Call fit"
		)

		predictionChecks <- list()
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeSLearnerMockTrainData(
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
			savePlpModel = function(plpModel, dirPath) {
				dir.create(path = dirPath, recursive = TRUE)
				dirPath
			},
			predictPlp = function(plpModel, plpData, population, timepoint) {
				covariates <- dplyr::collect(plpData$covariateData$covariates)
				covariateRef <- dplyr::collect(plpData$covariateData$covariateRef)
				treatmentRows <- covariates$rowId[covariates$covariateId == 999]
				allTreated <- all(population$rowId %in% treatmentRows)
				predictionChecks[[length(predictionChecks) + 1L]] <<- list(
					hasExtraFeature = 103 %in% covariates$covariateId,
					referenceHasTreatment = 999 %in% covariateRef$covariateId,
					treatmentValues = covariates$covariateValue[
						covariates$covariateId == 999
					],
					allTreated = allTreated,
					population = population
				)
				riskByRowId <- if (allTreated) {
					c("1" = 0.1, "4" = 0.2)
				} else {
					c("1" = 0.4, "4" = 0.5)
				}
				returnedRowIds <- rev(population$rowId)
				data.frame(
					rowId = returnedRowIds,
					value = unname(riskByRowId[as.character(returnedRowIds)])
				)
			},
			.package = "PatientLevelPrediction"
		)
		learner <- createPlceLearner(plceSettings = settings)
		outputDirectory <- tempfile(pattern = "s-learner-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)
		testthat::expect_error(
			object = learner$predict(
				data = plceData,
				population = data.frame(rowId = c(1, 1))
			),
			regexp = "rowId"
		)
		changedData <- makeSLearnerData(covariateIds = c(101, 102, 103))
		withr::defer(expr = Andromeda::close(changedData))
		changedCovariates <- PatientLevelCausalEffect:::collectTable(
			changedData$covariates
		)
		result <- learner$predict(
			data = changedData,
			population = data.frame(rowId = c(4, 1))
		)
		testthat::expect_equal(
			object = result,
			expected = data.frame(
				rowId = c(4, 1),
				mu0 = c(0.5, 0.4),
				mu1 = c(0.2, 0.1),
				plce = c(0.3, 0.3)
			)
		)
		testthat::expect_length(object = predictionChecks, n = 2L)
		comparatorCall <- predictionChecks[[1L]]
		targetCall <- predictionChecks[[2L]]
		testthat::expect_false(object = comparatorCall$hasExtraFeature)
		testthat::expect_true(object = comparatorCall$referenceHasTreatment)
		testthat::expect_length(object = comparatorCall$treatmentValues, n = 0L)
		testthat::expect_false(object = comparatorCall$allTreated)
		testthat::expect_false(object = targetCall$hasExtraFeature)
		testthat::expect_true(object = targetCall$referenceHasTreatment)
		testthat::expect_true(object = length(targetCall$treatmentValues) > 0L)
		testthat::expect_true(object = all(targetCall$treatmentValues == 1))
		testthat::expect_true(object = targetCall$allTreated)
		testthat::expect_identical(
			object = comparatorCall$population$rowId,
			expected = c(4, 1)
		)
		testthat::expect_identical(
			object = targetCall$population$rowId,
			expected = c(4, 1)
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(changedData$covariates),
			expected = changedCovariates
		)
	}
)

makeSLearnerGlmnetData <- function(rowCount = 120L) {
	rowIds <- as.numeric(seq_len(rowCount))
	treatment <- rep(x = c(0L, 1L), length.out = rowCount)
	x1 <- rep(x = seq(from = -2, to = 2, length.out = 30L), length.out = rowCount)
	x2 <- sin(rowIds * 0.7)
	latent <- -0.2 + 1.2 * x1 + 0.6 * x2 + 1.8 * treatment
	labels <- as.integer(latent > stats::median(latent))
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateData$covariates <- data.frame(
		rowId = rep(x = rowIds, times = 2L),
		covariateId = rep(x = c(101, 102), each = rowCount),
		covariateValue = c(x1, x2)
	)
	covariateData$covariateRef <- data.frame(
		covariateId = c(101, 102),
		covariateName = c("Feature 101", "Feature 102"),
		analysisId = c(1, 1),
		conceptId = c(0, 0),
		stringsAsFactors = FALSE
	)
	covariateData$analysisRef <- data.frame(
		analysisId = 1,
		analysisName = "Baseline",
		domainId = "Measurement",
		startDay = -30,
		endDay = -1,
		isBinary = "N",
		missingMeansZero = "Y",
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
			targetId = 10L,
			comparatorId = 20L,
			outcomeIds = 30L,
			riskWindowEnd = 14L
		)
	)
}

testthat::test_that(
	desc = "glmnet S-learner retains a nonzero treatment effect and ordered PLCE",
	code = {
		plceData <- makeSLearnerGlmnetData()
		withr::defer(expr = Andromeda::close(plceData))
		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		originalReference <- PatientLevelCausalEffect:::collectTable(plceData$covariateRef)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(plceData@outcomes)
		settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			lambda = 0.01,
			alpha = 1
		)
		learner <- createPlceLearner(plceSettings = createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = settings
		))
		outputDirectory <- tempfile(pattern = "s-learner-glmnet-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)

		fittedModel <- learner$getModel()
		coefficients <- stats::coef(fittedModel, s = settings$lambda)
		testthat::expect_true(object = "999" %in% rownames(coefficients))
		testthat::expect_gt(object = abs(coefficients["999", 1]), 0)
		population <- data.frame(rowId = c(5, 60, 119, 1))
		result <- learner$predict(data = plceData, population = population)
		testthat::expect_identical(object = result$rowId, expected = population$rowId)
		testthat::expect_identical(object = result$plce, expected = result$mu0 - result$mu1)
		testthat::expect_true(object = all(result$mu0 >= 0 & result$mu0 <= 1))
		testthat::expect_true(object = all(result$mu1 >= 0 & result$mu1 <= 1))
		testthat::expect_true(object = all(result$mu0 != result$mu1))
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$covariates),
			expected = originalCovariates
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$covariateRef),
			expected = originalReference
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@outcomes),
			expected = originalOutcomes
		)
	}
)

testthat::test_that(
	desc = "SLearner supplies the treatment ID to every backend adapter",
	code = {
		plceData <- makeSLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		calls <- list()
		testthat::local_mocked_bindings(
			createOutcomeModel = function(outcomeModelSettings, treatmentCovariateId = NULL) {
				calls[[length(calls) + 1L]] <<- list(
					outcomeModelSettings = outcomeModelSettings,
					treatmentCovariateId = treatmentCovariateId
				)
				list(
					fit = function(data, population, outputDirectory) {
						structure(list(), class = "mockOutcomeModel")
					},
					getSettings = function() outcomeModelSettings
				)
			},
			.package = "PatientLevelCausalEffect"
		)
		outcomeModelSettings <- list(
			PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.1),
			makeSLearnerModelSettings()
		)
		for (settings in outcomeModelSettings) {
			learner <- createPlceLearner(plceSettings = createSLearnerSettings(
				outcomeId = 30L,
				outcomeModelSettings = settings
			))
			outputDirectory <- tempfile(pattern = "s-learner-dispatch-")
			withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
			learner$fit(data = plceData, outputDirectory = outputDirectory)
			testthat::expect_true(object = learner$isFitted())
		}
		testthat::expect_length(object = calls, n = 2L)
		testthat::expect_identical(
			object = vapply(
				X = calls,
				FUN = function(call) call$treatmentCovariateId,
				FUN.VALUE = numeric(1L)
			),
			expected = c(999, 999)
		)
		testthat::expect_identical(
			object = lapply(calls, `[[`, "outcomeModelSettings"),
			expected = outcomeModelSettings
		)
	}
)

testthat::test_that(
	desc = "SLearner applies the PLP Ridge treatment exemption without mutating settings",
	code = {
		plceData <- makeSLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		ridgeSettings <- PatientLevelPrediction::setRidgeRegression()
		ridgeSettings$settings$seed <- 1L
		originalRidge <- unserialize(serialize(ridgeSettings, connection = NULL))
		outcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = ridgeSettings
		)
		receivedModelSettings <- NULL
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeSLearnerMockTrainData(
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
				structure(list(), class = "plpModel")
			},
			savePlpModel = function(plpModel, dirPath) invisible(NULL),
			.package = "PatientLevelPrediction"
		)
		learner <- createPlceLearner(plceSettings = createSLearnerSettings(
			outcomeId = 30L,
			outcomeModelSettings = outcomeModelSettings
		))
		outputDirectory <- tempfile(pattern = "s-learner-plp-ridge-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)

		expectedSettings <- originalRidge
		expectedSettings$param$priorParams$exclude <- c(0, 999)
		testthat::expect_identical(
			object = receivedModelSettings,
			expected = expectedSettings
		)
		testthat::expect_identical(
			object = learner$getSettings()$outcomeModelSettings,
			expected = outcomeModelSettings
		)
		testthat::expect_identical(object = ridgeSettings, expected = originalRidge)
		testthat::expect_true(object = learner$isFitted())
	}
)
