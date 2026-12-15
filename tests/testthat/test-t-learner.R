makeTLearnerModelSettings <- function(identifier) {
	createPlpOutcomeModelSettings(modelSettings = structure(
		.Data = list(
			param = list(),
			settings = list(modelType = "binary", identifier = identifier)
		),
		class = "modelSettings"
	))
}

makeTLearnerHyperparameterSettings <- function(identifier) {
	structure(.Data = list(identifier = identifier), class = "hyperparameterSettings")
}

makeTLearnerData <- function(outcomeRowIds = c(1, 3)) {
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateData$covariates <- data.frame(
		rowId = c(1, 2, 3, 4),
		covariateId = c(101, 101, 101, 101),
		covariateValue = c(1, 1, 1, 1)
	)
	covariateData$covariateRef <- data.frame(
		covariateId = 101,
		covariateName = "Covariate 101",
		analysisId = 1,
		conceptId = 0
	)
	covariateData$analysisRef <- data.frame(
		analysisId = 1,
		analysisName = "Analysis 101",
		domainId = "Condition",
		startDay = 0,
		endDay = 0,
		isBinary = "Y",
		missingMeansZero = "Y"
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
		rowId = outcomeRowIds,
		outcomeId = rep(30L, length(outcomeRowIds)),
		outcomeDate = as.Date(rep("2020-01-06", length(outcomeRowIds))),
		daysToEvent = rep(5L, length(outcomeRowIds))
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

makeTLearnerMockTrainData <- function(plpData, population) {
	list(
		covariateData = plpData$covariateData,
		labels = population,
		folds = data.frame(rowId = population$rowId, index = 1L)
	)
}

configureTLearnerForPrediction <- function(
	learner,
	comparatorPredictRisk,
	targetPredictRisk
) {
	privateState <- learner$.__enclos_env__$private
	privateState$comparatorOutcomeModel <- list(
		predict = comparatorPredictRisk
	)
	privateState$targetOutcomeModel <- list(predict = targetPredictRisk)
	privateState$comparatorFittedModel <- structure(list(), class = "plpModel")
	privateState$targetFittedModel <- structure(list(), class = "plpModel")
	invisible(learner)
}

addTLearnerTreatmentCollision <- function(data, collisionType) {
	if (collisionType == "covariateId") {
		covariates <- PatientLevelCausalEffect:::collectTable(data$covariates)
		covariates$covariateId[1] <- 999
		data$covariates <- covariates
	} else if (collisionType == "covariateReferenceId") {
		covariateRef <- PatientLevelCausalEffect:::collectTable(data$covariateRef)
		covariateRef$covariateId[1] <- 999
		data$covariateRef <- covariateRef
	} else if (collisionType == "covariateReferenceAnalysisId") {
		covariateRef <- PatientLevelCausalEffect:::collectTable(data$covariateRef)
		covariateRef$analysisId[1] <- 999
		data$covariateRef <- covariateRef
	} else if (collisionType == "analysisReferenceId") {
		analysisRef <- PatientLevelCausalEffect:::collectTable(data$analysisRef)
		analysisRef$analysisId[1] <- 999
		data$analysisRef <- analysisRef
	} else if (collisionType == "covariateReferenceName") {
		covariateRef <- PatientLevelCausalEffect:::collectTable(data$covariateRef)
		covariateRef$covariateName[1] <- "Treatment"
		data$covariateRef <- covariateRef
	} else if (collisionType == "analysisReferenceName") {
		analysisRef <- PatientLevelCausalEffect:::collectTable(data$analysisRef)
		analysisRef$analysisName[1] <- "Treatment"
		data$analysisRef <- analysisRef
	}
	data
}

testthat::test_that(
	desc = "TLearner fits and saves independent arm-specific models",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		originalCovariateRef <- PatientLevelCausalEffect:::collectTable(plceData$covariateRef)
		originalAnalysisRef <- PatientLevelCausalEffect:::collectTable(plceData$analysisRef)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(plceData@outcomes)
		targetModelSettings <- makeTLearnerModelSettings(identifier = "target")
		comparatorModelSettings <- makeTLearnerModelSettings(
			identifier = "comparator"
		)
		targetHyperparameters <- makeTLearnerHyperparameterSettings(
			identifier = "target"
		)
		comparatorHyperparameters <- makeTLearnerHyperparameterSettings(
			identifier = "comparator"
		)
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = targetModelSettings$modelSettings,
				hyperParameterSettings = targetHyperparameters
			),
			comparatorOutcomeModelSettings = createPlpOutcomeModelSettings(
				modelSettings = comparatorModelSettings$modelSettings,
				hyperParameterSettings = comparatorHyperparameters
			)
		)
		learner <- createPlceLearner(plceSettings = settings)
		testthat::expect_false(object = learner$isFitted())
		fitCalls <- list()
		fittedModels <- list()
		savedPaths <- character()
		containsTreatment <- logical()
		events <- character()
		testthat::expect_error(
			object = learner$getModel(),
			regexp = "Call fit"
		)
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeTLearnerMockTrainData(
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
				containsTreatment <<- c(
					containsTreatment,
					999 %in% covariates$covariateId
				)
				fitCalls[[length(fitCalls) + 1L]] <<- list(
					population = trainData$labels,
					modelSettings = modelSettings,
					hyperparameterSettings = hyperparameterSettings,
					analysisPath = analysisPath
				)
				fittedModel <- structure(
					list(id = length(fitCalls)),
					class = "plpModel"
				)
				fittedModels[[length(fittedModels) + 1L]] <<- fittedModel
				fittedModel
			},
			savePlpModel = function(plpModel, dirPath) {
				savedPaths <<- c(savedPaths, dirPath)
				dir.create(path = dirPath, recursive = TRUE)
				file.create(file.path(dirPath, "mock-model"))
				dirPath
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "t-learner-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

		result <- withVisible(learner$fit(
			data = plceData,
			outputDirectory = outputDirectory
		))

		testthat::expect_false(object = result$visible)
		testthat::expect_identical(object = result$value, expected = learner)
		testthat::expect_true(object = learner$isFitted())
		testthat::expect_identical(
			object = learner$getModel(),
			expected = list(
				target = fittedModels[[1]],
				comparator = fittedModels[[2]]
			)
		)
		testthat::expect_identical(
			object = fitCalls[[1]]$population$rowId,
			expected = c(1, 2)
		)
		testthat::expect_identical(
			object = fitCalls[[1]]$population$treatment,
			expected = c(1L, 1L)
		)
		testthat::expect_identical(
			object = fitCalls[[2]]$population$rowId,
			expected = c(3, 4)
		)
		testthat::expect_identical(
			object = fitCalls[[2]]$population$treatment,
			expected = c(0L, 0L)
		)
		testthat::expect_identical(
			object = lapply(fitCalls, `[[`, "modelSettings"),
			expected = list(targetModelSettings$modelSettings, comparatorModelSettings$modelSettings)
		)
		testthat::expect_identical(
			object = lapply(fitCalls, `[[`, "hyperparameterSettings"),
			expected = list(targetHyperparameters, comparatorHyperparameters)
		)
		testthat::expect_identical(
			object = vapply(fitCalls, `[[`, character(1), "analysisPath"),
			expected = c(
				file.path(outputDirectory, "target"),
				file.path(outputDirectory, "comparator")
			)
		)
		testthat::expect_identical(
			object = savedPaths,
			expected = c(
				file.path(outputDirectory, "target", "model"),
				file.path(outputDirectory, "comparator", "model")
			)
		)
		testthat::expect_false(object = any(containsTreatment))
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
			expected = originalCovariateRef
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$analysisRef),
			expected = originalAnalysisRef
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@outcomes),
			expected = originalOutcomes
		)
		testthat::expect_silent(object = dplyr::collect(plceData$covariates))
		testthat::expect_silent(object = dplyr::collect(plceData$covariateRef))
		testthat::expect_silent(object = dplyr::collect(plceData$analysisRef))
		testthat::expect_true(object = all(c(
			"t_learner.fit.started",
			"t_learner.fit.completed"
		) %in% events))
	}
)

testthat::test_that(
	desc = "TLearner uses PLP default hyperparameters for null arm settings",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createPlceLearner(plceSettings = settings)
		defaultHyperparameterCount <- 0L
		receivedHyperparameters <- list()
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeTLearnerMockTrainData(
					plpData = plpData,
					population = population
				))
			},
			createHyperparameterSettings = function() {
				defaultHyperparameterCount <<- defaultHyperparameterCount + 1L
				structure(
					.Data = list(identifier = defaultHyperparameterCount),
					class = "hyperparameterSettings"
				)
			},
			fitPlp = function(
				trainData,
				modelSettings,
				hyperparameterSettings,
				analysisId,
				analysisPath
			) {
				receivedHyperparameters[[length(receivedHyperparameters) + 1L]] <<-
					hyperparameterSettings
				structure(list(), class = "plpModel")
			},
			savePlpModel = function(plpModel, dirPath) {
				dir.create(path = dirPath, recursive = TRUE)
				dirPath
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "t-learner-default-hyperparameters-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

		learner$fit(data = plceData, outputDirectory = outputDirectory)

		testthat::expect_identical(
			object = defaultHyperparameterCount,
			expected = 2L
		)
		testthat::expect_identical(
			object = vapply(
				receivedHyperparameters,
				FUN = function(hyperparameters) hyperparameters$identifier,
				FUN.VALUE = integer(1)
			),
			expected = c(1L, 2L)
		)
	}
)

testthat::test_that(
	desc = "TLearner accepts empty output directories and rejects populated ones",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createPlceLearner(plceSettings = settings)
		fitCount <- 0L
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeTLearnerMockTrainData(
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
				dir.create(path = dirPath, recursive = TRUE)
				dirPath
			},
			.package = "PatientLevelPrediction"
		)
		emptyDirectory <- tempfile(pattern = "t-learner-empty-")
		dir.create(path = emptyDirectory)
		withr::defer(expr = unlink(emptyDirectory, recursive = TRUE))

		testthat::expect_error(
			object = learner$fit(
				data = plceData,
				outputDirectory = emptyDirectory
			),
			NA
		)
		testthat::expect_identical(object = fitCount, expected = 2L)
		populatedDirectory <- tempfile(pattern = "t-learner-populated-")
		dir.create(path = populatedDirectory)
		file.create(file.path(populatedDirectory, "existing-file"))
		withr::defer(expr = unlink(populatedDirectory, recursive = TRUE))

		testthat::expect_error(
			object = learner$fit(
				data = plceData,
				outputDirectory = populatedDirectory
			),
			regexp = "outputDirectory must be empty"
		)
		testthat::expect_identical(object = fitCount, expected = 2L)
	}
)

testthat::test_that(
	desc = "TLearner validates each arm before fitting either model",
	code = {
		for (outcomeRowId in c(1, 3)) {
			plceData <- makeTLearnerData(outcomeRowIds = outcomeRowId)
			withr::defer(expr = Andromeda::close(plceData))
			settings <- createTLearnerSettings(
				outcomeId = 30L,
				targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
				comparatorOutcomeModelSettings = makeTLearnerModelSettings(
					identifier = "comparator"
				)
			)
			learner <- createPlceLearner(plceSettings = settings)
			fitCount <- 0L
			testthat::local_mocked_bindings(
				fitPlp = function(
					trainData,
					modelSettings,
					hyperparameterSettings,
					analysisId,
					analysisPath
				) {
					fitCount <<- fitCount + 1L
					structure(list(), class = "plpModel")
				},
				.package = "PatientLevelPrediction"
			)
			outputDirectory <- tempfile(pattern = "t-learner-invalid-arm-")
			withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

			testthat::expect_error(
				object = learner$fit(
					data = plceData,
					outputDirectory = outputDirectory
				),
				regexp = "Each treatment arm"
			)
			testthat::expect_identical(object = fitCount, expected = 0L)
		}
	}
)

testthat::test_that(
	desc = "TLearner rejects reserved treatment features before fitting",
	code = {
		collisionTypes <- c(
			"covariateId",
			"covariateReferenceId",
			"covariateReferenceAnalysisId",
			"analysisReferenceId",
			"covariateReferenceName",
			"analysisReferenceName"
		)
		for (collisionType in collisionTypes) {
			plceData <- makeTLearnerData()
			withr::defer(expr = Andromeda::close(plceData))
			addTLearnerTreatmentCollision(
				data = plceData,
				collisionType = collisionType
			)
			settings <- createTLearnerSettings(
				outcomeId = 30L,
				targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
				comparatorOutcomeModelSettings = makeTLearnerModelSettings(
					identifier = "comparator"
				)
			)
			learner <- createPlceLearner(plceSettings = settings)
			fitCount <- 0L
			testthat::local_mocked_bindings(
				fitPlp = function(
					trainData,
					modelSettings,
					hyperparameterSettings,
					analysisId,
					analysisPath
				) {
					fitCount <<- fitCount + 1L
					structure(list(), class = "plpModel")
				},
				.package = "PatientLevelPrediction"
			)
			outputDirectory <- tempfile(pattern = "t-learner-treatment-")
			withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

			testthat::expect_error(
				object = learner$fit(
					data = plceData,
					outputDirectory = outputDirectory
				),
				regexp = "Treatment covariate metadata"
			)
			testthat::expect_identical(object = fitCount, expected = 0L)
		}
	}
)

testthat::test_that(
	desc = "TLearner preserves fitted state after failures",
	code = {
		failureStages <- c(
			"targetFit",
			"comparatorFit",
			"targetSave",
			"comparatorSave"
		)
		for (failureStage in failureStages) {
			plceData <- makeTLearnerData()
			withr::defer(expr = Andromeda::close(plceData))
			settings <- createTLearnerSettings(
				outcomeId = 30L,
				targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
				comparatorOutcomeModelSettings = makeTLearnerModelSettings(
					identifier = "comparator"
				)
			)
			learner <- createPlceLearner(plceSettings = settings)
			fitCount <- 0L
			saveCount <- 0L
			events <- character()
			testthat::local_mocked_bindings(
				logPlceEvent = function(level, event, fields) {
					events <<- c(events, event)
				},
				.package = "PatientLevelCausalEffect"
			)
			testthat::local_mocked_bindings(
				splitData = function(plpData, population, splitSettings) {
					list(Train = makeTLearnerMockTrainData(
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
					if (
						(failureStage == "targetFit" && fitCount == 1L) ||
							(failureStage == "comparatorFit" && fitCount == 2L)
					) {
						rlang::abort("simulated fitting failure")
					}
					structure(list(id = fitCount), class = "plpModel")
				},
				savePlpModel = function(plpModel, dirPath) {
					saveCount <<- saveCount + 1L
					if (
						(failureStage == "targetSave" && saveCount == 1L) ||
							(failureStage == "comparatorSave" && saveCount == 2L)
					) {
						rlang::abort("simulated saving failure")
					}
					dir.create(path = dirPath, recursive = TRUE)
					dirPath
				},
				.package = "PatientLevelPrediction"
			)
			outputDirectory <- tempfile(pattern = "t-learner-failure-")
			withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

			testthat::expect_error(
				object = learner$fit(
					data = plceData,
					outputDirectory = outputDirectory
				),
				regexp = "simulated"
			)
			testthat::expect_false(object = learner$isFitted())
			testthat::expect_true(object = "t_learner.fit.failed" %in% events)
		}
	}
)

testthat::test_that(
	desc = "TLearner retains its previous models after a failed refit",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(identifier = "comparator")
		)
		learner <- createPlceLearner(plceSettings = settings)
		fitCount <- 0L
		saveCount <- 0L
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeTLearnerMockTrainData(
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
				if (saveCount == 4L) {
					rlang::abort("simulated refit saving failure")
				}
				dir.create(path = dirPath, recursive = TRUE)
				dirPath
			},
			.package = "PatientLevelPrediction"
		)
		firstDirectory <- tempfile(pattern = "t-learner-first-")
		secondDirectory <- tempfile(pattern = "t-learner-second-")
		withr::defer(expr = unlink(firstDirectory, recursive = TRUE))
		withr::defer(expr = unlink(secondDirectory, recursive = TRUE))

		learner$fit(data = plceData, outputDirectory = firstDirectory)
		privateState <- learner$.__enclos_env__$private
		firstTargetOutcomeModel <- privateState$targetOutcomeModel
		firstComparatorOutcomeModel <- privateState$comparatorOutcomeModel
		firstTargetModel <- privateState$targetFittedModel
		firstComparatorModel <- privateState$comparatorFittedModel
		firstModels <- learner$getModel()
		testthat::expect_error(
			object = learner$fit(
				data = plceData,
				outputDirectory = secondDirectory
			),
			regexp = "simulated refit saving failure"
		)
		testthat::expect_true(object = learner$isFitted())
		testthat::expect_identical(
			object = privateState$targetOutcomeModel,
			expected = firstTargetOutcomeModel
		)
		testthat::expect_identical(
			object = privateState$comparatorOutcomeModel,
			expected = firstComparatorOutcomeModel
		)
		testthat::expect_identical(
			object = privateState$targetFittedModel,
			expected = firstTargetModel
		)
		testthat::expect_identical(
			object = privateState$comparatorFittedModel,
			expected = firstComparatorModel
		)
		testthat::expect_identical(
			object = learner$getModel(),
			expected = firstModels
		)
	}
)

testthat::test_that(
	desc = "TLearner preserves primary fitting errors when logging fails",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createPlceLearner(plceSettings = settings)
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				rlang::abort("simulated logging failure")
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeTLearnerMockTrainData(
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
				rlang::abort("simulated fitting failure")
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "t-learner-logging-failure-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

		testthat::expect_error(
			object = learner$fit(
				data = plceData,
				outputDirectory = outputDirectory
			),
			regexp = "simulated fitting failure"
		)
		testthat::expect_false(object = learner$isFitted())
	}
)

testthat::test_that(
	desc = "TLearner fitting is unaffected by logging failures",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createPlceLearner(plceSettings = settings)
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				rlang::abort("simulated logging failure")
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeTLearnerMockTrainData(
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
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "t-learner-logging-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))

		testthat::expect_silent(learner$fit(
			data = plceData,
			outputDirectory = outputDirectory
		))
		testthat::expect_true(object = learner$isFitted())
	}
)

testthat::test_that(
	desc = "TLearner predicts both arms in requested order without mutation",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		unfittedLearner <- createPlceLearner(plceSettings = settings)
		predictionPopulation <- data.frame(
			rowId = c(4, 1),
			unused = c("a", "b")
		)
		testthat::expect_error(
			object = unfittedLearner$predict(
				data = plceData,
				population = predictionPopulation
			),
			regexp = "Call fit"
		)
		learner <- createPlceLearner(plceSettings = settings)
		comparatorCalls <- list()
		targetCalls <- list()
		events <- character()
		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		originalCovariateRef <- PatientLevelCausalEffect:::collectTable(plceData$covariateRef)
		originalAnalysisRef <- PatientLevelCausalEffect:::collectTable(plceData$analysisRef)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(plceData@outcomes)
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "PatientLevelCausalEffect"
		)
		configureTLearnerForPrediction(
			learner = learner,
			comparatorPredictRisk = function(data, population) {
				comparatorCalls[[length(comparatorCalls) + 1L]] <<- list(
					data = data,
					population = population,
					covariateIds = PatientLevelCausalEffect:::collectTable(data$covariates)$covariateId
				)
				c(0.30, 0.10)
			},
			targetPredictRisk = function(data, population) {
				targetCalls[[length(targetCalls) + 1L]] <<- list(
					data = data,
					population = population,
					covariateIds = PatientLevelCausalEffect:::collectTable(data$covariates)$covariateId
				)
				c(0.20, 0.25)
			}
		)
		privateState <- learner$.__enclos_env__$private
		fittedState <- list(
			targetOutcomeModel = privateState$targetOutcomeModel,
			comparatorOutcomeModel = privateState$comparatorOutcomeModel,
			targetFittedModel = privateState$targetFittedModel,
			comparatorFittedModel = privateState$comparatorFittedModel
		)

		result <- learner$predict(
			data = plceData,
			population = predictionPopulation
		)

		testthat::expect_s3_class(object = result, class = "data.frame")
		testthat::expect_identical(
			object = names(result),
			expected = c("rowId", "mu0", "mu1", "plce")
		)
		testthat::expect_equal(
			object = result,
			expected = data.frame(
				rowId = c(4, 1),
				mu0 = c(0.30, 0.10),
				mu1 = c(0.20, 0.25),
				plce = c(0.10, -0.15)
			)
		)
		testthat::expect_length(object = comparatorCalls, n = 1L)
		testthat::expect_length(object = targetCalls, n = 1L)
		for (call in c(comparatorCalls, targetCalls)) {
			testthat::expect_identical(object = call$data, expected = plceData)
			testthat::expect_identical(
				object = call$population,
				expected = predictionPopulation
			)
			testthat::expect_identical(
				object = call$population$rowId,
				expected = c(4, 1)
			)
			testthat::expect_false(object = 999 %in% call$covariateIds)
		}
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
			expected = originalCovariateRef
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$analysisRef),
			expected = originalAnalysisRef
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@outcomes),
			expected = originalOutcomes
		)
		testthat::expect_identical(
			object = predictionPopulation,
			expected = data.frame(rowId = c(4, 1), unused = c("a", "b"))
		)
		testthat::expect_identical(
			object = list(
				targetOutcomeModel = privateState$targetOutcomeModel,
				comparatorOutcomeModel = privateState$comparatorOutcomeModel,
				targetFittedModel = privateState$targetFittedModel,
				comparatorFittedModel = privateState$comparatorFittedModel
			),
			expected = fittedState
		)
		testthat::expect_true(object = all(c(
			"t_learner.predict.started",
			"t_learner.predict.completed"
		) %in% events))
	}
)

testthat::test_that(
	desc = "TLearner rejects invalid prediction inputs before invoking models",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createPlceLearner(plceSettings = settings)
		comparatorCallCount <- 0L
		targetCallCount <- 0L
		configureTLearnerForPrediction(
			learner = learner,
			comparatorPredictRisk = function(data, population) {
				comparatorCallCount <<- comparatorCallCount + 1L
				c(0.2, 0.3)
			},
			targetPredictRisk = function(data, population) {
				targetCallCount <<- targetCallCount + 1L
				c(0.1, 0.2)
			}
		)
		invalidPopulations <- list(
			missingRowId = data.frame(other = 1),
			empty = data.frame(rowId = numeric()),
			missing = data.frame(rowId = c(1, NA_real_)),
			duplicated = data.frame(rowId = c(1, 1)),
			fractional = data.frame(rowId = 1.5),
			nonFinite = data.frame(rowId = Inf),
			unmatched = data.frame(rowId = 99)
		)
		for (invalidPopulation in invalidPopulations) {
			testthat::expect_error(
				object = learner$predict(
					data = plceData,
					population = invalidPopulation
				),
				regexp = "rowId|population"
			)
		}
		testthat::expect_identical(object = comparatorCallCount, expected = 0L)
		testthat::expect_identical(object = targetCallCount, expected = 0L)
		invalidData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(invalidData))
		invalidDataPopulation <- PatientLevelCausalEffect:::collectTable(invalidData@population)
		invalidDataPopulation$treatment[1] <- 2L
		invalidData@population <- invalidDataPopulation
		testthat::expect_error(
			object = learner$predict(
				data = invalidData,
				population = data.frame(rowId = c(1, 4))
			),
			regexp = "treatment"
		)
		closedData <- makeTLearnerData()
		Andromeda::close(closedData)
		testthat::expect_error(
			object = learner$predict(
				data = closedData,
				population = data.frame(rowId = c(1, 4))
			)
		)
		testthat::expect_identical(object = comparatorCallCount, expected = 0L)
		testthat::expect_identical(object = targetCallCount, expected = 0L)
	}
)

testthat::test_that(
	desc = "TLearner prediction uses fitted model schemas and ordered risks",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createPlceLearner(plceSettings = settings)
		fitCount <- 0L
		predictionCalls <- integer()
		testthat::local_mocked_bindings(
			splitData = function(plpData, population, splitSettings) {
				list(Train = makeTLearnerMockTrainData(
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
				dir.create(path = dirPath, recursive = TRUE)
				file.create(file.path(dirPath, "mock-model"))
				dirPath
			},
			predictPlp = function(plpModel, plpData, population, timepoint) {
				predictionCalls <<- c(predictionCalls, plpModel$id)
				values <- if (plpModel$id == 1L) {
					c("4" = 0.20, "1" = 0.25)
				} else {
					c("4" = 0.30, "1" = 0.10)
				}
				returnedRowIds <- rev(population$rowId)
				data.frame(
					rowId = returnedRowIds,
					value = unname(values[as.character(returnedRowIds)])
				)
			},
			.package = "PatientLevelPrediction"
		)
		outputDirectory <- tempfile(pattern = "t-learner-prediction-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)

		result <- learner$predict(
			data = plceData,
			population = data.frame(rowId = c(4, 1), unused = c("a", "b"))
		)

		testthat::expect_true(object = learner$isFitted())
		testthat::expect_equal(
			object = result,
			expected = data.frame(
				rowId = c(4, 1),
				mu0 = c(0.30, 0.10),
				mu1 = c(0.20, 0.25),
				plce = c(0.10, -0.15)
			)
		)
		testthat::expect_identical(object = predictionCalls, expected = c(2L, 1L))
		extendedData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(extendedData))
		extendedCovariates <- PatientLevelCausalEffect:::collectTable(
			extendedData$covariates
		)
		extraCovariates <- extendedCovariates
		extraCovariates$covariateId <- rep.int(102, times = nrow(extraCovariates))
		extraCovariates$covariateValue <- c(2, 3, 4, 5)
		combinedCovariates <- rbind(
			extendedCovariates,
			extraCovariates
		)
		extendedData[["covariates"]] <- combinedCovariates
		extendedReference <- PatientLevelCausalEffect:::collectTable(
			extendedData$covariateRef
		)
		extendedData[["covariateRef"]] <- rbind(
			extendedReference,
			data.frame(
				covariateId = 102,
				covariateName = "Covariate 102",
				analysisId = 2,
				conceptId = 0
			)
		)
		extendedResult <- learner$predict(
			data = extendedData,
			population = data.frame(rowId = c(4, 1))
		)
		testthat::expect_equal(object = extendedResult, expected = result)
		testthat::expect_identical(
			object = extendedResult$rowId,
			expected = c(4, 1)
		)
		testthat::expect_identical(
			object = predictionCalls,
			expected = c(2L, 1L, 2L, 1L)
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(extendedData$covariates),
			expected = combinedCovariates
		)
	}
)

testthat::test_that(
	desc = "TLearner rejects invalid probabilities and preserves primary outcomes",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		invalidPredictions <- list(
			wrongLength = 0.2,
			nonNumeric = c("0.2", "0.3"),
			missing = c(0.2, NA_real_),
			nonFinite = c(0.2, Inf),
			belowRange = c(-0.1, 0.2),
			aboveRange = c(0.2, 1.1)
		)
		for (invalidPrediction in invalidPredictions) {
			learner <- createPlceLearner(plceSettings = settings)
			targetCallCount <- 0L
			configureTLearnerForPrediction(
				learner = learner,
				comparatorPredictRisk = function(data, population) invalidPrediction,
				targetPredictRisk = function(data, population) {
					targetCallCount <<- targetCallCount + 1L
					c(0.1, 0.2)
				}
			)
			testthat::expect_error(
				object = learner$predict(
					data = plceData,
					population = data.frame(rowId = c(4, 1))
				),
				regexp = "mu0 and mu1"
			)
			testthat::expect_identical(object = targetCallCount, expected = 1L)
		}
		targetInvalidLearner <- createPlceLearner(plceSettings = settings)
		configureTLearnerForPrediction(
			learner = targetInvalidLearner,
			comparatorPredictRisk = function(data, population) c(0.2, 0.3),
			targetPredictRisk = function(data, population) c(0.1, Inf)
		)
		testthat::expect_error(
			object = targetInvalidLearner$predict(
				data = plceData,
				population = data.frame(rowId = c(4, 1))
			),
			regexp = "mu0 and mu1"
		)
		learner <- createPlceLearner(plceSettings = settings)
		targetOutcomeModel <- list(
			predictRisk = function(data, population) {
				rlang::abort("simulated target prediction failure")
			}
		)
		configureTLearnerForPrediction(
			learner = learner,
			comparatorPredictRisk = function(data, population) c(0.2, 0.3),
			targetPredictRisk = targetOutcomeModel$predictRisk
		)
		privateState <- learner$.__enclos_env__$private
		fittedState <- list(
			targetOutcomeModel = privateState$targetOutcomeModel,
			comparatorOutcomeModel = privateState$comparatorOutcomeModel,
			targetFittedModel = privateState$targetFittedModel,
			comparatorFittedModel = privateState$comparatorFittedModel
		)
		workingLearner <- createPlceLearner(plceSettings = settings)
		configureTLearnerForPrediction(
			learner = workingLearner,
			comparatorPredictRisk = function(data, population) c(0.3, 0.1),
			targetPredictRisk = function(data, population) c(0.2, 0.25)
		)
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				rlang::abort("simulated logging failure")
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::expect_error(
			object = learner$predict(
				data = plceData,
				population = data.frame(rowId = c(4, 1))
			),
			regexp = "simulated target prediction failure"
		)
		testthat::expect_identical(
			object = list(
				targetOutcomeModel = privateState$targetOutcomeModel,
				comparatorOutcomeModel = privateState$comparatorOutcomeModel,
				targetFittedModel = privateState$targetFittedModel,
				comparatorFittedModel = privateState$comparatorFittedModel
			),
			expected = fittedState
		)
		testthat::expect_silent(
			workingResult <- workingLearner$predict(
				data = plceData,
				population = data.frame(rowId = c(4, 1))
			)
		)
		testthat::expect_equal(
			object = workingResult,
			expected = data.frame(
				rowId = c(4, 1),
				mu0 = c(0.3, 0.1),
				mu1 = c(0.2, 0.25),
				plce = c(0.1, -0.15)
			)
		)
	}
)

testthat::test_that(
	desc = "TLearner preserves inputs and state after model prediction failures",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		predictionPopulation <- data.frame(
			rowId = c(4, 1),
			unused = c("a", "b")
		)
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createPlceLearner(plceSettings = settings)
		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		originalCovariateRef <- PatientLevelCausalEffect:::collectTable(plceData$covariateRef)
		originalAnalysisRef <- PatientLevelCausalEffect:::collectTable(plceData$analysisRef)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(plceData@outcomes)
		events <- character()
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "PatientLevelCausalEffect"
		)
		configureTLearnerForPrediction(
			learner = learner,
			comparatorPredictRisk = function(data, population) c(0.2, 0.3),
			targetPredictRisk = function(data, population) {
				rlang::abort("simulated target prediction failure")
			}
		)
		privateState <- learner$.__enclos_env__$private
		fittedState <- list(
			targetOutcomeModel = privateState$targetOutcomeModel,
			comparatorOutcomeModel = privateState$comparatorOutcomeModel,
			targetFittedModel = privateState$targetFittedModel,
			comparatorFittedModel = privateState$comparatorFittedModel
		)

		testthat::expect_error(
			object = learner$predict(
				data = plceData,
				population = predictionPopulation
			),
			regexp = "simulated target prediction failure"
		)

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
			expected = originalCovariateRef
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$analysisRef),
			expected = originalAnalysisRef
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@outcomes),
			expected = originalOutcomes
		)
		testthat::expect_identical(
			object = predictionPopulation,
			expected = data.frame(rowId = c(4, 1), unused = c("a", "b"))
		)
		testthat::expect_identical(
			object = list(
				targetOutcomeModel = privateState$targetOutcomeModel,
				comparatorOutcomeModel = privateState$comparatorOutcomeModel,
				targetFittedModel = privateState$targetFittedModel,
				comparatorFittedModel = privateState$comparatorFittedModel
			),
			expected = fittedState
		)
		testthat::expect_true(object = all(c(
			"t_learner.predict.started",
			"t_learner.predict.failed"
		) %in% events))
		testthat::expect_false(
			object = "t_learner.predict.completed" %in% events
		)

		comparatorFailureLearner <- createPlceLearner(plceSettings = settings)
		targetCallCount <- 0L
		configureTLearnerForPrediction(
			learner = comparatorFailureLearner,
			comparatorPredictRisk = function(data, population) {
				rlang::abort("simulated comparator prediction failure")
			},
			targetPredictRisk = function(data, population) {
				targetCallCount <<- targetCallCount + 1L
				c(0.1, 0.2)
			}
		)
		testthat::expect_error(
			object = comparatorFailureLearner$predict(
				data = plceData,
				population = predictionPopulation
			),
			regexp = "simulated comparator prediction failure"
		)
		testthat::expect_identical(object = targetCallCount, expected = 0L)
	}
)

testthat::test_that(
	desc = "TLearner outcome adapters receive no treatment exemption",
	code = {
		plceData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(plceData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorOutcomeModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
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
					}
				)
			},
			.package = "PatientLevelCausalEffect"
		)
		learner <- createPlceLearner(plceSettings = settings)
		outputDirectory <- tempfile(pattern = "t-learner-dispatch-")
		withr::defer(expr = unlink(outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)

		testthat::expect_true(object = learner$isFitted())
		testthat::expect_length(object = calls, n = 2L)
		testthat::expect_identical(
			object = lapply(calls, `[[`, "outcomeModelSettings"),
			expected = list(
				settings$targetOutcomeModelSettings,
				settings$comparatorOutcomeModelSettings
			)
		)
		testthat::expect_true(object = all(vapply(
			X = calls,
			FUN = function(call) is.null(call$treatmentCovariateId),
			FUN.VALUE = logical(1L)
		)))
	}
)
