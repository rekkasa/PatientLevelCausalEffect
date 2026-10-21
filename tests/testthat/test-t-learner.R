makeTLearnerModelSettings <- function(identifier) {
	structure(
		.Data = list(
			param = list(),
			settings = list(modelType = "binary", identifier = identifier)
		),
		class = "modelSettings"
	)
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

makeTLearnerMockTrainData <- function(plpData, population) {
	list(
		covariateData = plpData$covariateData,
		labels = population,
		folds = data.frame(rowId = population$rowId, index = 1L)
	)
}

addTLearnerTreatmentCollision <- function(data, collisionType) {
	if (collisionType == "covariateId") {
		covariates <- OmopCate:::collectTable(data$covariates)
		covariates$covariateId[1] <- 999
		data$covariates <- covariates
	} else if (collisionType == "covariateReferenceId") {
		covariateRef <- OmopCate:::collectTable(data$covariateRef)
		covariateRef$covariateId[1] <- 999
		data$covariateRef <- covariateRef
	} else if (collisionType == "covariateReferenceAnalysisId") {
		covariateRef <- OmopCate:::collectTable(data$covariateRef)
		covariateRef$analysisId[1] <- 999
		data$covariateRef <- covariateRef
	} else if (collisionType == "analysisReferenceId") {
		analysisRef <- OmopCate:::collectTable(data$analysisRef)
		analysisRef$analysisId[1] <- 999
		data$analysisRef <- analysisRef
	} else if (collisionType == "covariateReferenceName") {
		covariateRef <- OmopCate:::collectTable(data$covariateRef)
		covariateRef$covariateName[1] <- "Treatment"
		data$covariateRef <- covariateRef
	} else if (collisionType == "analysisReferenceName") {
		analysisRef <- OmopCate:::collectTable(data$analysisRef)
		analysisRef$analysisName[1] <- "Treatment"
		data$analysisRef <- analysisRef
	}
	data
}

testthat::test_that(
	desc = "TLearner fits and saves independent arm-specific models",
	code = {
		cateData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(cateData))
		originalPopulation <- OmopCate:::collectTable(cateData@population)
		originalCovariates <- OmopCate:::collectTable(cateData$covariates)
		originalCovariateRef <- OmopCate:::collectTable(cateData$covariateRef)
		originalAnalysisRef <- OmopCate:::collectTable(cateData$analysisRef)
		originalOutcomes <- OmopCate:::collectTable(cateData@outcomes)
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
			targetModelSettings = targetModelSettings,
			comparatorModelSettings = comparatorModelSettings,
			targetHyperParameterSettings = targetHyperparameters,
			comparatorHyperParameterSettings = comparatorHyperparameters
		)
		learner <- createCateLearner(cateSettings = settings)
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
			logCateEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "OmopCate"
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
			data = cateData,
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
			expected = list(targetModelSettings, comparatorModelSettings)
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
			object = OmopCate:::collectTable(cateData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = OmopCate:::collectTable(cateData$covariates),
			expected = originalCovariates
		)
		testthat::expect_identical(
			object = OmopCate:::collectTable(cateData$covariateRef),
			expected = originalCovariateRef
		)
		testthat::expect_identical(
			object = OmopCate:::collectTable(cateData$analysisRef),
			expected = originalAnalysisRef
		)
		testthat::expect_identical(
			object = OmopCate:::collectTable(cateData@outcomes),
			expected = originalOutcomes
		)
		testthat::expect_silent(object = dplyr::collect(cateData$covariates))
		testthat::expect_silent(object = dplyr::collect(cateData$covariateRef))
		testthat::expect_silent(object = dplyr::collect(cateData$analysisRef))
		testthat::expect_true(object = all(c(
			"t_learner.fit.started",
			"t_learner.fit.completed"
		) %in% events))
	}
)

testthat::test_that(
	desc = "TLearner uses PLP default hyperparameters for null arm settings",
	code = {
		cateData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(cateData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createCateLearner(cateSettings = settings)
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

		learner$fit(data = cateData, outputDirectory = outputDirectory)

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
		cateData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(cateData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createCateLearner(cateSettings = settings)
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
				data = cateData,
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
				data = cateData,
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
			cateData <- makeTLearnerData(outcomeRowIds = outcomeRowId)
			withr::defer(expr = Andromeda::close(cateData))
			settings <- createTLearnerSettings(
				outcomeId = 30L,
				targetModelSettings = makeTLearnerModelSettings(identifier = "target"),
				comparatorModelSettings = makeTLearnerModelSettings(
					identifier = "comparator"
				)
			)
			learner <- createCateLearner(cateSettings = settings)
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
					data = cateData,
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
			cateData <- makeTLearnerData()
			withr::defer(expr = Andromeda::close(cateData))
			addTLearnerTreatmentCollision(
				data = cateData,
				collisionType = collisionType
			)
			settings <- createTLearnerSettings(
				outcomeId = 30L,
				targetModelSettings = makeTLearnerModelSettings(identifier = "target"),
				comparatorModelSettings = makeTLearnerModelSettings(
					identifier = "comparator"
				)
			)
			learner <- createCateLearner(cateSettings = settings)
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
					data = cateData,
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
			cateData <- makeTLearnerData()
			withr::defer(expr = Andromeda::close(cateData))
			settings <- createTLearnerSettings(
				outcomeId = 30L,
				targetModelSettings = makeTLearnerModelSettings(identifier = "target"),
				comparatorModelSettings = makeTLearnerModelSettings(
					identifier = "comparator"
				)
			)
			learner <- createCateLearner(cateSettings = settings)
			fitCount <- 0L
			saveCount <- 0L
			events <- character()
			testthat::local_mocked_bindings(
				logCateEvent = function(level, event, fields) {
					events <<- c(events, event)
				},
				.package = "OmopCate"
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
					data = cateData,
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
		cateData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(cateData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorModelSettings = makeTLearnerModelSettings(identifier = "comparator")
		)
		learner <- createCateLearner(cateSettings = settings)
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

		learner$fit(data = cateData, outputDirectory = firstDirectory)
		privateState <- learner$.__enclos_env__$private
		firstTargetOutcomeModel <- privateState$targetOutcomeModel
		firstComparatorOutcomeModel <- privateState$comparatorOutcomeModel
		firstTargetModel <- privateState$targetPlpModel
		firstComparatorModel <- privateState$comparatorPlpModel
		firstModels <- learner$getModel()
		testthat::expect_error(
			object = learner$fit(
				data = cateData,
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
			object = privateState$targetPlpModel,
			expected = firstTargetModel
		)
		testthat::expect_identical(
			object = privateState$comparatorPlpModel,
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
		cateData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(cateData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createCateLearner(cateSettings = settings)
		testthat::local_mocked_bindings(
			logCateEvent = function(level, event, fields) {
				rlang::abort("simulated logging failure")
			},
			.package = "OmopCate"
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
				data = cateData,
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
		cateData <- makeTLearnerData()
		withr::defer(expr = Andromeda::close(cateData))
		settings <- createTLearnerSettings(
			outcomeId = 30L,
			targetModelSettings = makeTLearnerModelSettings(identifier = "target"),
			comparatorModelSettings = makeTLearnerModelSettings(
				identifier = "comparator"
			)
		)
		learner <- createCateLearner(cateSettings = settings)
		testthat::local_mocked_bindings(
			logCateEvent = function(level, event, fields) {
				rlang::abort("simulated logging failure")
			},
			.package = "OmopCate"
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
			data = cateData,
			outputDirectory = outputDirectory
		))
		testthat::expect_true(object = learner$isFitted())
	}
)
