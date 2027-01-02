makeXLearnerTestData <- function() {
	rowIds <- c(5, 1, 6, 2, 7, 3, 8, 4)
	treatment <- c(rep.int(1L, times = 4L), rep.int(0L, times = 4L))
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateData$covariates <- data.frame(
		rowId = rep.int(rowIds, times = 2L),
		covariateId = rep(x = c(101L, 102L), each = length(rowIds)),
		covariateValue = c(rowIds / 10, rev(rowIds) / 10),
		stringsAsFactors = FALSE
	)
	covariateData$covariateRef <- data.frame(
		covariateId = c(101L, 102L),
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
		subjectId = rowIds + 1000L,
		treatment = treatment,
		cohortDefinitionId = ifelse(
			test = treatment == 1L,
			yes = 10L,
			no = 20L
		),
		indexDate = as.Date(rep.int("2020-01-01", times = length(rowIds))),
		cohortEndDate = as.Date(rep.int("2020-01-20", times = length(rowIds))),
		observationPeriodStartDate = as.Date(
			rep.int("2019-01-01", times = length(rowIds))
		),
		observationPeriodEndDate = as.Date(
			rep.int("2020-01-31", times = length(rowIds))
		),
		followUpEndDate = as.Date(rep.int("2020-01-20", times = length(rowIds))),
		stringsAsFactors = FALSE
	)
	outcomes <- data.frame(
		rowId = c(5, 1, 7, 3),
		outcomeId = rep.int(30L, times = 4L),
		outcomeDate = as.Date(rep.int("2020-01-06", times = 4L)),
		daysToEvent = rep.int(5L, times = 4L),
		stringsAsFactors = FALSE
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

makeXLearnerIntegrationData <- function(rowsPerArm = 100L) {
	totalRows <- rowsPerArm * 2L
	# Interleave target/comparator and permute row IDs so order is non-sorted.
	rowIds <- as.numeric(withr::with_seed(seed = 42L, code = sample.int(n = totalRows)))
	treatment <- rep(x = c(1L, 0L), times = rowsPerArm)
	feature101 <- round(
		withr::with_seed(seed = 123L, code = stats::rnorm(n = totalRows, mean = 0, sd = 0.7)),
		digits = 3L
	)
	feature102 <- round(
		withr::with_seed(seed = 456L, code = stats::rnorm(n = totalRows, mean = 0, sd = 0.7)) +
			0.6 * (treatment - 0.5),
		digits = 3L
	)
	linearPredictor <- ifelse(
		test = treatment == 1L,
		yes = -0.1 + 0.7 * feature101 - 0.2 * feature102,
		no = 0.1 - 0.3 * feature101 + 0.6 * feature102
	)
	outcomeCount <- withr::with_seed(
		seed = 789L,
		code = stats::rbinom(
			n = totalRows,
			size = 1L,
			prob = stats::plogis(linearPredictor)
		)
	)
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateData$covariates <- data.frame(
		rowId = rep.int(rowIds, times = 2L),
		covariateId = rep(x = c(101L, 102L), each = totalRows),
		covariateValue = c(feature101, feature102),
		stringsAsFactors = FALSE
	)
	covariateData$covariateRef <- data.frame(
		covariateId = c(101L, 102L),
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
		subjectId = rowIds + 1000L,
		treatment = treatment,
		cohortDefinitionId = ifelse(
			test = treatment == 1L,
			yes = 10L,
			no = 20L
		),
		indexDate = as.Date(rep.int("2020-01-01", times = totalRows)),
		cohortEndDate = as.Date(rep.int("2020-01-20", times = totalRows)),
		observationPeriodStartDate = as.Date(
			rep.int("2019-01-01", times = totalRows)
		),
		observationPeriodEndDate = as.Date(
			rep.int("2020-01-31", times = totalRows)
		),
		followUpEndDate = as.Date(rep.int("2020-01-20", times = totalRows)),
		stringsAsFactors = FALSE
	)
	outcomeRowIds <- rowIds[outcomeCount == 1L]
	outcomes <- data.frame(
		rowId = outcomeRowIds,
		outcomeId = rep.int(30L, times = length(outcomeRowIds)),
		outcomeDate = as.Date(rep.int("2020-01-06", times = length(outcomeRowIds))),
		daysToEvent = rep.int(5L, times = length(outcomeRowIds)),
		stringsAsFactors = FALSE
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

makeXLearnerTestSettings <- function() {
	outcomeModelSettings <- createPlpOutcomeModelSettings(
		modelSettings = PatientLevelPrediction::setLassoLogisticRegression(seed = 1L)
	)
	metaModelSettings <- createLinearRegressionMetaModelSettings(
		prior = Cyclops::createPrior(
			priorType = "laplace",
			variance = 1,
			useCrossValidation = FALSE
		)
	)
	createXLearnerSettings(
		outcomeId = 30L,
		targetOutcomeModelSettings = outcomeModelSettings,
		comparatorOutcomeModelSettings = outcomeModelSettings,
		weightsModelSettings = outcomeModelSettings,
		targetMetaModelSettings = metaModelSettings,
		comparatorMetaModelSettings = metaModelSettings
	)
}

makeXLearnerTestState <- function(failureStage = NULL, logFails = FALSE) {
	state <- new.env(parent = emptyenv())
	state$failureStage <- failureStage
	state$logFails <- logFails
	state$factoryCalls <- list()
	state$factoryTreatmentIds <- list()
	state$outcomeCalls <- list()
	state$weightsCalls <- list()
	state$pseudoCalls <- list()
	state$metaCalls <- list()
	state$predictionCalls <- list()
	state$rawModels <- list()
	state$events <- list()
	state$runNumber <- 0L
	state$metaCount <- 0L
	state$predictionValues <- list(
		comparatorMeta = c(0.2, -0.4),
		targetMeta = c(0.1, -0.2),
		weights = c(0.75, 0.25)
	)
	state$predictionFailure <- NULL
	state
}

resetXLearnerTestState <- function(state, failureStage = NULL) {
	state$failureStage <- failureStage
	state$factoryCalls <- list()
	state$factoryTreatmentIds <- list()
	state$outcomeCalls <- list()
	state$weightsCalls <- list()
	state$pseudoCalls <- list()
	state$metaCalls <- list()
	state$predictionCalls <- list()
	state$rawModels <- list()
	state$events <- list()
	state$runNumber <- 0L
	state$metaCount <- 0L
	state$predictionValues <- list(
		comparatorMeta = c(0.2, -0.4),
		targetMeta = c(0.1, -0.2),
		weights = c(0.75, 0.25)
	)
	state$predictionFailure <- NULL
	invisible(state)
}

predictXLearnerTestComponent <- function(component, data, population, state) {
	state$predictionCalls[[length(state$predictionCalls) + 1L]] <- list(
		component = component,
		data = data,
		population = population
	)
	if (identical(state$predictionFailure, component)) {
		rlang::abort(
			message = stringr::str_c(
				"simulated ", component, " prediction failure"
			)
		)
	}
	state$predictionValues[[component]]
}

makeXLearnerTestAdapter <- function(component, state) {
	fitted <- FALSE
	adapter <- list(
		fit = function(data, population, outputDirectory) {
			state$outcomeCalls[[length(state$outcomeCalls) + 1L]] <<- list(
				component = component,
				data = data,
				population = population,
				outputDirectory = outputDirectory
			)
			if (identical(state$failureStage, component)) {
				rlang::abort(paste("simulated", component, "failure"))
			}
			dir.create(path = outputDirectory, recursive = TRUE)
			if (identical(state$failureStage, paste0(component, "Persistence"))) {
				rlang::abort(paste("simulated", component, "persistence failure"))
			}
			file.create(file.path(outputDirectory, "mock-model"))
			state$runNumber <- state$runNumber + 1L
			rawModel <- structure(
				.Data = list(component = component, run = state$runNumber),
				class = "plpModel"
			)
			state$rawModels[[component]] <- rawModel
			fitted <<- TRUE
			rawModel
		},
		predict = function(data, population) {
			predictXLearnerTestComponent(
				component = component,
				data = data,
				population = population,
				state = state
			)
		},
		isFitted = function() fitted
	)
	class(adapter) <- "PlpOutcomeModel"
	adapter
}

mockXLearnerDependencies <- function(state) {
	testthat::local_mocked_bindings(
		createOutcomeModel = function(outcomeModelSettings, treatmentCovariateId = NULL) {
			component <- c("targetOutcome", "comparatorOutcome")[[
				length(state$factoryCalls) + 1L
			]]
			state$factoryCalls[[length(state$factoryCalls) + 1L]] <<- outcomeModelSettings
			state$factoryTreatmentIds[[length(state$factoryTreatmentIds) + 1L]] <<- list(
				treatmentCovariateId = treatmentCovariateId
			)
			makeXLearnerTestAdapter(component = component, state = state)
		},
		fitWeightsModel = function(data, settings, population, outputDirectory) {
			state$weightsCalls[[length(state$weightsCalls) + 1L]] <<- list(
				data = data,
				settings = settings,
				population = population,
				outputDirectory = outputDirectory
			)
			if (identical(state$failureStage, "weights")) {
				rlang::abort("simulated weights failure")
			}
			dir.create(path = outputDirectory, recursive = TRUE)
			if (identical(state$failureStage, "weightsPersistence")) {
				rlang::abort("simulated weights persistence failure")
			}
			weightsModel <- list(isFitted = function() TRUE)
			weightsModel$predict <- function(data, population) {
				predictXLearnerTestComponent(
					component = "weights",
					data = data,
					population = population,
					state = state
				)
			}
			class(weightsModel) <- "PlpOutcomeModel"
			state$runNumber <- state$runNumber + 1L
			fittedModel <- structure(
				.Data = list(component = "weights", run = state$runNumber),
				class = "plpModel"
			)
			state$rawModels$weights <- fittedModel
			if (identical(state$failureStage, "propensityScores")) {
				rlang::abort("simulated propensity scores failure")
			}
			propensityScores <- data.frame(
				rowId = population$rowId,
				treatment = population$treatment,
				propensityScore = rep.int(0.5, times = nrow(population)),
				stringsAsFactors = FALSE
			)
			list(
				weightsModel = weightsModel,
				fittedModel = fittedModel,
				propensityScores = propensityScores
			)
		},
		generatePseudoPopulation = function(
			data,
			outcomeId,
			targetOutcomeModel,
			comparatorOutcomeModel
		) {
			state$pseudoCalls[[length(state$pseudoCalls) + 1L]] <<- list(
				data = data,
				outcomeId = outcomeId,
				targetOutcomeModel = targetOutcomeModel,
				comparatorOutcomeModel = comparatorOutcomeModel
			)
			if (identical(state$failureStage, "pseudoPopulation")) {
				rlang::abort("simulated pseudo population failure")
			}
			population <- PatientLevelCausalEffect:::deriveTrainingPopulation(
				data = data,
				outcomeId = outcomeId
			)
			population$pseudoOutcome <- ifelse(
				test = population$treatment == 1L,
				yes = 0.25,
				no = -0.25
			)
			population
		},
		fitMetaModel = function(data, settings, population, outputDirectory) {
			state$metaCount <- state$metaCount + 1L
			component <- c("targetMeta", "comparatorMeta")[[state$metaCount]]
			state$metaCalls[[length(state$metaCalls) + 1L]] <<- list(
				component = component,
				data = data,
				settings = settings,
				population = population,
				outputDirectory = outputDirectory
			)
			if (identical(state$failureStage, component)) {
				rlang::abort(paste("simulated", component, "failure"))
			}
			dir.create(path = outputDirectory, recursive = TRUE)
			if (identical(state$failureStage, paste0(component, "Persistence"))) {
				rlang::abort(paste("simulated", component, "persistence failure"))
			}
			metaModel <- list(isFitted = function() TRUE)
			metaModel$predict <- function(data, population) {
				predictXLearnerTestComponent(
					component = component,
					data = data,
					population = population,
					state = state
				)
			}
			class(metaModel) <- "CyclopsLinearMetaModel"
			state$runNumber <- state$runNumber + 1L
			fittedModel <- structure(
				.Data = list(component = component, run = state$runNumber),
				class = "cyclopsFit"
			)
			state$rawModels[[component]] <- fittedModel
			list(metaModel = metaModel, fittedModel = fittedModel)
		},
		logPlceEvent = function(level, event, fields) {
			if (isTRUE(state$logFails)) {
				rlang::abort("simulated logging failure")
			}
			state$events[[length(state$events) + 1L]] <<- list(
				level = level,
				event = event,
				fields = fields
			)
		},
		.package = "PatientLevelCausalEffect",
		.env = parent.frame()
	)
}

testthat::test_that(
	desc = "XLearner fits five models atomically and exposes raw models",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(plceData@outcomes)
		settings <- makeXLearnerTestSettings()
		learner <- createPlceLearner(plceSettings = settings)
		state <- makeXLearnerTestState()
		mockXLearnerDependencies(state = state)
		outputDirectory <- tempfile(pattern = "x-learner-fit-")
		withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))

		testthat::expect_false(object = learner$isFitted())
		testthat::expect_error(object = learner$getModel(), regexp = "Call fit")
		result <- withVisible(learner$fit(data = plceData, outputDirectory = outputDirectory))

		testthat::expect_false(object = result$visible)
		testthat::expect_identical(object = result$value, expected = learner)
		testthat::expect_true(object = learner$isFitted())
		testthat::expect_identical(
			object = learner$getModel(),
			expected = list(
				targetOutcome = state$rawModels$targetOutcome,
				comparatorOutcome = state$rawModels$comparatorOutcome,
				weights = state$rawModels$weights,
				targetMeta = state$rawModels$targetMeta,
				comparatorMeta = state$rawModels$comparatorMeta
			)
		)
		testthat::expect_identical(
			object = state$factoryCalls,
			expected = list(
				settings$targetOutcomeModelSettings,
				settings$comparatorOutcomeModelSettings
			)
		)
		testthat::expect_length(object = state$factoryTreatmentIds, n = 2L)
		testthat::expect_true(object = all(vapply(
			X = state$factoryTreatmentIds,
			FUN = function(call) is.null(call$treatmentCovariateId),
			FUN.VALUE = logical(1L)
		)))
		testthat::expect_identical(
			object = state$outcomeCalls[[1L]]$population$rowId,
			expected = c(5, 1, 6, 2)
		)
		testthat::expect_identical(
			object = state$outcomeCalls[[2L]]$population$rowId,
			expected = c(7, 3, 8, 4)
		)
		testthat::expect_identical(
			object = state$weightsCalls[[1L]]$population$rowId,
			expected = c(5, 1, 6, 2, 7, 3, 8, 4)
		)
		testthat::expect_identical(
			object = state$weightsCalls[[1L]]$settings,
			expected = settings$weightsModelSettings
		)
		testthat::expect_identical(
			object = state$pseudoCalls[[1L]]$targetOutcomeModel,
			expected = learner$.__enclos_env__$private$targetOutcomeModel
		)
		testthat::expect_identical(
			object = state$pseudoCalls[[1L]]$comparatorOutcomeModel,
			expected = learner$.__enclos_env__$private$comparatorOutcomeModel
		)
		testthat::expect_identical(
			object = state$metaCalls[[1L]]$population$rowId,
			expected = c(5, 1, 6, 2)
		)
		testthat::expect_identical(
			object = state$metaCalls[[2L]]$population$rowId,
			expected = c(7, 3, 8, 4)
		)
		testthat::expect_identical(
			object = lapply(state$metaCalls, `[[`, "settings"),
			expected = list(
				settings$targetMetaModelSettings,
				settings$comparatorMetaModelSettings
			)
		)
		testthat::expect_identical(
			object = vapply(
				X = state$outcomeCalls,
				FUN = `[[`,
				FUN.VALUE = character(1L),
				"outputDirectory"
			),
			expected = c(
				file.path(outputDirectory, "target"),
				file.path(outputDirectory, "comparator")
			)
		)
		testthat::expect_identical(
			object = state$weightsCalls[[1L]]$outputDirectory,
			expected = file.path(outputDirectory, "weights")
		)
		testthat::expect_identical(
			object = vapply(
				X = state$metaCalls,
				FUN = `[[`,
				FUN.VALUE = character(1L),
				"outputDirectory"
			),
			expected = c(
				file.path(outputDirectory, "target-meta"),
				file.path(outputDirectory, "comparator-meta")
			)
		)
		testthat::expect_true(object = all(dir.exists(c(
			file.path(outputDirectory, "target"),
			file.path(outputDirectory, "comparator"),
			file.path(outputDirectory, "weights"),
			file.path(outputDirectory, "target-meta"),
			file.path(outputDirectory, "comparator-meta")
		))))
		testthat::expect_false(object = exists(
			x = "propensityScores",
			envir = learner$.__enclos_env__$private,
			inherits = FALSE
		))
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$covariates),
			expected = originalCovariates
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@outcomes),
			expected = originalOutcomes
		)
		eventNames <- vapply(
			X = state$events,
			FUN = `[[`,
			FUN.VALUE = character(1L),
			"event"
		)
		testthat::expect_identical(
			object = eventNames,
			expected = c("x_learner.fit.started", "x_learner.fit.completed")
		)
		privateState <- learner$.__enclos_env__$private
		privateState$weightsFittedModel <- NULL
		testthat::expect_false(object = learner$isFitted())
		testthat::expect_error(object = learner$getModel(), regexp = "Call fit")
	}
)

testthat::test_that(
	desc = "XLearner rejects core validation failures before adapter creation",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		state <- makeXLearnerTestState()
		mockXLearnerDependencies(state = state)

		plpSettings <- makeXLearnerTestSettings()
		plpSettings$weightsModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = structure(
				.Data = list(param = list(), settings = list(modelType = "survival")),
				class = "modelSettings"
			)
		)
		plpLearner <- createPlceLearner(plceSettings = plpSettings)
		plpDirectory <- tempfile(pattern = "x-learner-nonbinary-plp-")
		withr::defer(expr = unlink(x = plpDirectory, recursive = TRUE))
		testthat::expect_error(
			object = plpLearner$fit(data = plceData, outputDirectory = plpDirectory),
			regexp = "weightsModelSettings.*binary PLP"
		)
		testthat::expect_length(object = state$factoryCalls, n = 0L)
		testthat::expect_false(object = dir.exists(plpDirectory))

		invalidDataDirectory <- tempfile(pattern = "x-learner-invalid-data-")
		withr::defer(expr = unlink(x = invalidDataDirectory, recursive = TRUE))
		testthat::expect_error(
			object = createPlceLearner(plceSettings = makeXLearnerTestSettings())$fit(
				data = list(),
				outputDirectory = invalidDataDirectory
			),
			regexp = "PlceData"
		)
		testthat::expect_length(object = state$factoryCalls, n = 0L)
		testthat::expect_false(object = dir.exists(invalidDataDirectory))

		oneClassData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(oneClassData))
		oneClassData@outcomes <- PatientLevelCausalEffect:::collectTable(
			oneClassData@outcomes
		)[1L, , drop = FALSE]
		oneClassDirectory <- tempfile(pattern = "x-learner-one-class-")
		withr::defer(expr = unlink(x = oneClassDirectory, recursive = TRUE))
		testthat::expect_error(
			object = createPlceLearner(plceSettings = makeXLearnerTestSettings())$fit(
				data = oneClassData,
				outputDirectory = oneClassDirectory
			),
			regexp = "Each treatment arm"
		)
		testthat::expect_length(object = state$factoryCalls, n = 0L)

		populatedDirectory <- tempfile(pattern = "x-learner-populated-")
		dir.create(path = populatedDirectory)
		file.create(file.path(populatedDirectory, "existing-file"))
		withr::defer(expr = unlink(x = populatedDirectory, recursive = TRUE))
		testthat::expect_error(
			object = createPlceLearner(plceSettings = makeXLearnerTestSettings())$fit(
				data = plceData,
				outputDirectory = populatedDirectory
			),
			regexp = "outputDirectory must be empty"
		)
		testthat::expect_length(object = state$factoryCalls, n = 0L)
	}
)

testthat::test_that(
	desc = "XLearner fits and persists all PLP and Cyclops model components",
	code = {
		plceData <- makeXLearnerIntegrationData(rowsPerArm = 100L)
		withr::defer(expr = Andromeda::close(plceData))
		originalPopulation <- PatientLevelCausalEffect:::collectTable(
			plceData@population
		)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			plceData$covariates
		)
		originalReference <- PatientLevelCausalEffect:::collectTable(
			plceData$covariateRef
		)
		originalAnalysisRef <- PatientLevelCausalEffect:::collectTable(
			plceData$analysisRef
		)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(
			plceData@outcomes
		)
		learner <- createPlceLearner(plceSettings = makeXLearnerTestSettings())
		outputDirectory <- tempfile(pattern = "x-learner-plp-cyclops-")
		withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))

		suppressWarnings(learner$fit(data = plceData, outputDirectory = outputDirectory))

		models <- learner$getModel()
		testthat::expect_true(object = learner$isFitted())
		testthat::expect_identical(
			object = names(models),
			expected = c(
				"targetOutcome",
				"comparatorOutcome",
				"weights",
				"targetMeta",
				"comparatorMeta"
			)
		)
		testthat::expect_s3_class(object = models$targetOutcome, class = "plpModel")
		testthat::expect_s3_class(object = models$comparatorOutcome, class = "plpModel")
		testthat::expect_s3_class(object = models$weights, class = "plpModel")
		testthat::expect_s3_class(object = models$targetMeta, class = "cyclopsFit")
		testthat::expect_s3_class(object = models$comparatorMeta, class = "cyclopsFit")
		testthat::expect_true(object = all(dir.exists(c(
			file.path(outputDirectory, "target", "model"),
			file.path(outputDirectory, "comparator", "model"),
			file.path(outputDirectory, "weights", "model")
		))))
		testthat::expect_true(object = all(file.exists(c(
			file.path(outputDirectory, "target-meta", "model.rds"),
			file.path(outputDirectory, "comparator-meta", "model.rds")
		))))

		fittedReferenceData <- makeXLearnerIntegrationData(rowsPerArm = 100L)
		withr::defer(expr = Andromeda::close(fittedReferenceData))
		fittedReferenceCovariates <- PatientLevelCausalEffect:::collectTable(
			fittedReferenceData$covariates
		)
		fittedReferenceData[["covariates"]] <- fittedReferenceCovariates[
			fittedReferenceCovariates$covariateId == 101L,
			,
			drop = FALSE
		]
		changedData <- makeXLearnerIntegrationData(rowsPerArm = 100L)
		withr::defer(expr = Andromeda::close(changedData))
		changedCovariates <- PatientLevelCausalEffect:::collectTable(
			changedData$covariates
		)
		sharedCovariates <- changedCovariates[
			changedCovariates$covariateId == 101L,
			,
			drop = FALSE
		]
		extraCovariates <- sharedCovariates
		extraCovariates$covariateId <- rep.int(103L, times = nrow(extraCovariates))
		extraCovariates$covariateValue <- seq_len(nrow(extraCovariates)) + 2
		changedData[["covariates"]] <- rbind(
			sharedCovariates,
			extraCovariates
		)
		changedReference <- PatientLevelCausalEffect:::collectTable(
			changedData$covariateRef
		)
		sharedReference <- changedReference[
			changedReference$covariateId == 101L,
			,
			drop = FALSE
		]
		extraReference <- sharedReference
		extraReference$covariateId <- 103L
		extraReference$covariateName <- "Feature 103"
		changedData[["covariateRef"]] <- rbind(
			sharedReference,
			extraReference
		)
		requestedRowIds <- originalPopulation$rowId[c(65L, 5L, 42L, 18L)]
		population <- data.frame(
			rowId = requestedRowIds,
			extra = c("first", "second", "third", "fourth"),
			stringsAsFactors = FALSE
		)
		fittedReferenceResult <- learner$predict(
			data = fittedReferenceData,
			population = population
		)
		changedResult <- learner$predict(
			data = changedData,
			population = population
		)
		testthat::expect_equal(object = changedResult, expected = fittedReferenceResult)
		testthat::expect_identical(
			object = names(changedResult),
			expected = c("rowId", "tau_0", "tau_1", "weight", "plce")
		)
		testthat::expect_identical(
			object = changedResult$rowId,
			expected = population$rowId
		)
		testthat::expect_equal(
			object = changedResult$plce,
			expected = changedResult$weight * changedResult$tau_0 +
				(1 - changedResult$weight) * changedResult$tau_1
		)
		testthat::expect_true(object = all(is.finite(changedResult$plce)))
		testthat::expect_true(object = all(
			changedResult$weight >= 0 & changedResult$weight <= 1
		))
		testthat::expect_true(object = all(
			changedResult$tau_0 >= -1 & changedResult$tau_0 <= 1
		))
		testthat::expect_true(object = all(
			changedResult$tau_1 >= -1 & changedResult$tau_1 <= 1
		))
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
			object = PatientLevelCausalEffect:::collectTable(plceData$analysisRef),
			expected = originalAnalysisRef
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@outcomes),
			expected = originalOutcomes
		)
	}
)

testthat::test_that(
	desc = "XLearner failures leave no partial fitted state",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		state <- makeXLearnerTestState()
		mockXLearnerDependencies(state = state)
		failureStages <- c(
			"targetOutcome",
			"comparatorOutcome",
			"weights",
			"propensityScores",
			"pseudoPopulation",
			"targetMeta",
			"comparatorMeta",
			"targetOutcomePersistence"
		)

		for (failureStage in failureStages) {
			resetXLearnerTestState(state = state, failureStage = failureStage)
			learner <- createPlceLearner(plceSettings = makeXLearnerTestSettings())
			outputDirectory <- tempfile(pattern = "x-learner-failure-")
			withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))
			testthat::expect_error(
				object = learner$fit(data = plceData, outputDirectory = outputDirectory),
				regexp = "simulated"
			)
			testthat::expect_false(object = learner$isFitted())
			testthat::expect_error(object = learner$getModel(), regexp = "Call fit")
			eventNames <- vapply(
				X = state$events,
				FUN = `[[`,
				FUN.VALUE = character(1L),
				"event"
			)
			testthat::expect_true(object = "x_learner.fit.failed" %in% eventNames)
			testthat::expect_false(object = "x_learner.fit.completed" %in% eventNames)
			testthat::expect_true(object = dir.exists(outputDirectory))
		}
	}
)

testthat::test_that(
	desc = "XLearner preserves prior fitted state after failed refitting",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		state <- makeXLearnerTestState()
		mockXLearnerDependencies(state = state)
		learner <- createPlceLearner(plceSettings = makeXLearnerTestSettings())
		firstDirectory <- tempfile(pattern = "x-learner-first-fit-")
		secondDirectory <- tempfile(pattern = "x-learner-second-fit-")
		withr::defer(expr = unlink(x = firstDirectory, recursive = TRUE))
		withr::defer(expr = unlink(x = secondDirectory, recursive = TRUE))

		learner$fit(data = plceData, outputDirectory = firstDirectory)
		firstModels <- learner$getModel()
		privateState <- learner$.__enclos_env__$private
		firstTargetAdapter <- privateState$targetOutcomeModel
		firstComparatorAdapter <- privateState$comparatorOutcomeModel
		firstWeightsAdapter <- privateState$weightsModel
		firstTargetMetaAdapter <- privateState$targetMetaModel
		firstComparatorMetaAdapter <- privateState$comparatorMetaModel
		resetXLearnerTestState(state = state, failureStage = "comparatorMeta")

		testthat::expect_error(
			object = learner$fit(data = plceData, outputDirectory = secondDirectory),
			regexp = "simulated comparatorMeta failure"
		)
		testthat::expect_true(object = learner$isFitted())
		testthat::expect_identical(object = learner$getModel(), expected = firstModels)
		testthat::expect_identical(
			object = privateState$targetOutcomeModel,
			expected = firstTargetAdapter
		)
		testthat::expect_identical(
			object = privateState$comparatorOutcomeModel,
			expected = firstComparatorAdapter
		)
		testthat::expect_identical(
			object = privateState$weightsModel,
			expected = firstWeightsAdapter
		)
		testthat::expect_identical(
			object = privateState$targetMetaModel,
			expected = firstTargetMetaAdapter
		)
		testthat::expect_identical(
			object = privateState$comparatorMetaModel,
			expected = firstComparatorMetaAdapter
		)
	}
)

testthat::test_that(
	desc = "XLearner preserves fitting results and errors when logging fails",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		state <- makeXLearnerTestState(logFails = TRUE)
		learner <- createPlceLearner(plceSettings = makeXLearnerTestSettings())
		failureLearner <- createPlceLearner(plceSettings = makeXLearnerTestSettings())
		mockXLearnerDependencies(state = state)
		outputDirectory <- tempfile(pattern = "x-learner-logging-")
		withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))

		testthat::expect_silent(
			learner$fit(data = plceData, outputDirectory = outputDirectory)
		)
		testthat::expect_true(object = learner$isFitted())

		resetXLearnerTestState(state = state, failureStage = "targetOutcome")
		failureDirectory <- tempfile(pattern = "x-learner-logging-failure-")
		withr::defer(expr = unlink(x = failureDirectory, recursive = TRUE))
		testthat::expect_error(
			object = failureLearner$fit(data = plceData, outputDirectory = failureDirectory),
			regexp = "simulated targetOutcome failure"
		)
		testthat::expect_false(object = failureLearner$isFitted())
	}
)

testthat::test_that(
	desc = "XLearner predicts ordered weighted treatment effects",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		originalPopulation <- PatientLevelCausalEffect:::collectTable(
			plceData@population
		)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			plceData$covariates
		)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(
			plceData@outcomes
		)
		settings <- makeXLearnerTestSettings()
		learner <- createPlceLearner(plceSettings = settings)
		state <- makeXLearnerTestState()
		mockXLearnerDependencies(state = state)
		outputDirectory <- tempfile(pattern = "x-learner-predict-")
		withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)

		population <- data.frame(
			rowId = c(8, 5, 2),
			extra = c("first", "second", "third"),
			stringsAsFactors = FALSE
		)
		state$predictionValues <- list(
			comparatorMeta = c(0.2, -0.4, 0.3),
			targetMeta = c(0.1, -0.2, 0.5),
			weights = c(0.75, 0, 1)
		)
		result <- learner$predict(data = plceData, population = population)

		testthat::expect_identical(
			object = names(result),
			expected = c("rowId", "tau_0", "tau_1", "weight", "plce")
		)
		testthat::expect_equal(
			object = result,
			expected = data.frame(
				rowId = c(8, 5, 2),
				tau_0 = c(0.2, -0.4, 0.3),
				tau_1 = c(0.1, -0.2, 0.5),
				weight = c(0.75, 0, 1),
				plce = c(0.175, -0.2, 0.3),
				stringsAsFactors = FALSE
			)
		)
		testthat::expect_identical(
			object = vapply(
				X = state$predictionCalls,
				FUN = `[[`,
				FUN.VALUE = character(1L),
				"component"
			),
			expected = c("comparatorMeta", "targetMeta", "weights")
		)
		testthat::expect_true(object = all(vapply(
			X = state$predictionCalls,
			FUN = function(call) identical(call$data, plceData),
			FUN.VALUE = logical(1L)
		)))
		testthat::expect_true(object = all(vapply(
			X = state$predictionCalls,
			FUN = function(call) identical(call$population, population),
			FUN.VALUE = logical(1L)
		)))
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData$covariates),
			expected = originalCovariates
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(plceData@outcomes),
			expected = originalOutcomes
		)
		testthat::expect_true(object = learner$isFitted())
		eventNames <- vapply(
			X = state$events,
			FUN = `[[`,
			FUN.VALUE = character(1L),
			"event"
		)
		testthat::expect_identical(
			object = tail(eventNames, 2L),
			expected = c(
				"x_learner.predict.started",
				"x_learner.predict.completed"
			)
		)
	}
)

testthat::test_that(
	desc = "XLearner prediction validates inputs and component predictions",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		learner <- createPlceLearner(plceSettings = makeXLearnerTestSettings())
		state <- makeXLearnerTestState()
		mockXLearnerDependencies(state = state)
		outputDirectory <- tempfile(pattern = "x-learner-predict-validation-")
		withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)
		population <- data.frame(rowId = c(5, 1), stringsAsFactors = FALSE)

		testthat::expect_error(
			object = learner$predict(data = list(), population = population),
			regexp = "PlceData"
		)
		testthat::expect_length(object = state$predictionCalls, n = 0L)
		invalidPopulations <- list(
			missingRowId = data.frame(value = c(1, 2)),
			empty = data.frame(rowId = numeric()),
			duplicate = data.frame(rowId = c(5, 5)),
			fractional = data.frame(rowId = c(5.5, 1)),
			unmatched = data.frame(rowId = c(5, 99))
		)
		for (invalidPopulation in invalidPopulations) {
			testthat::expect_error(
				object = learner$predict(
					data = plceData,
					population = invalidPopulation
				),
				regexp = "population"
			)
		}

		invalidValues <- list(
			list(
				component = "comparatorMeta",
				values = c(NA_real_, 0.2),
				regexp = "finite numeric"
			),
			list(
				component = "comparatorMeta",
				values = c(NaN, 0.2),
				regexp = "finite numeric"
			),
			list(
				component = "comparatorMeta",
				values = c(Inf, 0.2),
				regexp = "finite numeric"
			),
			list(
				component = "comparatorMeta",
				values = c(-Inf, 0.2),
				regexp = "finite numeric"
			),
			list(
				component = "targetMeta",
				values = c(NA_real_, 0.2),
				regexp = "finite numeric"
			),
			list(
				component = "targetMeta",
				values = c(NaN, 0.2),
				regexp = "finite numeric"
			),
			list(
				component = "targetMeta",
				values = c(Inf, 0.2),
				regexp = "finite numeric"
			),
			list(
				component = "targetMeta",
				values = c(-Inf, 0.2),
				regexp = "finite numeric"
			),
			list(
				component = "weights",
				values = c(-0.1, 0.2),
				regexp = "probabilities"
			),
			list(
				component = "weights",
				values = c(1.1, 0.2),
				regexp = "probabilities"
			),
			list(
				component = "targetMeta",
				values = c(0.2),
				regexp = "one finite numeric"
			),
			list(
				component = "comparatorMeta",
				values = c("bad", "values"),
				regexp = "one finite numeric"
			)
		)
		for (invalidValue in invalidValues) {
			state$predictionValues <- list(
				comparatorMeta = c(0.2, -0.4),
				targetMeta = c(0.1, -0.2),
				weights = c(0.75, 0.25)
			)
			state$predictionValues[[invalidValue$component]] <- invalidValue$values
			testthat::expect_error(
				object = learner$predict(
					data = plceData,
					population = population
				),
				regexp = invalidValue$regexp
			)
		}
		state$predictionValues <- list(
			comparatorMeta = c(0.2, -0.4),
			targetMeta = c(0.1, -0.2),
			weights = c(0.75, 0.25)
		)
		state$predictionFailure <- "targetMeta"
		testthat::expect_error(
			object = learner$predict(data = plceData, population = population),
			regexp = "simulated targetMeta prediction failure"
		)
		testthat::expect_true(object = learner$isFitted())
	}
)

testthat::test_that(
	desc = "XLearner prediction preserves primary results when logging fails",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		learner <- createPlceLearner(plceSettings = makeXLearnerTestSettings())
		state <- makeXLearnerTestState()
		mockXLearnerDependencies(state = state)
		outputDirectory <- tempfile(pattern = "x-learner-predict-logging-")
		withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)
		population <- data.frame(rowId = c(5, 1), stringsAsFactors = FALSE)
		state$logFails <- TRUE

		testthat::expect_silent(
			result <- learner$predict(data = plceData, population = population)
		)
		testthat::expect_equal(
			object = result$plce,
			expected = c(0.175, -0.25)
		)
		state$predictionFailure <- "weights"
		testthat::expect_error(
			object = learner$predict(data = plceData, population = population),
			regexp = "simulated weights prediction failure"
		)
	}
)

testthat::test_that(
	desc = "clampToRiskDifferenceBounds clamps finite values and rejects non-finite inputs",
	code = {
		clamp <- PatientLevelCausalEffect:::clampToRiskDifferenceBounds
		testthat::expect_identical(
			object = clamp(values = numeric(0)),
			expected = numeric(0)
		)
		testthat::expect_identical(
			object = clamp(values = c(-1, 0, 1)),
			expected = c(-1, 0, 1)
		)
		testthat::expect_identical(
			object = clamp(values = c(-2.5, -1, -0.25, 0, 1, 1.8)),
			expected = c(-1, -1, -0.25, 0, 1, 1)
		)
		testthat::expect_equal(
			object = clamp(values = c(-2L, 0L, 2L)),
			expected = c(-1, 0, 1)
		)
		invalidInputs <- list(
			NA_real_,
			NaN,
			Inf,
			-Inf,
			bit64::as.integer64(1),
			matrix(data = 0, nrow = 1L, ncol = 1L),
			"0.5"
		)
		for (invalidInput in invalidInputs) {
			testthat::expect_error(
				object = clamp(values = invalidInput),
				regexp = "values must contain finite numeric values\\."
			)
		}
	}
)

testthat::test_that(
	desc = "XLearner clamps finite out-of-range meta-model predictions with warning and log event",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		learner <- createPlceLearner(plceSettings = makeXLearnerTestSettings())
		state <- makeXLearnerTestState()
		mockXLearnerDependencies(state = state)
		outputDirectory <- tempfile(pattern = "x-learner-clamp-")
		withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))
		learner$fit(data = plceData, outputDirectory = outputDirectory)

		captureWarnings <- function(expr) {
			warnings <- character(0)
			value <- withCallingHandlers(
				expr = expr,
				warning = function(w) {
					warnings <<- c(warnings, conditionMessage(w))
					invokeRestart("muffleWarning")
				}
			)
			list(value = value, warnings = warnings)
		}

		population3 <- data.frame(rowId = c(5, 1, 6), stringsAsFactors = FALSE)
		state$events <- list()
		state$predictionValues <- list(
			comparatorMeta = c(1.2, -1.5, 0.3),
			targetMeta = c(0.1, -0.2, 0.4),
			weights = c(0.75, 0.5, 0.25)
		)
		comparatorCapture <- captureWarnings(
			expr = learner$predict(
				data = plceData,
				population = population3
			)
		)
		comparatorResult <- comparatorCapture$value
		testthat::expect_length(object = comparatorCapture$warnings, n = 1L)
		testthat::expect_match(
			object = comparatorCapture$warnings[[1L]],
			regexp = stringr::str_c(
				"Clipped X-learner meta-model predictions to \\[-1, 1\\] ",
				"\\(tau_0: 2, tau_1: 0\\)\\."
			)
		)
		testthat::expect_equal(
			object = comparatorResult$tau_0,
			expected = c(1, -1, 0.3)
		)
		testthat::expect_equal(
			object = comparatorResult$tau_1,
			expected = c(0.1, -0.2, 0.4)
		)
		testthat::expect_equal(
			object = comparatorResult$plce,
			expected = c(0.775, -0.6, 0.375)
		)
		testthat::expect_identical(
			object = vapply(
				X = state$events,
				FUN = `[[`,
				FUN.VALUE = character(1L),
				"event"
			),
			expected = c(
				"x_learner.predict.started",
				"x_learner.predict.meta_clipped",
				"x_learner.predict.completed"
			)
		)
		testthat::expect_identical(
			object = state$events[[2L]],
			expected = list(
				level = "warn",
				event = "x_learner.predict.meta_clipped",
				fields = list(
					learner_type = "X",
					clipped_tau0_count = 2L,
					clipped_tau1_count = 0L
				)
			)
		)

		population2 <- data.frame(rowId = c(5, 1), stringsAsFactors = FALSE)
		state$events <- list()
		state$predictionValues <- list(
			comparatorMeta = c(0.2, -0.3),
			targetMeta = c(-1.4, 0.5),
			weights = c(0.25, 0.75)
		)
		targetCapture <- captureWarnings(
			expr = learner$predict(
				data = plceData,
				population = population2
			)
		)
		targetResult <- targetCapture$value
		testthat::expect_length(object = targetCapture$warnings, n = 1L)
		testthat::expect_match(
			object = targetCapture$warnings[[1L]],
			regexp = stringr::str_c(
				"Clipped X-learner meta-model predictions to \\[-1, 1\\] ",
				"\\(tau_0: 0, tau_1: 1\\)\\."
			)
		)
		testthat::expect_equal(
			object = targetResult$tau_0,
			expected = c(0.2, -0.3)
		)
		testthat::expect_equal(
			object = targetResult$tau_1,
			expected = c(-1, 0.5)
		)
		testthat::expect_equal(
			object = targetResult$plce,
			expected = c(-0.7, -0.1)
		)
		testthat::expect_identical(
			object = vapply(
				X = state$events,
				FUN = `[[`,
				FUN.VALUE = character(1L),
				"event"
			),
			expected = c(
				"x_learner.predict.started",
				"x_learner.predict.meta_clipped",
				"x_learner.predict.completed"
			)
		)
		testthat::expect_identical(
			object = state$events[[2L]],
			expected = list(
				level = "warn",
				event = "x_learner.predict.meta_clipped",
				fields = list(
					learner_type = "X",
					clipped_tau0_count = 0L,
					clipped_tau1_count = 1L
				)
			)
		)

		state$events <- list()
		state$predictionValues <- list(
			comparatorMeta = c(1.5, 0.2),
			targetMeta = c(-1.2, 2.0),
			weights = c(0.4, 0.6)
		)
		bothCapture <- captureWarnings(
			expr = learner$predict(
				data = plceData,
				population = population2
			)
		)
		bothResult <- bothCapture$value
		testthat::expect_length(object = bothCapture$warnings, n = 1L)
		testthat::expect_match(
			object = bothCapture$warnings[[1L]],
			regexp = stringr::str_c(
				"Clipped X-learner meta-model predictions to \\[-1, 1\\] ",
				"\\(tau_0: 1, tau_1: 2\\)\\."
			)
		)
		testthat::expect_equal(
			object = bothResult$tau_0,
			expected = c(1, 0.2)
		)
		testthat::expect_equal(
			object = bothResult$tau_1,
			expected = c(-1, 1)
		)
		testthat::expect_equal(
			object = bothResult$plce,
			expected = c(-0.2, 0.52)
		)
		testthat::expect_identical(
			object = vapply(
				X = state$events,
				FUN = `[[`,
				FUN.VALUE = character(1L),
				"event"
			),
			expected = c(
				"x_learner.predict.started",
				"x_learner.predict.meta_clipped",
				"x_learner.predict.completed"
			)
		)
		testthat::expect_identical(
			object = state$events[[2L]],
			expected = list(
				level = "warn",
				event = "x_learner.predict.meta_clipped",
				fields = list(
					learner_type = "X",
					clipped_tau0_count = 1L,
					clipped_tau1_count = 2L
				)
			)
		)

		state$events <- list()
		state$predictionValues <- list(
			comparatorMeta = c(-1, 1),
			targetMeta = c(1, -1),
			weights = c(0, 1)
		)
		testthat::expect_no_warning(
			object = boundaryResult <- learner$predict(
				data = plceData,
				population = population2
			)
		)
		testthat::expect_equal(
			object = boundaryResult$tau_0,
			expected = c(-1, 1)
		)
		testthat::expect_equal(
			object = boundaryResult$tau_1,
			expected = c(1, -1)
		)
		testthat::expect_equal(
			object = boundaryResult$plce,
			expected = c(1, 1)
		)
		testthat::expect_false(
			object = "x_learner.predict.meta_clipped" %in% vapply(
				X = state$events,
				FUN = `[[`,
				FUN.VALUE = character(1L),
				"event"
			)
		)

		state$logFails <- TRUE
		state$predictionValues <- list(
			comparatorMeta = c(1.5, 0.2),
			targetMeta = c(0.1, -0.2),
			weights = c(0.5, 0.5)
		)
		resilientCapture <- captureWarnings(
			expr = learner$predict(
				data = plceData,
				population = population2
			)
		)
		resilientResult <- resilientCapture$value
		testthat::expect_length(object = resilientCapture$warnings, n = 1L)
		testthat::expect_match(
			object = resilientCapture$warnings[[1L]],
			regexp = stringr::str_c(
				"Clipped X-learner meta-model predictions to \\[-1, 1\\] ",
				"\\(tau_0: 1, tau_1: 0\\)\\."
			)
		)
		testthat::expect_equal(
			object = resilientResult$tau_0,
			expected = c(1, 0.2)
		)
		testthat::expect_equal(
			object = resilientResult$tau_1,
			expected = c(0.1, -0.2)
		)
		testthat::expect_equal(
			object = resilientResult$plce,
			expected = c(0.55, 0.0)
		)
	}
)

testthat::test_that(
	desc = stringr::str_c(
		"XLearner clamps real Cyclops linear meta-model extrapolation ",
		"and emits allowlisted warn log"
	),
	code = {
		trainingData <- makeXLearnerIntegrationData(rowsPerArm = 100L)
		withr::defer(expr = Andromeda::close(trainingData))
		predictionData <- makeXLearnerIntegrationData(rowsPerArm = 100L)
		withr::defer(expr = Andromeda::close(predictionData))

		predictionCovariates <- PatientLevelCausalEffect:::collectTable(
			predictionData$covariates
		)
		predictionPopulationAll <- PatientLevelCausalEffect:::collectTable(
			predictionData@population
		)
		extremeRowIds <- predictionPopulationAll$rowId[1:2]
		cov101Row1 <- predictionCovariates$rowId == extremeRowIds[[1L]] &
			predictionCovariates$covariateId == 101L
		cov101Row2 <- predictionCovariates$rowId == extremeRowIds[[2L]] &
			predictionCovariates$covariateId == 101L
		predictionCovariates$covariateValue[cov101Row1] <- 1000
		predictionCovariates$covariateValue[cov101Row2] <- -1000
		predictionData[["covariates"]] <- predictionCovariates

		originalPopulation <- PatientLevelCausalEffect:::collectTable(
			predictionData@population
		)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(
			predictionData$covariates
		)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(
			predictionData@outcomes
		)

		outcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = PatientLevelPrediction::setLassoLogisticRegression(seed = 1L)
		)
		metaModelSettings <- createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "normal",
				variance = 100,
				useCrossValidation = FALSE
			)
		)
		settings <- createXLearnerSettings(
			outcomeId = 30L,
			targetOutcomeModelSettings = outcomeModelSettings,
			comparatorOutcomeModelSettings = outcomeModelSettings,
			weightsModelSettings = outcomeModelSettings,
			targetMetaModelSettings = metaModelSettings,
			comparatorMetaModelSettings = metaModelSettings
		)
		learner <- createPlceLearner(plceSettings = settings)
		outputDirectory <- tempfile(pattern = "x-learner-real-clamp-")
		withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))
		suppressWarnings(learner$fit(data = trainingData, outputDirectory = outputDirectory))

		population <- data.frame(rowId = extremeRowIds, stringsAsFactors = FALSE)
		privateState <- learner$.__enclos_env__$private
		rawTau0 <- privateState$comparatorMetaModel$predict(
			data = predictionData,
			population = population
		)
		rawTau1 <- privateState$targetMetaModel$predict(
			data = predictionData,
			population = population
		)
		expectedTau0Clipped <- sum(rawTau0 < -1 | rawTau0 > 1)
		expectedTau1Clipped <- sum(rawTau1 < -1 | rawTau1 > 1)
		testthat::expect_gt(
			object = expectedTau0Clipped + expectedTau1Clipped,
			expected = 0L
		)

		loggedWarnings <- character(0)
		testthat::local_mocked_bindings(
			logWarn = function(...) {
				loggedWarnings <<- c(loggedWarnings, stringr::str_c(..., collapse = ""))
			},
			.package = "ParallelLogger"
		)
		testthat::expect_warning(
			object = result <- learner$predict(
				data = predictionData,
				population = population
			),
			regexp = stringr::str_c(
				"Clipped X-learner meta-model predictions to \\[-1, 1\\] ",
				"\\(tau_0: ",
				expectedTau0Clipped,
				", tau_1: ",
				expectedTau1Clipped,
				"\\)\\."
			)
		)
		expectedLogMessage <- stringr::str_c(
			"PatientLevelCausalEffect event=x_learner.predict.meta_clipped ",
			"clipped_tau0_count=",
			expectedTau0Clipped,
			" clipped_tau1_count=",
			expectedTau1Clipped,
			" learner_type=X"
		)
		testthat::expect_true(
			object = any(grepl(
				pattern = expectedLogMessage,
				x = loggedWarnings,
				fixed = TRUE
			))
		)
		testthat::expect_true(object = all(is.finite(result$tau_0)))
		testthat::expect_true(object = all(is.finite(result$tau_1)))
		testthat::expect_true(object = all(is.finite(result$plce)))
		testthat::expect_true(object = all(result$tau_0 >= -1 & result$tau_0 <= 1))
		testthat::expect_true(object = all(result$tau_1 >= -1 & result$tau_1 <= 1))
		testthat::expect_true(object = all(result$plce >= -1 & result$plce <= 1))
		testthat::expect_equal(
			object = result$tau_0,
			expected = pmin(pmax(rawTau0, -1), 1)
		)
		testthat::expect_equal(
			object = result$tau_1,
			expected = pmin(pmax(rawTau1, -1), 1)
		)
		testthat::expect_equal(
			object = result$plce,
			expected = pmin(
				pmax(
					result$weight * result$tau_0 + (1 - result$weight) * result$tau_1,
					-1
				),
				1
			)
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(predictionData@population),
			expected = originalPopulation
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(predictionData$covariates),
			expected = originalCovariates
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::collectTable(predictionData@outcomes),
			expected = originalOutcomes
		)
	}
)

testthat::test_that(
	desc = stringr::str_c(
		"XLearner normalizes mixed-scale meta-model covariates ",
		"and persists arm featureScales"
	),
	code = {
		plceData <- makeXLearnerIntegrationData(rowsPerArm = 100L)
		withr::defer(expr = Andromeda::close(plceData))

		populationAll <- PatientLevelCausalEffect:::collectTable(plceData@population)
		covariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		covariateRef <- PatientLevelCausalEffect:::collectTable(plceData$covariateRef)
		analysisRef <- PatientLevelCausalEffect:::collectTable(plceData$analysisRef)

		isCov101 <- covariates$covariateId == 101L
		raw101 <- covariates$covariateValue[isCov101]
		covariates$covariateValue[isCov101] <- 80 + 140 *
			(raw101 - min(raw101)) / (max(raw101) - min(raw101))

		binaryFlag <- withr::with_seed(
			seed = 999L,
			code = stats::rbinom(n = nrow(populationAll), size = 1L, prob = 0.3)
		)
		binaryRowIds <- populationAll$rowId[binaryFlag == 1L]
		binaryCovariates <- data.frame(
			rowId = binaryRowIds,
			covariateId = rep.int(x = 103L, times = length(binaryRowIds)),
			covariateValue = rep.int(x = 1, times = length(binaryRowIds)),
			stringsAsFactors = FALSE
		)
		plceData[["covariates"]] <- rbind(covariates, binaryCovariates)
		plceData[["covariateRef"]] <- rbind(
			covariateRef,
			data.frame(
				covariateId = 103L,
				covariateName = "Binary Feature 103",
				analysisId = 2L,
				conceptId = 0,
				stringsAsFactors = FALSE
			)
		)
		plceData[["analysisRef"]] <- rbind(
			analysisRef,
			data.frame(
				analysisId = 2L,
				analysisName = "Baseline Binary",
				domainId = "Condition",
				startDay = -30L,
				endDay = -1L,
				isBinary = "Y",
				missingMeansZero = "Y",
				stringsAsFactors = FALSE
			)
		)

		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)
		originalCovariates <- PatientLevelCausalEffect:::collectTable(plceData$covariates)
		originalReference <- PatientLevelCausalEffect:::collectTable(plceData$covariateRef)
		originalAnalysisRef <- PatientLevelCausalEffect:::collectTable(plceData$analysisRef)
		originalOutcomes <- PatientLevelCausalEffect:::collectTable(plceData@outcomes)

		targetRowIds <- originalPopulation$rowId[originalPopulation$treatment == 1L]
		comparatorRowIds <- originalPopulation$rowId[originalPopulation$treatment == 0L]
		target101 <- originalCovariates$covariateValue[
			originalCovariates$covariateId == 101L &
				originalCovariates$rowId %in% targetRowIds
		]
		comparator101 <- originalCovariates$covariateValue[
			originalCovariates$covariateId == 101L &
				originalCovariates$rowId %in% comparatorRowIds
		]
		outcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = PatientLevelPrediction::setLassoLogisticRegression(seed = 1L)
		)
		predictionPopulation <- data.frame(
			rowId = originalPopulation$rowId,
			stringsAsFactors = FALSE
		)

		for (normalizeMode in c("max", "stdev")) {
			metaModelSettings <- createLinearRegressionMetaModelSettings(
				prior = Cyclops::createPrior(
					priorType = "laplace",
					variance = 1,
					useCrossValidation = FALSE
				),
				normalize = normalizeMode
			)
			settings <- createXLearnerSettings(
				outcomeId = 30L,
				targetOutcomeModelSettings = outcomeModelSettings,
				comparatorOutcomeModelSettings = outcomeModelSettings,
				weightsModelSettings = outcomeModelSettings,
				targetMetaModelSettings = metaModelSettings,
				comparatorMetaModelSettings = metaModelSettings
			)
			learner <- createPlceLearner(plceSettings = settings)
			outputDirectory <- tempfile(
				pattern = stringr::str_c("x-learner-norm-", normalizeMode, "-")
			)
			withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))

			suppressWarnings(
				learner$fit(data = plceData, outputDirectory = outputDirectory)
			)

			targetArtifactPath <- file.path(outputDirectory, "target-meta", "model.rds")
			comparatorArtifactPath <- file.path(
				outputDirectory,
				"comparator-meta",
				"model.rds"
			)
			testthat::expect_true(object = file.exists(targetArtifactPath))
			testthat::expect_true(object = file.exists(comparatorArtifactPath))

			targetArtifact <- readRDS(file = targetArtifactPath)
			comparatorArtifact <- readRDS(file = comparatorArtifactPath)
			testthat::expect_identical(
				object = targetArtifact$settings$normalize,
				expected = normalizeMode
			)
			testthat::expect_identical(
				object = comparatorArtifact$settings$normalize,
				expected = normalizeMode
			)

			expectedTargetScale101 <- if (identical(x = normalizeMode, y = "max")) {
				max(abs(target101))
			} else {
				sqrt(mean((target101 - mean(target101))^2))
			}
			expectedComparatorScale101 <- if (identical(x = normalizeMode, y = "max")) {
				max(abs(comparator101))
			} else {
				sqrt(mean((comparator101 - mean(comparator101))^2))
			}

			armScales <- list(
				target = list(
					scales = targetArtifact$featureScales,
					expectedScale101 = expectedTargetScale101
				),
				comparator = list(
					scales = comparatorArtifact$featureScales,
					expectedScale101 = expectedComparatorScale101
				)
			)
			for (armEntry in armScales) {
				scales <- armEntry$scales
				testthat::expect_s3_class(object = scales, class = "data.frame")
				testthat::expect_identical(
					object = names(scales),
					expected = c("covariateId", "scale")
				)
				testthat::expect_true(
					object = all(c(101, 102, 103) %in% scales$covariateId)
				)
				scale101 <- scales$scale[scales$covariateId == 101]
				scale103 <- scales$scale[scales$covariateId == 103]
				testthat::expect_gt(object = scale101, expected = 1)
				testthat::expect_equal(
					object = scale101,
					expected = armEntry$expectedScale101,
					tolerance = 1e-10
				)
				testthat::expect_equal(object = scale103, expected = 1)
			}

			predictions <- learner$predict(
				data = plceData,
				population = predictionPopulation
			)
			testthat::expect_identical(
				object = names(predictions),
				expected = c("rowId", "tau_0", "tau_1", "weight", "plce")
			)
			testthat::expect_identical(
				object = predictions$rowId,
				expected = predictionPopulation$rowId
			)
			testthat::expect_true(object = all(is.finite(predictions$tau_0)))
			testthat::expect_true(object = all(is.finite(predictions$tau_1)))
			testthat::expect_true(object = all(is.finite(predictions$plce)))
			testthat::expect_true(
				object = all(predictions$tau_0 >= -1 & predictions$tau_0 <= 1)
			)
			testthat::expect_true(
				object = all(predictions$tau_1 >= -1 & predictions$tau_1 <= 1)
			)
			testthat::expect_true(
				object = all(predictions$plce >= -1 & predictions$plce <= 1)
			)
			testthat::expect_true(
				object = all(predictions$weight >= 0 & predictions$weight <= 1)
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
				expected = originalReference
			)
			testthat::expect_identical(
				object = PatientLevelCausalEffect:::collectTable(plceData$analysisRef),
				expected = originalAnalysisRef
			)
			testthat::expect_identical(
				object = PatientLevelCausalEffect:::collectTable(plceData@outcomes),
				expected = originalOutcomes
			)
		}
	}
)

testthat::test_that(
	desc = "XLearner fails fast via checkRangerInstalled before Stage 1 when ranger is missing",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		baseSettings <- makeXLearnerTestSettings()
		rfSettings <- createRandomForestMetaModelSettings(numberOfTrees = 10L)

		configs <- list(
			targetOnly = list(target = rfSettings, comparator = baseSettings$comparatorMetaModelSettings),
			comparatorOnly = list(target = baseSettings$targetMetaModelSettings, comparator = rfSettings)
		)

		for (configName in names(configs)) {
			state <- makeXLearnerTestState()
			mockXLearnerDependencies(state = state)
			checkCalls <- 0L
			testthat::local_mocked_bindings(
				checkRangerInstalled = function() {
					checkCalls <<- checkCalls + 1L
					rlang::abort("The package \"ranger\" (>= 0.16.0) is required.")
				},
				.package = "PatientLevelCausalEffect"
			)

			settings <- baseSettings
			settings$targetMetaModelSettings <- configs[[configName]]$target
			settings$comparatorMetaModelSettings <- configs[[configName]]$comparator
			learner <- createPlceLearner(plceSettings = settings)
			outputDirectory <- tempfile(pattern = paste0("x-learner-no-ranger-", configName, "-"))
			withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))

			testthat::expect_error(
				object = learner$fit(data = plceData, outputDirectory = outputDirectory),
				regexp = "ranger"
			)
			testthat::expect_identical(object = checkCalls, expected = 1L)
			testthat::expect_length(object = state$factoryCalls, n = 0L)
			testthat::expect_length(object = state$metaCalls, n = 0L)
			testthat::expect_false(object = dir.exists(outputDirectory))
			testthat::expect_false(object = learner$isFitted())
		}
	}
)

testthat::test_that(
	desc = "XLearner accepts RF-on-both-arms and mixed linear+RF meta-model settings",
	code = {
		plceData <- makeXLearnerTestData()
		withr::defer(expr = Andromeda::close(plceData))
		baseSettings <- makeXLearnerTestSettings()
		linearSettings <- baseSettings$targetMetaModelSettings
		rfTargetSettings <- createRandomForestMetaModelSettings(numberOfTrees = 20L, seed = 1L)
		rfComparatorSettings <- createRandomForestMetaModelSettings(numberOfTrees = 30L, seed = 2L)

		configs <- list(
			bothRf = list(target = rfTargetSettings, comparator = rfComparatorSettings),
			linearTargetRfComparator = list(target = linearSettings, comparator = rfComparatorSettings),
			rfTargetLinearComparator = list(target = rfTargetSettings, comparator = linearSettings)
		)

		for (configName in names(configs)) {
			state <- makeXLearnerTestState()
			mockXLearnerDependencies(state = state)
			checkCalls <- 0L
			testthat::local_mocked_bindings(
				checkRangerInstalled = function() {
					checkCalls <<- checkCalls + 1L
					invisible(NULL)
				},
				.package = "PatientLevelCausalEffect"
			)

			settings <- baseSettings
			settings$targetMetaModelSettings <- configs[[configName]]$target
			settings$comparatorMetaModelSettings <- configs[[configName]]$comparator
			learner <- createPlceLearner(plceSettings = settings)
			outputDirectory <- tempfile(pattern = paste0("x-learner-rf-mock-", configName, "-"))
			withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))

			learner$fit(data = plceData, outputDirectory = outputDirectory)

			testthat::expect_identical(object = checkCalls, expected = 1L)
			testthat::expect_true(object = learner$isFitted())
			testthat::expect_length(object = state$metaCalls, n = 2L)
			testthat::expect_identical(
				object = state$metaCalls[[1L]]$settings,
				expected = configs[[configName]]$target
			)
			testthat::expect_identical(
				object = state$metaCalls[[2L]]$settings,
				expected = configs[[configName]]$comparator
			)
		}
	}
)

testthat::test_that(
	desc = "XLearner fits RF-on-both-arms and mixed linear+RF meta-models with ranger",
	code = {
		testthat::skip_if_not_installed("ranger", minimum_version = "0.16.0")

		plceData <- makeXLearnerIntegrationData(rowsPerArm = 100L)
		withr::defer(expr = Andromeda::close(plceData))
		originalPopulation <- PatientLevelCausalEffect:::collectTable(plceData@population)

		outcomeModelSettings <- createPlpOutcomeModelSettings(
			modelSettings = PatientLevelPrediction::setLassoLogisticRegression(seed = 1L)
		)
		linearSettings <- createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "laplace",
				variance = 1,
				useCrossValidation = FALSE
			)
		)
		rfTunedSettings <- createRandomForestMetaModelSettings(
			numberOfTrees = c(25L, 50L),
			minimumNodeSize = 5L,
			seed = 11L
		)
		rfSingleSettings <- createRandomForestMetaModelSettings(
			numberOfTrees = 30L,
			minimumNodeSize = 5L,
			seed = 22L
		)

		fittedReferenceData <- makeXLearnerIntegrationData(rowsPerArm = 100L)
		withr::defer(expr = Andromeda::close(fittedReferenceData))
		fittedReferenceCovariates <- PatientLevelCausalEffect:::collectTable(
			fittedReferenceData$covariates
		)
		fittedReferenceData[["covariates"]] <- fittedReferenceCovariates[
			fittedReferenceCovariates$covariateId == 101L,
			,
			drop = FALSE
		]

		changedData <- makeXLearnerIntegrationData(rowsPerArm = 100L)
		withr::defer(expr = Andromeda::close(changedData))
		changedCovariates <- PatientLevelCausalEffect:::collectTable(
			changedData$covariates
		)
		sharedCovariates <- changedCovariates[
			changedCovariates$covariateId == 101L,
			,
			drop = FALSE
		]
		extraCovariates <- sharedCovariates
		extraCovariates$covariateId <- rep.int(103L, times = nrow(extraCovariates))
		extraCovariates$covariateValue <- seq_len(nrow(extraCovariates)) + 2
		changedData[["covariates"]] <- rbind(sharedCovariates, extraCovariates)
		changedReference <- PatientLevelCausalEffect:::collectTable(
			changedData$covariateRef
		)
		sharedReference <- changedReference[
			changedReference$covariateId == 101L,
			,
			drop = FALSE
		]
		extraReference <- sharedReference
		extraReference$covariateId <- 103L
		extraReference$covariateName <- "Feature 103"
		changedData[["covariateRef"]] <- rbind(sharedReference, extraReference)

		predictionPopulation <- data.frame(
			rowId = originalPopulation$rowId[c(65L, 5L, 42L, 18L)],
			stringsAsFactors = FALSE
		)

		configs <- list(
			bothRf = list(
				target = rfTunedSettings,
				comparator = rfSingleSettings,
				targetClass = "ranger",
				comparatorClass = "ranger",
				targetIsRf = TRUE,
				comparatorIsRf = TRUE,
				targetGridRows = 2L,
				comparatorGridRows = 1L
			),
			linearTargetRfComparator = list(
				target = linearSettings,
				comparator = rfTunedSettings,
				targetClass = "cyclopsFit",
				comparatorClass = "ranger",
				targetIsRf = FALSE,
				comparatorIsRf = TRUE,
				comparatorGridRows = 2L
			),
			rfTargetLinearComparator = list(
				target = rfTunedSettings,
				comparator = linearSettings,
				targetClass = "ranger",
				comparatorClass = "cyclopsFit",
				targetIsRf = TRUE,
				comparatorIsRf = FALSE,
				targetGridRows = 2L
			)
		)

		for (configName in names(configs)) {
			cfg <- configs[[configName]]
			settings <- createXLearnerSettings(
				outcomeId = 30L,
				targetOutcomeModelSettings = outcomeModelSettings,
				comparatorOutcomeModelSettings = outcomeModelSettings,
				weightsModelSettings = outcomeModelSettings,
				targetMetaModelSettings = cfg$target,
				comparatorMetaModelSettings = cfg$comparator
			)
			learner <- createPlceLearner(plceSettings = settings)
			outputDirectory <- tempfile(pattern = paste0("x-learner-rf-live-", configName, "-"))
			withr::defer(expr = unlink(x = outputDirectory, recursive = TRUE))

			suppressWarnings(
				learner$fit(data = plceData, outputDirectory = outputDirectory)
			)

			testthat::expect_true(object = learner$isFitted())
			models <- learner$getModel()
			testthat::expect_s3_class(object = models$targetMeta, class = cfg$targetClass)
			testthat::expect_s3_class(object = models$comparatorMeta, class = cfg$comparatorClass)

			targetArtifactPath <- file.path(outputDirectory, "target-meta", "model.rds")
			comparatorArtifactPath <- file.path(outputDirectory, "comparator-meta", "model.rds")
			testthat::expect_true(object = file.exists(targetArtifactPath))
			testthat::expect_true(object = file.exists(comparatorArtifactPath))

			targetArtifact <- readRDS(file = targetArtifactPath)
			comparatorArtifact <- readRDS(file = comparatorArtifactPath)
			if (isTRUE(cfg$targetIsRf)) {
				testthat::expect_true(object = is.list(targetArtifact$tuningResults))
				testthat::expect_identical(
					object = names(targetArtifact$tuningResults),
					expected = c("grid", "selectedIndex", "selectedConfig", "bestOobMse")
				)
				testthat::expect_identical(
					object = nrow(targetArtifact$tuningResults$grid),
					expected = cfg$targetGridRows
				)
			}
			if (isTRUE(cfg$comparatorIsRf)) {
				testthat::expect_true(object = is.list(comparatorArtifact$tuningResults))
				testthat::expect_identical(
					object = names(comparatorArtifact$tuningResults),
					expected = c("grid", "selectedIndex", "selectedConfig", "bestOobMse")
				)
				testthat::expect_identical(
					object = nrow(comparatorArtifact$tuningResults$grid),
					expected = cfg$comparatorGridRows
				)
			}

			refPredictions <- learner$predict(
				data = fittedReferenceData,
				population = predictionPopulation
			)
			changedPredictions <- learner$predict(
				data = changedData,
				population = predictionPopulation
			)
			testthat::expect_equal(object = changedPredictions, expected = refPredictions)
			testthat::expect_identical(
				object = names(changedPredictions),
				expected = c("rowId", "tau_0", "tau_1", "weight", "plce")
			)
			testthat::expect_identical(
				object = changedPredictions$rowId,
				expected = predictionPopulation$rowId
			)
			testthat::expect_true(object = all(is.finite(changedPredictions$tau_0)))
			testthat::expect_true(object = all(is.finite(changedPredictions$tau_1)))
			testthat::expect_true(object = all(is.finite(changedPredictions$weight)))
			testthat::expect_true(object = all(is.finite(changedPredictions$plce)))
			testthat::expect_true(object = all(
				changedPredictions$weight >= 0 & changedPredictions$weight <= 1
			))
			testthat::expect_true(object = all(
				changedPredictions$tau_0 >= -1 & changedPredictions$tau_0 <= 1
			))
			testthat::expect_true(object = all(
				changedPredictions$tau_1 >= -1 & changedPredictions$tau_1 <= 1
			))
			testthat::expect_true(object = all(
				changedPredictions$plce >= -1 & changedPredictions$plce <= 1
			))
			testthat::expect_equal(
				object = changedPredictions$plce,
				expected = changedPredictions$weight * changedPredictions$tau_0 +
					(1 - changedPredictions$weight) * changedPredictions$tau_1
			)
		}
	}
)
