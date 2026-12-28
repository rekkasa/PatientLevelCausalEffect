makeCyclopsFixture <- function(
	rowIds = as.numeric(seq_len(12L)),
	covariateIds = c(101, 102),
	includeExtraRow = FALSE,
	missingMeansZero = "Y",
	duplicateTriplets = FALSE
) {
	allRowIds <- if (includeExtraRow) {
		c(rowIds, max(rowIds) + 1)
	} else {
		rowIds
	}
	nRows <- length(allRowIds)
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
						sin(seq_len(nRows))
					} else {
						cos(seq_len(nRows) * index)
					}
					data.frame(
						rowId = allRowIds,
						covariateId = rep.int(x = covariateIds[[index]], times = nRows),
						covariateValue = as.numeric(values),
						stringsAsFactors = FALSE
					)
				}
			)
		)
		if (duplicateTriplets && nrow(covariates) > 0L) {
			extra <- covariates[1L, , drop = FALSE]
			extra$covariateValue <- 0.5
			cancelRow <- data.frame(
				rowId = allRowIds[[1L]],
				covariateId = covariateIds[[1L]],
				covariateValue = -extra$covariateValue,
				stringsAsFactors = FALSE
			)
			covariates <- rbind(covariates, extra, cancelRow)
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
		rowId = allRowIds,
		subjectId = allRowIds + 1000,
		treatment = rep(x = c(0L, 1L), length.out = nRows),
		cohortDefinitionId = rep(x = c(20L, 10L), length.out = nRows),
		indexDate = as.Date(rep(x = "2020-01-01", times = nRows)),
		cohortEndDate = as.Date(rep(x = "2020-01-20", times = nRows)),
		observationPeriodStartDate = as.Date(rep(x = "2019-01-01", times = nRows)),
		observationPeriodEndDate = as.Date(rep(x = "2020-01-31", times = nRows)),
		followUpEndDate = as.Date(rep(x = "2020-01-20", times = nRows)),
		stringsAsFactors = FALSE
	)
	outcomeRows <- allRowIds[seq_len(min(2L, nRows))]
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
	y <- seq(from = -0.8, to = 0.8, length.out = length(orderedRowIds))
	modelPopulation <- data.frame(
		rowId = orderedRowIds,
		stringsAsFactors = FALSE
	)
	response <- data.frame(
		rowId = orderedRowIds,
		value = y,
		stringsAsFactors = FALSE
	)
	list(
		data = data,
		population = modelPopulation,
		response = response
	)
}

snapshotPlceData <- function(data) {
	list(
		covariates = PatientLevelCausalEffect:::collectTable(data$covariates),
		covariateRef = PatientLevelCausalEffect:::collectTable(data$covariateRef),
		analysisRef = PatientLevelCausalEffect:::collectTable(data$analysisRef),
		population = PatientLevelCausalEffect:::collectTable(data@population),
		outcomes = PatientLevelCausalEffect:::collectTable(data@outcomes)
	)
}

cyclopsTestDirectory <- function(envir = parent.frame()) {
	path <- tempfile(pattern = "cyclops-meta-model-")
	withr::defer(expr = unlink(x = path, recursive = TRUE), envir = envir)
	path
}

directCyclopsPredict <- function(fittedModel, data, population) {
	schema <- PatientLevelCausalEffect:::captureOutcomeFeatures(
		covariateRef = data$covariateRef,
		analysisRef = data$analysisRef
	)$schema
	covariates <- PatientLevelCausalEffect:::extractCyclopsCovariates(
		data = data,
		population = population,
		featureSchema = schema
	)
	newOutcomes <- data.frame(
		rowId = as.numeric(population$rowId),
		stringsAsFactors = FALSE
	)
	raw <- stats::predict(
		object = fittedModel,
		newOutcomes = newOutcomes,
		newCovariates = covariates
	)
	PatientLevelCausalEffect:::alignCyclopsPredictions(
		predictions = raw,
		requestedRowIds = population$rowId
	)
}

testthat::test_that(
	desc = "CyclopsLinearMetaModel validates settings and rejects predict before fit",
	code = {
		fixture <- makeCyclopsFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(
				priorType = "laplace",
				variance = 1,
				useCrossValidation = FALSE
			),
			control = Cyclops::createControl(noiseLevel = "silent")
		)
		model <- PatientLevelCausalEffect:::CyclopsLinearMetaModel$new(
			metaModelSettings = settings
		)
		testthat::expect_s3_class(object = model, class = "CyclopsLinearMetaModel")
		testthat::expect_false(object = model$isFitted())
		testthat::expect_identical(object = model$getSettings(), expected = settings)
		testthat::expect_error(
			object = model$predict(data = fixture$data, population = fixture$population),
			regexp = "Call fit"
		)

		testthat::expect_error(
			object = PatientLevelCausalEffect:::CyclopsLinearMetaModel$new(
				metaModelSettings = PatientLevelCausalEffect::createRandomForestMetaModelSettings()
			),
			regexp = "LinearRegressionMetaModelSettings"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::CyclopsLinearMetaModel$new(
				metaModelSettings = list()
			),
			regexp = "MetaModelSettings"
		)
		malformedPrior <- settings
		malformedPrior$prior <- list()
		testthat::expect_error(
			object = PatientLevelCausalEffect:::CyclopsLinearMetaModel$new(
				metaModelSettings = malformedPrior
			),
			regexp = "prior"
		)
		malformedControl <- settings
		malformedControl$control <- list()
		testthat::expect_error(
			object = PatientLevelCausalEffect:::CyclopsLinearMetaModel$new(
				metaModelSettings = malformedControl
			),
			regexp = "control"
		)
	}
)

testthat::test_that(
	desc = "CyclopsLinearMetaModel fits all fixed-variance priors and persists model.rds",
	code = {
		largeRowIds <- 2^40 + seq_len(12L)
		fixture <- makeCyclopsFixture(rowIds = largeRowIds)
		withr::defer(expr = Andromeda::close(fixture$data))
		originalData <- snapshotPlceData(fixture$data)
		originalPopulation <- fixture$population
		originalResponse <- fixture$response

		priors <- list(
			none = Cyclops::createPrior(priorType = "none"),
			laplace = Cyclops::createPrior(
				priorType = "laplace",
				variance = 1,
				useCrossValidation = FALSE
			),
			normal = Cyclops::createPrior(
				priorType = "normal",
				variance = 1,
				useCrossValidation = FALSE
			),
			elasticnet = Cyclops::createPrior(
				priorType = "elasticnet",
				variance = 1,
				laplaceFraction = 0.5,
				useCrossValidation = FALSE
			)
		)
		control <- Cyclops::createControl(noiseLevel = "silent")

		for (priorName in names(priors)) {
			settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
				prior = priors[[priorName]],
				control = control
			)
			model <- PatientLevelCausalEffect:::createLinearMetaModel(
				metaModelSettings = settings
			)
			outputDirectory <- cyclopsTestDirectory()
			fitted <- model$fit(
				data = fixture$data,
				population = fixture$population,
				outputDirectory = outputDirectory,
				response = fixture$response
			)

			testthat::expect_s3_class(object = fitted, class = "cyclopsFit")
			testthat::expect_identical(object = fitted$return_flag, expected = "SUCCESS")
			testthat::expect_true(object = model$isFitted())

			modelPath <- file.path(outputDirectory, "model.rds")
			testthat::expect_true(object = file.exists(modelPath))
			artifact <- readRDS(file = modelPath)
			testthat::expect_identical(
				object = names(artifact),
				expected = c("model", "outcomeType", "featureSchema", "settings")
			)
			testthat::expect_identical(object = artifact$outcomeType, expected = "continuous")
			testthat::expect_s3_class(object = artifact$model, class = "cyclopsFit")
			testthat::expect_s3_class(
				object = artifact$featureSchema,
				class = "PlceFeatureSchema"
			)
			testthat::expect_identical(object = artifact$settings, expected = settings)

			predictions <- model$predict(
				data = fixture$data,
				population = fixture$population
			)
			expectedDirect <- directCyclopsPredict(
				fittedModel = fitted,
				data = fixture$data,
				population = fixture$population
			)
			expectedReloaded <- directCyclopsPredict(
				fittedModel = artifact$model,
				data = fixture$data,
				population = fixture$population
			)
			testthat::expect_equal(object = predictions, expected = expectedDirect)
			testthat::expect_equal(object = predictions, expected = expectedReloaded)
			testthat::expect_identical(object = names(predictions), expected = NULL)
		}

		testthat::expect_identical(
			object = snapshotPlceData(fixture$data),
			expected = originalData
		)
		testthat::expect_identical(object = fixture$population, expected = originalPopulation)
		testthat::expect_identical(object = fixture$response, expected = originalResponse)
	}
)

testthat::test_that(
	desc = "CyclopsLinearMetaModel cross-validation fits are deterministic with fixed seed",
	code = {
		fixture <- makeCyclopsFixture()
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
				seed = 19L,
				noiseLevel = "silent"
			)
		)
		modelA <- PatientLevelCausalEffect:::createLinearMetaModel(settings)
		modelB <- PatientLevelCausalEffect:::createLinearMetaModel(settings)
		dirA <- cyclopsTestDirectory()
		dirB <- cyclopsTestDirectory()

		fitA <- modelA$fit(
			data = fixture$data,
			population = fixture$population,
			outputDirectory = dirA,
			response = fixture$response
		)
		fitB <- modelB$fit(
			data = fixture$data,
			population = fixture$population,
			outputDirectory = dirB,
			response = fixture$response
		)
		testthat::expect_identical(object = fitA$return_flag, expected = "SUCCESS")
		testthat::expect_identical(object = fitB$return_flag, expected = "SUCCESS")
		testthat::expect_identical(object = stats::coef(fitA), expected = stats::coef(fitB))
		testthat::expect_identical(
			object = modelA$predict(data = fixture$data, population = fixture$population),
			expected = modelB$predict(data = fixture$data, population = fixture$population)
		)
	}
)

testthat::test_that(
	desc = "CyclopsLinearMetaModel handles 1-covariate, 0-covariate, and duplicate triplet designs",
	code = {
		control <- Cyclops::createControl(noiseLevel = "silent")
		noneSettings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(priorType = "none"),
			control = control
		)

		oneFixture <- makeCyclopsFixture(covariateIds = 101)
		withr::defer(expr = Andromeda::close(oneFixture$data))
		oneModel <- PatientLevelCausalEffect:::createLinearMetaModel(noneSettings)
		oneFit <- oneModel$fit(
			data = oneFixture$data,
			population = oneFixture$population,
			outputDirectory = cyclopsTestDirectory(),
			response = oneFixture$response
		)
		testthat::expect_identical(object = oneFit$return_flag, expected = "SUCCESS")
		testthat::expect_equal(
			object = oneModel$predict(
				data = oneFixture$data,
				population = oneFixture$population
			),
			expected = directCyclopsPredict(
				fittedModel = oneFit,
				data = oneFixture$data,
				population = oneFixture$population
			)
		)

		zeroFixture <- makeCyclopsFixture(covariateIds = numeric())
		withr::defer(expr = Andromeda::close(zeroFixture$data))
		zeroModel <- PatientLevelCausalEffect:::createLinearMetaModel(noneSettings)
		zeroFit <- zeroModel$fit(
			data = zeroFixture$data,
			population = zeroFixture$population,
			outputDirectory = cyclopsTestDirectory(),
			response = zeroFixture$response
		)
		testthat::expect_identical(object = zeroFit$return_flag, expected = "SUCCESS")
		testthat::expect_length(object = stats::coef(zeroFit), n = 1L)
		zeroPredictions <- testthat::expect_no_warning(
			object = zeroModel$predict(
				data = zeroFixture$data,
				population = zeroFixture$population
			)
		)
		testthat::expect_equal(
			object = zeroPredictions,
			expected = rep.int(
				x = mean(zeroFixture$response$value),
				times = nrow(zeroFixture$population)
			),
			tolerance = 1e-6
		)

		dupFixture <- makeCyclopsFixture(duplicateTriplets = TRUE)
		withr::defer(expr = Andromeda::close(dupFixture$data))
		extracted <- PatientLevelCausalEffect:::extractCyclopsCovariates(
			data = dupFixture$data,
			population = dupFixture$population,
			featureSchema = PatientLevelCausalEffect:::captureOutcomeFeatures(
				covariateRef = dupFixture$data$covariateRef,
				analysisRef = dupFixture$data$analysisRef
			)$schema
		)
		sparse <- PatientLevelCausalEffect::toSparseMatrix(
			data = dupFixture$data,
			population = dupFixture$population
		)
		testthat::expect_true(object = all(extracted$covariateValue != 0))
		sparseTriplets <- Matrix::summary(sparse$dataMatrix)
		sparseDf <- data.frame(
			rowId = sparse$population$rowId[sparseTriplets$i],
			covariateId = sparse$covariateMap$covariateId[sparseTriplets$j],
			covariateValue = sparseTriplets$x,
			stringsAsFactors = FALSE
		)
		sparseDf <- sparseDf[order(sparseDf$rowId, sparseDf$covariateId), , drop = FALSE]
		extractedSorted <- extracted[
			order(extracted$rowId, extracted$covariateId),
			,
			drop = FALSE
		]
		rownames(sparseDf) <- NULL
		rownames(extractedSorted) <- NULL
		testthat::expect_equal(object = extractedSorted, expected = sparseDf)
	}
)

testthat::test_that(
	desc = "CyclopsLinearMetaModel aligns prediction features and rejects incompatible schemas",
	code = {
		fixture <- makeCyclopsFixture(covariateIds = c(101, 102), missingMeansZero = "Y")
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(priorType = "none"),
			control = Cyclops::createControl(noiseLevel = "silent")
		)
		model <- PatientLevelCausalEffect:::createLinearMetaModel(settings)
		fitted <- model$fit(
			data = fixture$data,
			population = fixture$population,
			outputDirectory = cyclopsTestDirectory(),
			response = fixture$response
		)
		baseline <- model$predict(data = fixture$data, population = fixture$population)

		reorderedData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(reorderedData))
		reorderedRef <- PatientLevelCausalEffect:::collectTable(reorderedData$covariateRef)
		reorderedData$covariateRef <- reorderedRef[c(2L, 1L), , drop = FALSE]
		testthat::expect_equal(
			object = model$predict(data = reorderedData, population = fixture$population),
			expected = baseline
		)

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

		absentData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(absentData))
		absentCov <- PatientLevelCausalEffect:::collectTable(absentData$covariates)
		absentRef <- PatientLevelCausalEffect:::collectTable(absentData$covariateRef)
		absentData$covariates <- absentCov[absentCov$covariateId == 101, , drop = FALSE]
		absentData$covariateRef <- absentRef[absentRef$covariateId == 101, , drop = FALSE]
		zeroedData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(zeroedData))
		zeroedData$covariates <- absentCov[absentCov$covariateId == 101, , drop = FALSE]
		testthat::expect_equal(
			object = model$predict(data = absentData, population = fixture$population),
			expected = model$predict(data = zeroedData, population = fixture$population)
		)

		emptyCovData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(emptyCovData))
		emptyCovData$covariates <- absentCov[0L, , drop = FALSE]
		testthat::expect_equal(
			object = model$predict(data = emptyCovData, population = fixture$population),
			expected = rep.int(
				x = unname(stats::coef(fitted)[["(Intercept)"]]),
				times = nrow(fixture$population)
			)
		)

		badConceptData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(badConceptData))
		badConceptRef <- PatientLevelCausalEffect:::collectTable(badConceptData$covariateRef)
		badConceptRef$conceptId[1L] <- 777
		badConceptData$covariateRef <- badConceptRef
		testthat::expect_error(
			object = model$predict(data = badConceptData, population = fixture$population),
			regexp = "conceptId"
		)

		badAnalysisIdData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(badAnalysisIdData))
		badAnalysisIdRef <- PatientLevelCausalEffect:::collectTable(badAnalysisIdData$covariateRef)
		badAnalysisIdRef$analysisId[1L] <- 2L
		badAnalysisIdData$covariateRef <- badAnalysisIdRef
		testthat::expect_error(
			object = model$predict(data = badAnalysisIdData, population = fixture$population),
			regexp = "analysisId"
		)

		badAnalysisRefData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(badAnalysisRefData))
		badAnalysisRef <- PatientLevelCausalEffect:::collectTable(badAnalysisRefData$analysisRef)
		badAnalysisRef$startDay[1L] <- -60L
		badAnalysisRefData$analysisRef <- badAnalysisRef
		testthat::expect_error(
			object = model$predict(data = badAnalysisRefData, population = fixture$population),
			regexp = "startDay"
		)

		orphanData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(orphanData))
		orphanCov <- PatientLevelCausalEffect:::collectTable(orphanData$covariates)
		orphanData$covariates <- rbind(
			orphanCov,
			data.frame(
				rowId = fixture$population$rowId[[1L]],
				covariateId = 888,
				covariateValue = 1,
				stringsAsFactors = FALSE
			)
		)
		testthat::expect_error(
			object = model$predict(data = orphanData, population = fixture$population),
			regexp = "covariateRef\\$covariateId"
		)

		nonFiniteData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(nonFiniteData))
		nonFiniteCov <- PatientLevelCausalEffect:::collectTable(nonFiniteData$covariates)
		nonFiniteCov$covariateValue[1L] <- Inf
		nonFiniteData$covariates <- nonFiniteCov
		testthat::expect_error(
			object = model$predict(data = nonFiniteData, population = fixture$population),
			regexp = "finite numeric"
		)

		strictFixture <- makeCyclopsFixture(covariateIds = c(101, 102), missingMeansZero = "N")
		withr::defer(expr = Andromeda::close(strictFixture$data))
		strictModel <- PatientLevelCausalEffect:::createLinearMetaModel(settings)
		strictModel$fit(
			data = strictFixture$data,
			population = strictFixture$population,
			outputDirectory = cyclopsTestDirectory(),
			response = strictFixture$response
		)
		strictAbsentData <- PatientLevelCausalEffect:::copyPlceData(strictFixture$data)
		withr::defer(expr = Andromeda::close(strictAbsentData))
		strictCov <- PatientLevelCausalEffect:::collectTable(strictAbsentData$covariates)
		strictRef <- PatientLevelCausalEffect:::collectTable(strictAbsentData$covariateRef)
		strictAbsentData$covariates <- strictCov[strictCov$covariateId == 101, , drop = FALSE]
		strictAbsentData$covariateRef <- strictRef[strictRef$covariateId == 101, , drop = FALSE]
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
	desc = "CyclopsLinearMetaModel enforces CV size preconditions before creating outputDirectory",
	code = {
		fixture <- makeCyclopsFixture(rowIds = as.numeric(seq_len(4L)))
		withr::defer(expr = Andromeda::close(fixture$data))

		tooFewForFold <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(priorType = "laplace", useCrossValidation = TRUE),
			control = Cyclops::createControl(
				cvType = "auto",
				fold = 5L,
				minCVData = 2L,
				noiseLevel = "silent"
			)
		)
		foldDir <- tempfile(pattern = "cyclops-cv-fold-")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::createLinearMetaModel(tooFewForFold)$fit(
				data = fixture$data,
				population = fixture$population,
				outputDirectory = foldDir,
				response = fixture$response
			),
			regexp = "control\\$fold"
		)
		testthat::expect_false(object = dir.exists(foldDir))

		tooFewForMinCv <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(priorType = "laplace", useCrossValidation = TRUE),
			control = Cyclops::createControl(
				cvType = "auto",
				fold = 3L,
				minCVData = 5L,
				noiseLevel = "silent"
			)
		)
		minCvDir <- tempfile(pattern = "cyclops-cv-min-")
		testthat::expect_error(
			object = PatientLevelCausalEffect:::createLinearMetaModel(tooFewForMinCv)$fit(
				data = fixture$data,
				population = fixture$population,
				outputDirectory = minCvDir,
				response = fixture$response
			),
			regexp = "control\\$minCVData"
		)
		testthat::expect_false(object = dir.exists(minCvDir))
	}
)

testthat::test_that(
	desc = "CyclopsLinearMetaModel preserves prior fitted state on failures and emits lifecycle events",
	code = {
		fixture <- makeCyclopsFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		settings <- PatientLevelCausalEffect::createLinearRegressionMetaModelSettings(
			prior = Cyclops::createPrior(priorType = "none"),
			control = Cyclops::createControl(noiseLevel = "silent")
		)
		model <- PatientLevelCausalEffect:::createLinearMetaModel(settings)

		events <- character()
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields = list()) {
				events <<- c(events, event)
				invisible(NULL)
			},
			.package = "PatientLevelCausalEffect"
		)

		initialDir <- cyclopsTestDirectory()
		initialFit <- model$fit(
			data = fixture$data,
			population = fixture$population,
			outputDirectory = initialDir,
			response = fixture$response
		)
		baseline <- model$predict(data = fixture$data, population = fixture$population)
		testthat::expect_identical(
			object = events,
			expected = c(
				"outcome_model.fit.started",
				"outcome_model.fit.completed",
				"outcome_model.predict.started",
				"outcome_model.predict.completed"
			)
		)

		nonConverged <- initialFit
		nonConverged$return_flag <- "MAX_ITERATIONS"
		local({
			events <- character()
			testthat::local_mocked_bindings(
				logPlceEvent = function(level, event, fields = list()) {
					events <<- c(events, event)
					invisible(NULL)
				},
				.package = "PatientLevelCausalEffect"
			)
			testthat::local_mocked_bindings(
				fitCyclopsModel = function(...) nonConverged,
				.package = "Cyclops"
			)
			badDir <- cyclopsTestDirectory()
			testthat::expect_error(
				object = model$fit(
					data = fixture$data,
					population = fixture$population,
					outputDirectory = badDir,
					response = fixture$response
				),
				regexp = "converged"
			)
			testthat::expect_false(object = file.exists(file.path(badDir, "model.rds")))
			testthat::expect_true(object = model$isFitted())
			testthat::expect_equal(
				object = model$predict(data = fixture$data, population = fixture$population),
				expected = baseline
			)
			testthat::expect_identical(
				object = events,
				expected = c(
					"outcome_model.fit.started",
					"outcome_model.fit.failed",
					"outcome_model.predict.started",
					"outcome_model.predict.completed"
				)
			)
		})

		naCoefFit <- initialFit
		naCoefFit$estimation$estimate[[1L]] <- NA_real_
		local({
			testthat::local_mocked_bindings(
				fitCyclopsModel = function(...) naCoefFit,
				.package = "Cyclops"
			)
			naDir <- cyclopsTestDirectory()
			testthat::expect_error(
				object = model$fit(
					data = fixture$data,
					population = fixture$population,
					outputDirectory = naDir,
					response = fixture$response
				),
				regexp = "converged"
			)
			testthat::expect_false(object = file.exists(file.path(naDir, "model.rds")))
			testthat::expect_equal(
				object = model$predict(data = fixture$data, population = fixture$population),
				expected = baseline
			)
		})

		fitFailure <- structure(
			.Data = list(message = "cyclops fit boom", call = NULL),
			class = c("cyclopsTestError", "error", "condition")
		)
		local({
			events <- character()
			testthat::local_mocked_bindings(
				logPlceEvent = function(level, event, fields = list()) {
					events <<- c(events, event)
					invisible(NULL)
				},
				.package = "PatientLevelCausalEffect"
			)
			testthat::local_mocked_bindings(
				fitCyclopsModel = function(...) stop(fitFailure),
				.package = "Cyclops"
			)
			failDir <- cyclopsTestDirectory()
			caught <- tryCatch(
				expr = model$fit(
					data = fixture$data,
					population = fixture$population,
					outputDirectory = failDir,
					response = fixture$response
				),
				error = identity
			)
			testthat::expect_identical(object = caught, expected = fitFailure)
			testthat::expect_false(object = file.exists(file.path(failDir, "model.rds")))
			testthat::expect_true(object = model$isFitted())
			testthat::expect_identical(
				object = events,
				expected = c("outcome_model.fit.started", "outcome_model.fit.failed")
			)
		})

		local({
			saveFailDir <- cyclopsTestDirectory()
			testthat::local_mocked_bindings(
				fitCyclopsModel = function(...) {
					dir.create(path = file.path(saveFailDir, "model.rds"))
					initialFit
				},
				.package = "Cyclops"
			)
			testthat::expect_error(
				object = suppressWarnings(model$fit(
					data = fixture$data,
					population = fixture$population,
					outputDirectory = saveFailDir,
					response = fixture$response
				))
			)
			testthat::expect_true(object = model$isFitted())
			testthat::expect_equal(
				object = model$predict(data = fixture$data, population = fixture$population),
				expected = baseline
			)
		})

		local({
			events <- character()
			testthat::local_mocked_bindings(
				logPlceEvent = function(level, event, fields = list()) {
					events <<- c(events, event)
					invisible(NULL)
				},
				.package = "PatientLevelCausalEffect"
			)
			testthat::local_mocked_bindings(
				predict = function(...) rlang::abort("predict boom"),
				.package = "stats"
			)
			testthat::expect_error(
				object = model$predict(data = fixture$data, population = fixture$population),
				regexp = "predict boom"
			)
			testthat::expect_identical(
				object = events,
				expected = c("outcome_model.predict.started", "outcome_model.predict.failed")
			)
		})
		testthat::expect_equal(
			object = model$predict(data = fixture$data, population = fixture$population),
			expected = baseline
		)

		local({
			testthat::local_mocked_bindings(
				logPlceEvent = function(...) rlang::abort("logging boom"),
				.package = "PatientLevelCausalEffect"
			)
			testthat::local_mocked_bindings(
				fitCyclopsModel = function(...) stop(fitFailure),
				.package = "Cyclops"
			)
			logFailDir <- cyclopsTestDirectory()
			caught <- tryCatch(
				expr = model$fit(
					data = fixture$data,
					population = fixture$population,
					outputDirectory = logFailDir,
					response = fixture$response
				),
				error = identity
			)
			testthat::expect_identical(object = caught, expected = fitFailure)

			testthat::local_mocked_bindings(
				predict = function(...) rlang::abort("primary predict error"),
				.package = "stats"
			)
			testthat::expect_error(
				object = model$predict(data = fixture$data, population = fixture$population),
				regexp = "primary predict error"
			)
		})
	}
)

testthat::test_that(
	desc = "Cyclops internal helpers validate covariates, fits, and prediction alignment",
	code = {
		fixture <- makeCyclopsFixture()
		withr::defer(expr = Andromeda::close(fixture$data))
		schema <- PatientLevelCausalEffect:::captureOutcomeFeatures(
			covariateRef = fixture$data$covariateRef,
			analysisRef = fixture$data$analysisRef
		)$schema

		temporalData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(temporalData))
		temporalCov <- PatientLevelCausalEffect:::collectTable(temporalData$covariates)
		temporalCov$timeId <- 1L
		temporalData$covariates <- temporalCov
		testthat::expect_error(
			object = PatientLevelCausalEffect:::extractCyclopsCovariates(
				data = temporalData,
				population = fixture$population,
				featureSchema = schema
			),
			regexp = "non-temporal"
		)

		aggregatedData <- PatientLevelCausalEffect:::copyPlceData(fixture$data)
		withr::defer(expr = Andromeda::close(aggregatedData))
		aggregatedData$covariatesContinuous <- data.frame(
			covariateId = numeric(),
			stringsAsFactors = FALSE
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::extractCyclopsCovariates(
				data = aggregatedData,
				population = fixture$population,
				featureSchema = schema
			),
			regexp = "non-aggregated"
		)

		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateFittedCyclopsModel(list()),
			regexp = "converged"
		)
		fakeFit <- structure(
			.Data = list(return_flag = "SUCCESS", coefficient = c("(Intercept)" = Inf)),
			class = "cyclopsFit"
		)
		testthat::local_mocked_bindings(
			coef = function(object, ...) object$coefficient,
			.package = "stats"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateFittedCyclopsModel(fakeFit),
			regexp = "converged"
		)
		fakeFit$coefficient <- numeric()
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateFittedCyclopsModel(fakeFit),
			regexp = "converged"
		)

		largeIds <- c(2^40 + 2, 2^40 + 1)
		namedPreds <- stats::setNames(
			object = c(0.1, 0.2),
			nm = format(rev(largeIds), scientific = FALSE)
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::alignCyclopsPredictions(
				predictions = namedPreds,
				requestedRowIds = largeIds
			),
			expected = c(0.2, 0.1)
		)
		badPreds <- list(
			wrongLength = stats::setNames(c(0.1), "1"),
			unnamed = c(0.1, 0.2),
			matrixShape = matrix(c(0.1, 0.2), nrow = 1L, dimnames = list(NULL, c("1", "2"))),
			nonNumericNames = stats::setNames(c(0.1, 0.2), c("a", "b")),
			fractionalNames = stats::setNames(c(0.1, 0.2), c("1.5", "2")),
			duplicatedNames = stats::setNames(c(0.1, 0.2), c("1", "1")),
			missingRow = stats::setNames(c(0.1, 0.2), c("1", "999")),
			nonFiniteValue = stats::setNames(c(0.1, Inf), as.character(largeIds))
		)
		for (candidate in badPreds) {
			testthat::expect_error(
				object = PatientLevelCausalEffect:::alignCyclopsPredictions(
					predictions = candidate,
					requestedRowIds = largeIds
				),
				regexp = "one finite numeric result"
			)
		}
	}
)
