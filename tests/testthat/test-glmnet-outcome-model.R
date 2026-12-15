makeGlmnetFixture <- function(covariateIds = c(101, 102)) {
	rowIds <- as.numeric(seq_len(96L))
	treatment <- rep(x = c(0L, 1L), each = 48L)
	x1 <- rep(x = seq(from = -2, to = 2, length.out = 24L), times = 4L)
	x2 <- sin(rowIds * 1.7)
	labels <- as.integer((rowIds %% 7L) < (2L + treatment + as.integer(x1 > 0)))
	featureValues <- as.numeric(unlist(
		x = rep(x = list(x1, x2), length.out = length(covariateIds)),
		use.names = FALSE
	))
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L, aggregated = FALSE, temporal = FALSE
	)
	covariateData[["covariates"]] <- data.frame(
		rowId = rep(x = rowIds, times = length(covariateIds)),
		covariateId = rep(x = covariateIds, each = length(rowIds)),
		covariateValue = featureValues
	)
	covariateData[["covariateRef"]] <- data.frame(
		covariateId = covariateIds,
		covariateName = if (length(covariateIds) == 0L) {
			character(0)
		} else {
			paste0("Feature ", covariateIds)
		},
		analysisId = rep.int(1, times = length(covariateIds)),
		conceptId = rep.int(0, times = length(covariateIds))
	)
	covariateData[["analysisRef"]] <- data.frame(
		analysisId = 1, analysisName = "Baseline", domainId = "Measurement",
		startDay = -30, endDay = -1, isBinary = "N", missingMeansZero = "Y"
	)
	population <- data.frame(
		rowId = rowIds, subjectId = rowIds + 1000, treatment = treatment,
		cohortDefinitionId = ifelse(test = treatment == 1L, yes = 10, no = 20),
		indexDate = as.Date(rep(x = "2020-01-01", times = 96L)),
		cohortEndDate = as.Date(rep(x = "2020-02-01", times = 96L)),
		observationPeriodStartDate = as.Date(rep(x = "2019-01-01", times = 96L)),
		observationPeriodEndDate = as.Date(rep(x = "2020-03-01", times = 96L)),
		followUpEndDate = as.Date(rep(x = "2020-02-01", times = 96L))
	)
	outcomes <- data.frame(
		rowId = rowIds[labels == 1L], outcomeId = 30,
		outcomeDate = as.Date("2020-01-06"), daysToEvent = 5L
	)
	data <- PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData, population = population, outcomes = outcomes,
		studySettings = PatientLevelCausalEffect::createPlceStudySettings(
			targetId = 10L, comparatorId = 20L, outcomeIds = 30L, riskWindowEnd = 14L
		)
	)
	list(
		data = data,
		population = PatientLevelCausalEffect:::deriveTrainingPopulation(data = data, outcomeId = 30L),
		response = data.frame(rowId = rowIds, value = 3 + 2 * x1 - x2 + cos(rowIds))
	)
}

glmnetTestDirectory <- function(envir = parent.frame()) {
	path <- tempfile(pattern = "glmnet-outcome-")
	withr::defer(expr = unlink(x = path, recursive = TRUE), envir = envir)
	path
}

testthat::test_that(desc = "glmnet construction validates settings and unfitted state", code = {
	settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.02)
	model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(outcomeModelSettings = settings)
	testthat::expect_false(model$isFitted())
	testthat::expect_identical(object = model$getSettings(), expected = settings)
	testthat::expect_error(
		object = PatientLevelCausalEffect:::GlmnetOutcomeModel$new(outcomeModelSettings = list()),
		regexp = "outcomeModelSettings"
	)
	plpSettings <- PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
		modelSettings = structure(.Data = list(), class = "modelSettings")
	)
	testthat::expect_error(
		object = PatientLevelCausalEffect:::GlmnetOutcomeModel$new(outcomeModelSettings = plpSettings),
		regexp = "GlmnetOutcomeModelSettings"
	)
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	testthat::expect_error(
		object = model$predict(data = fixture$data, population = fixture$population),
		regexp = "Call fit"
	)
})

testthat::test_that(desc = "real binomial and Gaussian fits persist explicit and CV penalties", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	originalPopulation <- fixture$population
	originalCovariates <- PatientLevelCausalEffect:::collectTable(fixture$data$covariates)
	originalRef <- PatientLevelCausalEffect:::collectTable(fixture$data$covariateRef)
	for (outcomeType in c("binary", "continuous")) {
		cvFits <- list()
		for (configuration in list(
			list(lambda = NULL, lambdaSelection = "lambda.1se"),
			list(lambda = NULL, lambdaSelection = "lambda.min"),
			list(lambda = 0.02, lambdaSelection = "lambda.min")
		)) {
			useCv <- is.null(configuration$lambda)
			settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
				outcomeType = outcomeType, alpha = 0.5,
				lambda = configuration$lambda, nfolds = 3L, seed = 19L,
				lambdaSelection = configuration$lambdaSelection
			)
			model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(outcomeModelSettings = settings)
			path <- glmnetTestDirectory()
			response <- if (outcomeType == "continuous") {
				fixture$response[96:1, ]
			} else {
				NULL
			}
			withr::local_seed(seed = 47L)
			rngBefore <- .Random.seed
			fitted <- model$fit(
				data = fixture$data, population = fixture$population,
				outputDirectory = path, response = response
			)
			testthat::expect_identical(object = .Random.seed, expected = rngBefore)
			testthat::expect_s3_class(
				object = fitted,
				class = if (useCv) {
					"cv.glmnet"
				} else {
					"glmnet"
				}
			)
			testthat::expect_true(model$isFitted())
			artifact <- readRDS(file = file.path(path, "model.rds"))
			testthat::expect_identical(object = artifact$model, expected = fitted)
			testthat::expect_identical(object = artifact$settings, expected = settings)
			testthat::expect_identical(
				object = artifact$settings$lambdaSelection,
				expected = configuration$lambdaSelection
			)
			testthat::expect_identical(object = artifact$outcomeType, expected = outcomeType)
			testthat::expect_equal(
				object = artifact$featureSchema$covariateIds, expected = c(101, 102)
			)
			testthat::expect_true(object = is.numeric(artifact$selectedLambda) &&
				length(artifact$selectedLambda) == 1L &&
				is.finite(artifact$selectedLambda) && artifact$selectedLambda > 0)
			testthat::expect_identical(
				object = artifact$selectedLambda,
				expected = if (useCv) {
					fitted[[configuration$lambdaSelection]]
				} else {
					settings$lambda
				}
			)
			predictionPopulation <- fixture$population[c(81, 4, 72, 15, 2), "rowId", drop = FALSE]
			predictions <- model$predict(data = fixture$data, population = predictionPopulation)
			x <- PatientLevelCausalEffect::toSparseMatrix(
				data = fixture$data, population = predictionPopulation
			)$dataMatrix
			colnames(x) <- c("101", "102")
			testthat::expect_equal(object = predictions, expected = as.numeric(stats::predict(
				object = fitted, newx = x, s = as.numeric(artifact$selectedLambda),
				type = "response"
			)))
			testthat::expect_true(all(is.finite(predictions)))
			if (outcomeType == "binary") {
				testthat::expect_true(all(predictions >= 0 & predictions <= 1))
			} else {
				testthat::expect_true(any(predictions > 1 | predictions < 0))
			}
			allPredictions <- model$predict(data = fixture$data, population = fixture$population)
			testthat::expect_equal(
				object = predictions, expected = allPredictions[c(81, 4, 72, 15, 2)]
			)
			if (useCv) {
				cvFits[[configuration$lambdaSelection]] <- list(
					fitted = fitted, predictions = predictions
				)
				repeated <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(outcomeModelSettings = settings)
				repeatedFit <- repeated$fit(
					data = fixture$data, population = fixture$population,
					response = response, outputDirectory = glmnetTestDirectory()
				)
				testthat::expect_identical(
					object = repeatedFit[[configuration$lambdaSelection]],
					expected = artifact$selectedLambda
				)
				testthat::expect_equal(
					object = repeated$predict(data = fixture$data, population = predictionPopulation),
					expected = predictions
				)
			}
			fixture$data[["covariateRef"]] <- originalRef[2:1, , drop = FALSE]
			testthat::expect_equal(
				object = model$predict(data = fixture$data, population = predictionPopulation),
				expected = predictions
			)
			fixture$data[["covariateRef"]] <- originalRef
		}
		testthat::expect_false(object = identical(
			x = cvFits$lambda.1se$fitted$lambda.min,
			y = cvFits$lambda.1se$fitted$lambda.1se
		))
		testthat::expect_gt(
			object = abs(cvFits$lambda.1se$fitted$lambda.min - cvFits$lambda.1se$fitted$lambda.1se),
			expected = 0
		)
		testthat::expect_true(object = any(
			cvFits$lambda.1se$predictions != cvFits$lambda.min$predictions
		))
	}
	testthat::expect_identical(object = fixture$population, expected = originalPopulation)
	testthat::expect_identical(
		object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates), expected = originalCovariates
	)
})

testthat::test_that(desc = "glmnet forwards sparse matrices, keyed responses and CV controls", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	received <- list()
	realGlmnet <- glmnet::glmnet
	realCv <- glmnet::cv.glmnet
	testthat::local_mocked_bindings(
		glmnet = function(...) {
			received$explicit <<- list(...)
			do.call(what = realGlmnet, args = list(...))
		},
		cv.glmnet = function(...) {
			received$cv <<- list(...)
			do.call(what = realCv, args = list(...))
		},
		.package = "glmnet"
	)
	for (useCv in c(FALSE, TRUE)) {
		settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			outcomeType = "continuous", alpha = 0.3,
			lambda = if (useCv) {
				NULL
			} else {
				0.04
			}, nfolds = 4L, seed = 23L
		)
		model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(outcomeModelSettings = settings)
		population <- fixture$population[96:1, "rowId", drop = FALSE]
		model$fit(
			data = fixture$data, population = population,
			response = fixture$response, outputDirectory = glmnetTestDirectory()
		)
		arguments <- if (useCv) {
			received$cv
		} else {
			received$explicit
		}
		testthat::expect_s4_class(object = arguments$x, class = "dgCMatrix")
		testthat::expect_identical(object = colnames(arguments$x), expected = c("101", "102"))
		testthat::expect_equal(object = arguments$y, expected = fixture$response$value[96:1])
		testthat::expect_identical(object = arguments$family, expected = "gaussian")
		testthat::expect_identical(object = arguments$alpha, expected = 0.3)
		testthat::expect_true(arguments$standardize)
		if (useCv) {
			testthat::expect_identical(object = arguments$nfolds, expected = 4L)
			testthat::expect_identical(object = arguments$type.measure, expected = "deviance")
			testthat::expect_identical(
				object = arguments$foldid,
				expected = PatientLevelCausalEffect:::createGlmnetFolds(y = arguments$y, settings = settings)
			)
		} else {
			testthat::expect_identical(object = arguments$lambda, expected = 0.04)
		}
	}
})

testthat::test_that(desc = "continuous responses require exact unique keys and finite plain values", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
		outcomeModelSettings = PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			outcomeType = "continuous", lambda = 0.02
		)
	)
	response <- fixture$response
	invalidResponses <- list(
		NULL, response$value, response[, 2:1], transform(`_data` = response, extra = 1),
		response[-1, ], rbind(response, data.frame(rowId = 999, value = 1)),
		transform(`_data` = response, rowId = rep(x = 1, times = 96L)),
		transform(`_data` = response, rowId = replace(x = rowId, list = 1, values = 999)),
		transform(`_data` = response, rowId = replace(x = rowId, list = 1, values = NA_real_)),
		transform(`_data` = response, value = as.character(value)),
		transform(`_data` = response, value = replace(x = value, list = 1, values = NA_real_)),
		transform(`_data` = response, value = replace(x = value, list = 1, values = Inf)),
		transform(`_data` = response, value = replace(x = value, list = 1, values = NaN)),
		transform(`_data` = response, value = as.Date(x = value, origin = "1970-01-01")),
		transform(`_data` = response, value = I(matrix(data = value, ncol = 1L)))
	)
	for (invalidResponse in invalidResponses) {
		path <- glmnetTestDirectory()
		testthat::expect_error(object = model$fit(
			data = fixture$data, population = fixture$population,
			response = invalidResponse, outputDirectory = path
		), regexp = "response")
		testthat::expect_false(model$isFitted())
		testthat::expect_false(dir.exists(path))
	}
})

testthat::test_that(desc = "binary fitting rejects responses and invalid labels before writing", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
		outcomeModelSettings = PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.02)
	)
	testthat::expect_error(object = model$fit(
		data = fixture$data, population = fixture$population,
		response = fixture$response, outputDirectory = glmnetTestDirectory()
	), regexp = "response must be NULL")
	for (labels in list(
		rep(x = 0L, times = 96L), rep(x = 1L, times = 96L), rep(x = 2L, times = 96L),
		replace(x = fixture$population$outcomeCount, list = 1, values = NA_integer_)
	)) {
		population <- fixture$population
		population$outcomeCount <- labels
		testthat::expect_error(object = model$fit(
			data = fixture$data, population = population, outputDirectory = glmnetTestDirectory()
		), regexp = "outcomeCount")
	}
	testthat::expect_error(object = model$fit(
		data = fixture$data, population = fixture$population[, "rowId", drop = FALSE],
		outputDirectory = glmnetTestDirectory()
	), regexp = "columns")
	testthat::expect_false(model$isFitted())
})

testthat::test_that(desc = "CV folds are stratified balanced deterministic and preserve RNG", code = {
	withr::local_seed(seed = 101L)
	rngBefore <- .Random.seed
	for (outcomeType in c("binary", "continuous")) {
		settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			outcomeType = outcomeType, nfolds = 5L, seed = 23L
		)
		y <- if (outcomeType == "binary") {
			rep(x = c(0, 1), times = c(43L, 53L))
		} else {
			seq_len(96L)
		}
		folds <- PatientLevelCausalEffect:::createGlmnetFolds(y = y, settings = settings)
		testthat::expect_identical(object = .Random.seed, expected = rngBefore)
		testthat::expect_identical(
			object = folds, expected = PatientLevelCausalEffect:::createGlmnetFolds(y = y, settings = settings)
		)
		testthat::expect_setequal(object = folds, expected = seq_len(5L))
		groups <- if (outcomeType == "binary") {
			split(x = folds, f = y)
		} else {
			list(folds)
		}
		for (group in groups) {
			sizes <- tabulate(bin = group, nbins = 5L)
			testthat::expect_lte(object = max(sizes) - min(sizes), expected = 1L)
			testthat::expect_true(all(sizes > 0L))
		}
		testthat::expect_error(
			object = PatientLevelCausalEffect:::createGlmnetFolds(y = c(0, 0, 1, 1), settings = settings),
			regexp = "Insufficient rows"
		)
	}
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(nfolds = 60L)
	model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(outcomeModelSettings = settings)
	path <- glmnetTestDirectory()
	testthat::expect_error(object = model$fit(
		data = fixture$data, population = fixture$population, outputDirectory = path
	), regexp = "Insufficient rows")
	testthat::expect_false(dir.exists(path))
	settings$lambda <- 0.02
	model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(outcomeModelSettings = settings)
	testthat::expect_s3_class(object = model$fit(
		data = fixture$data, population = fixture$population, outputDirectory = path
	), class = "glmnet")
})

testthat::test_that(desc = "prediction aligns changed feature references to the fitted schema", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	extraFixture <- makeGlmnetFixture(covariateIds = c(101, 102, 103))
	withr::defer(Andromeda::close(extraFixture$data))
	missingFixture <- makeGlmnetFixture(covariateIds = 101)
	withr::defer(Andromeda::close(missingFixture$data))
	emptyFixture <- makeGlmnetFixture(covariateIds = numeric())
	withr::defer(Andromeda::close(emptyFixture$data))
	predictionPopulation <- fixture$population[c(81, 4, 72), "rowId", drop = FALSE]
	expectedX <- PatientLevelCausalEffect::toSparseMatrix(
		data = fixture$data, population = predictionPopulation
	)$dataMatrix
	colnames(expectedX) <- c("101", "102")
	expectedSummary <- Matrix::summary(expectedX)
	sharedSummary <- expectedSummary[expectedSummary$j == 1L, ]
	expectedMissingX <- Matrix::sparseMatrix(
		i = sharedSummary$i, j = rep.int(1L, times = nrow(sharedSummary)),
		x = sharedSummary$x, dims = c(nrow(expectedX), 2L),
		dimnames = list(NULL, c("101", "102")), repr = "C"
	)
	expectedEmptyX <- Matrix::sparseMatrix(
		i = integer(0), j = integer(0), x = numeric(0),
		dims = c(nrow(expectedX), 2L),
		dimnames = list(NULL, c("101", "102")), repr = "C"
	)
	testthat::expect_true(any(
		PatientLevelCausalEffect:::collectTable(extraFixture$data$covariates)$covariateId ==
			103 &
			PatientLevelCausalEffect:::collectTable(extraFixture$data$covariates)$covariateValue !=
				0
	))
	testthat::expect_identical(
		object = PatientLevelCausalEffect:::collectTable(
			missingFixture$data$covariateRef
		)$covariateId,
		expected = 101
	)
	testthat::expect_identical(
		object = nrow(PatientLevelCausalEffect:::collectTable(
			emptyFixture$data$covariates
		)),
		expected = 0L
	)

	for (outcomeType in c("binary", "continuous")) {
		settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			outcomeType = outcomeType, lambda = 0.02
		)
		model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
			outcomeModelSettings = settings
		)
		path <- glmnetTestDirectory()
		response <- if (outcomeType == "continuous") {
			fixture$response
		} else {
			NULL
		}
		fitted <- model$fit(
			data = fixture$data, population = fixture$population,
			outputDirectory = path, response = response
		)
		artifact <- readRDS(file = file.path(path, "model.rds"))
		testthat::expect_identical(
			object = artifact$featureSchema$covariateIds,
			expected = c(101, 102)
		)
		directPredict <- function(newx) {
			as.numeric(stats::predict(
				object = fitted, newx = newx, s = artifact$selectedLambda,
				type = "response"
			))
		}
		expected <- directPredict(newx = expectedX)
		testthat::expect_equal(
			object = model$predict(data = fixture$data, population = predictionPopulation),
			expected = expected
		)
		testthat::expect_equal(
			object = model$predict(data = extraFixture$data, population = predictionPopulation),
			expected = expected
		)
		testthat::expect_equal(
			object = model$predict(data = missingFixture$data, population = predictionPopulation),
			expected = directPredict(newx = expectedMissingX)
		)
		testthat::expect_equal(
			object = model$predict(data = emptyFixture$data, population = predictionPopulation),
			expected = directPredict(newx = expectedEmptyX)
		)
		testthat::expect_equal(
			object = model$predict(
				data = fixture$data,
				population = predictionPopulation[3:1, , drop = FALSE]
			),
			expected = rev(expected)
		)
		testthat::expect_true(all(is.finite(expected)))
		if (outcomeType == "binary") {
			testthat::expect_true(all(expected >= 0 & expected <= 1))
		} else {
			testthat::expect_true(any(expected > 1 | expected < 0))
		}
	}
})

testthat::test_that(desc = "prediction rejects invalid row keys and malformed inputs", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
		outcomeModelSettings = PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.02)
	)
	model$fit(
		data = fixture$data, population = fixture$population,
		outputDirectory = glmnetTestDirectory()
	)
	for (population in list(NULL, data.frame(other = 1), data.frame(rowId = c(1, 1)),
		data.frame(rowId = 999), data.frame(rowId = NA_real_))) {
		testthat::expect_error(
			object = model$predict(data = fixture$data, population = population),
			regexp = "population|rowId"
		)
	}

	orphanData <- makeGlmnetFixture()
	withr::defer(Andromeda::close(orphanData$data))
	orphanCovariates <- PatientLevelCausalEffect:::collectTable(orphanData$data$covariates)
	orphanCovariates$covariateId[1] <- 104
	orphanData$data[["covariates"]] <- orphanCovariates
	testthat::expect_error(
		object = model$predict(data = orphanData$data, population = data.frame(rowId = c(1, 2))),
		regexp = "covariateRef"
	)

	malformedRef <- makeGlmnetFixture()
	withr::defer(Andromeda::close(malformedRef$data))
	malformedRef$data[["covariateRef"]] <- data.frame(covariateId = c(101, 101))
	testthat::expect_error(
		object = model$predict(data = malformedRef$data, population = data.frame(rowId = c(1, 2))),
		regexp = "covariateRef"
	)
	malformedRef$data[["covariateRef"]] <- data.frame(other = 1)
	testthat::expect_error(
		object = model$predict(data = malformedRef$data, population = data.frame(rowId = c(1, 2))),
		regexp = "covariateId"
	)

	malformedAnalysis <- makeGlmnetFixture()
	withr::defer(Andromeda::close(malformedAnalysis$data))
	analysisRef <- PatientLevelCausalEffect:::collectTable(malformedAnalysis$data$analysisRef)
	malformedAnalysis$data[["analysisRef"]] <- rbind(analysisRef, analysisRef)
	testthat::expect_error(
		object = model$predict(data = malformedAnalysis$data, population = data.frame(rowId = c(1, 2))),
		regexp = "analysisRef\\$analysisId"
	)

	invalidValues <- makeGlmnetFixture()
	withr::defer(Andromeda::close(invalidValues$data))
	invalidCovariates <- PatientLevelCausalEffect:::collectTable(invalidValues$data$covariates)
	invalidCovariates$covariateValue[1] <- NA_real_
	invalidValues$data[["covariates"]] <- invalidCovariates
	testthat::expect_error(
		object = model$predict(data = invalidValues$data, population = data.frame(rowId = c(1, 2))),
		regexp = "finite numeric"
	)
	invalidCovariates$covariateValue[1] <- Inf
	invalidValues$data[["covariates"]] <- invalidCovariates
	testthat::expect_error(
		object = model$predict(data = invalidValues$data, population = data.frame(rowId = c(1, 2))),
		regexp = "finite numeric"
	)
	testthat::expect_true(model$isFitted())
	oneFeature <- makeGlmnetFixture(covariateIds = 101)
	withr::defer(Andromeda::close(oneFeature$data))
	testthat::expect_error(object = model$fit(
		data = oneFeature$data, population = oneFeature$population,
		outputDirectory = glmnetTestDirectory()
	), regexp = "at least two")
	testthat::expect_true(model$isFitted())
})

testthat::test_that(desc = "fit and save failures preserve previous fitted state and original errors", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.02)
	model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(outcomeModelSettings = settings)
	path <- glmnetTestDirectory()
	model$fit(data = fixture$data, population = fixture$population, outputDirectory = path)
	before <- model$predict(data = fixture$data, population = fixture$population)
	artifact <- readRDS(file = file.path(path, "model.rds"))
	testthat::expect_error(object = model$fit(
		data = fixture$data, population = fixture$population, outputDirectory = path
	), regexp = "empty")
	failure <- structure(
		.Data = list(message = "original backend failure", call = NULL),
		class = c("glmnetTestError", "error", "condition")
	)
	events <- character()
	testthat::local_mocked_bindings(
		logPlceEvent = function(level, event, fields) {
			events <<- c(events, event)
			stop("logging unavailable")
		},
		.package = "PatientLevelCausalEffect"
	)
	realGlmnet <- glmnet::glmnet
	for (stage in c("fit", "save")) {
		local({
			failedPath <- NULL
			if (stage == "fit") {
				testthat::local_mocked_bindings(
					glmnet = function(...) stop(failure), .package = "glmnet"
				)
			} else {
				# saveRDS has no package binding to mock; obstruct its destination instead.
				testthat::local_mocked_bindings(
					glmnet = function(...) {
						fitted <- realGlmnet(...)
						dir.create(path = file.path(failedPath, "model.rds"))
						fitted
					}, .package = "glmnet"
				)
			}
			for (candidate in list(model, PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
				outcomeModelSettings = settings
			))) {
				failedPath <- glmnetTestDirectory()
				caught <- tryCatch(expr = suppressWarnings(candidate$fit(
					data = fixture$data, population = fixture$population,
					outputDirectory = failedPath
				)), error = identity)
				if (stage == "fit") {
					testthat::expect_identical(object = caught, expected = failure)
				} else {
					testthat::expect_s3_class(object = caught, class = "error")
					testthat::expect_match(object = conditionMessage(caught), regexp = "connection")
				}
				testthat::expect_identical(
					object = candidate$isFitted(), expected = identical(x = candidate, y = model)
				)
			}
		})
	}
	testthat::expect_equal(
		object = model$predict(data = fixture$data, population = fixture$population),
		expected = before
	)
	testthat::expect_identical(
		object = readRDS(file = file.path(path, "model.rds")), expected = artifact
	)
	testthat::expect_true(all(c(
		"outcome_model.fit.started", "outcome_model.fit.failed",
		"outcome_model.predict.started", "outcome_model.predict.completed"
	) %in% events))
	testthat::local_mocked_bindings(
		toSparseMatrix = function(...) stop(failure), .package = "PatientLevelCausalEffect"
	)
	caught <- tryCatch(expr = model$predict(
		data = fixture$data, population = fixture$population
	), error = identity)
	testthat::expect_identical(object = caught, expected = failure)
	testthat::expect_true("outcome_model.predict.failed" %in% events)
})

testthat::test_that(desc = "real glmnet S and T learners expose raw artifacts and ordered PLCE", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	originalCovariates <- PatientLevelCausalEffect:::collectTable(fixture$data$covariates)
	originalRef <- PatientLevelCausalEffect:::collectTable(fixture$data$covariateRef)
	originalPopulation <- PatientLevelCausalEffect:::collectTable(fixture$data@population)
	originalOutcomes <- PatientLevelCausalEffect:::collectTable(fixture$data@outcomes)
	settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.01, alpha = 0.5)
	population <- fixture$population[c(92, 7, 51, 26), "rowId", drop = FALSE]
	for (learnerType in c("S", "T")) {
		learnerSettings <- if (learnerType == "S") {
			PatientLevelCausalEffect::createSLearnerSettings(outcomeId = 30L, outcomeModelSettings = settings)
		} else {
			PatientLevelCausalEffect::createTLearnerSettings(
				outcomeId = 30L, targetOutcomeModelSettings = settings,
				comparatorOutcomeModelSettings = settings
			)
		}
		learner <- PatientLevelCausalEffect::createPlceLearner(plceSettings = learnerSettings)
		path <- glmnetTestDirectory()
		testthat::expect_identical(
			object = learner$fit(data = fixture$data, outputDirectory = path), expected = learner
		)
		testthat::expect_true(learner$isFitted())
		result <- learner$predict(data = fixture$data, population = population)
		testthat::expect_identical(object = result$rowId, expected = population$rowId)
		testthat::expect_identical(object = result$plce, expected = result$mu0 - result$mu1)
		testthat::expect_true(all(result$mu0 >= 0 & result$mu0 <= 1))
		testthat::expect_true(all(result$mu1 >= 0 & result$mu1 <= 1))
		if (learnerType == "S") {
			artifact <- readRDS(file = file.path(path, "model.rds"))
			testthat::expect_s3_class(object = learner$getModel(), class = "glmnet")
			testthat::expect_identical(object = learner$getModel(), expected = artifact$model)
			prepared <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = fixture$data)
			withr::defer(Andromeda::close(prepared))
			for (arm in c(0L, 1L)) {
				counterfactual <- PatientLevelCausalEffect:::setTreatment(data = prepared, setTo = arm)
				withr::defer(Andromeda::close(counterfactual))
				x <- PatientLevelCausalEffect::toSparseMatrix(data = counterfactual, population = population)$dataMatrix
				colnames(x) <- as.character(artifact$featureSchema$covariateIds)
				testthat::expect_equal(
					object = result[[paste0("mu", arm)]],
					expected = as.numeric(stats::predict(
						object = artifact$model, newx = x, s = artifact$selectedLambda, type = "response"
					))
				)
			}
		} else {
			raw <- learner$getModel()
			testthat::expect_named(object = raw, expected = c("target", "comparator"))
			x <- PatientLevelCausalEffect::toSparseMatrix(data = fixture$data, population = population)$dataMatrix
			colnames(x) <- c("101", "102")
			for (arm in c("target", "comparator")) {
				artifact <- readRDS(file = file.path(path, arm, "model.rds"))
				testthat::expect_s3_class(object = raw[[arm]], class = "glmnet")
				testthat::expect_identical(object = raw[[arm]], expected = artifact$model)
				testthat::expect_equal(
					object = result[[if (arm == "target") {
						"mu1"
					} else {
						"mu0"
					}]],
					expected = as.numeric(stats::predict(
						object = raw[[arm]], newx = x, s = settings$lambda, type = "response"
					))
				)
			}
		}
		reordered <- learner$predict(data = fixture$data, population = population[4:1, , drop = FALSE])
		testthat::expect_equal(object = reordered$mu0, expected = rev(result$mu0))
		testthat::expect_equal(object = reordered$mu1, expected = rev(result$mu1))
	}
	testthat::expect_identical(
		object = population,
		expected = fixture$population[c(92, 7, 51, 26), "rowId", drop = FALSE]
	)
	testthat::expect_identical(
		object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates), expected = originalCovariates
	)
	testthat::expect_identical(
		object = PatientLevelCausalEffect:::collectTable(fixture$data$covariateRef), expected = originalRef
	)
	testthat::expect_identical(
		object = PatientLevelCausalEffect:::collectTable(fixture$data@population), expected = originalPopulation
	)
	testthat::expect_identical(
		object = PatientLevelCausalEffect:::collectTable(fixture$data@outcomes), expected = originalOutcomes
	)
})

testthat::test_that(desc = "glmnet rejects invalid backend predictions and fit return values", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
		outcomeModelSettings = PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.02)
	)
	model$fit(
		data = fixture$data, population = fixture$population,
		outputDirectory = glmnetTestDirectory()
	)
	population <- data.frame(rowId = c(9, 2, 71))
	for (invalidPrediction in list(
		c(0.1, 0.2, 0.3), matrix(data = 0.2, nrow = 3L, ncol = 2L),
		matrix(data = 0.2, nrow = 2L), matrix(data = "0.2", nrow = 3L),
		matrix(data = c(0.1, NA, 0.2), ncol = 1L), matrix(data = c(0.1, Inf, 0.2), ncol = 1L),
		matrix(data = c(-0.1, 0.2, 0.3), ncol = 1L), matrix(data = c(0.1, 1.2, 0.3), ncol = 1L)
	)) {
		local({
			testthat::local_mocked_bindings(
				predict = function(...) invalidPrediction, .package = "stats"
			)
			testthat::expect_error(
				object = model$predict(data = fixture$data, population = population),
				regexp = "predictions|probabilities"
			)
		})
	}
	before <- model$predict(data = fixture$data, population = population)
	testthat::local_mocked_bindings(glmnet = function(...) list(), .package = "glmnet")
	path <- glmnetTestDirectory()
	testthat::expect_error(object = model$fit(
		data = fixture$data, population = fixture$population, outputDirectory = path
	), regexp = "valid model")
	testthat::expect_false(file.exists(file.path(path, "model.rds")))
	testthat::expect_equal(
		object = model$predict(data = fixture$data, population = population), expected = before
	)
})

testthat::test_that(desc = "glmnet output paths are validated before invoking the backend", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
		outcomeModelSettings = PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.02)
	)
	filePath <- glmnetTestDirectory()
	file.create(file = filePath)
	populatedPath <- glmnetTestDirectory()
	dir.create(path = populatedPath)
	saveRDS(object = "keep", file = file.path(populatedPath, ".existing.rds"))
	called <- FALSE
	testthat::local_mocked_bindings(
		glmnet = function(...) {
			called <<- TRUE
			stop("backend should not run")
		}, .package = "glmnet"
	)
	for (path in list(NULL, NA_character_, "", 1, c("a", "b"), filePath, populatedPath)) {
		testthat::expect_error(object = model$fit(
			data = fixture$data, population = fixture$population, outputDirectory = path
		), regexp = "outputDirectory")
	}
	testthat::expect_false(called)
	testthat::expect_false(model$isFitted())
	testthat::expect_identical(
		object = readRDS(file = file.path(populatedPath, ".existing.rds")), expected = "keep"
	)
})

testthat::test_that(desc = "mixed T learners retain real glmnet and mocked PLP arm contracts", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	before <- PatientLevelCausalEffect:::collectTable(fixture$data$covariates)
	plpModel <- structure(.Data = list(backend = "mock PLP"), class = "plpModel")
	plpPopulation <- NULL
	savedPath <- NULL
	testthat::local_mocked_bindings(
		splitData = function(plpData, population, splitSettings) {
			plpPopulation <<- population
			list(Train = list(
				covariateData = plpData$covariateData, labels = population,
				folds = data.frame(rowId = population$rowId, index = 1L)
			))
		},
		fitPlp = function(...) plpModel,
		savePlpModel = function(plpModel, dirPath) {
			savedPath <<- dirPath
			dir.create(path = dirPath)
			saveRDS(object = plpModel, file = file.path(dirPath, "mock.rds"))
		},
		predictPlp = function(plpModel, plpData, population, timepoint) {
			data.frame(rowId = rev(population$rowId), value = rev(population$rowId / 200))
		},
		.package = "PatientLevelPrediction"
	)
	learner <- PatientLevelCausalEffect::createPlceLearner(plceSettings = PatientLevelCausalEffect::createTLearnerSettings(
		outcomeId = 30L,
		targetOutcomeModelSettings = PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(lambda = 0.02),
		comparatorOutcomeModelSettings = PatientLevelCausalEffect:::createPlpOutcomeModelSettings(
			modelSettings = structure(.Data = list(), class = "modelSettings")
		)
	))
	path <- glmnetTestDirectory()
	learner$fit(data = fixture$data, outputDirectory = path)
	raw <- learner$getModel()
	testthat::expect_s3_class(object = raw$target, class = "glmnet")
	testthat::expect_identical(object = raw$comparator, expected = plpModel)
	testthat::expect_true(all(plpPopulation$treatment == 0L))
	testthat::expect_equal(object = plpPopulation$rowId, expected = fixture$population$rowId[
		fixture$population$treatment == 0L
	])
	testthat::expect_identical(
		object = savedPath, expected = file.path(path, "comparator", "model")
	)
	testthat::expect_true(file.exists(file.path(path, "target", "model.rds")))
	population <- data.frame(rowId = c(89, 3, 51, 17))
	result <- learner$predict(data = fixture$data, population = population)
	x <- PatientLevelCausalEffect::toSparseMatrix(data = fixture$data, population = population)$dataMatrix
	colnames(x) <- c("101", "102")
	testthat::expect_identical(object = result$rowId, expected = population$rowId)
	testthat::expect_equal(object = result$mu0, expected = population$rowId / 200)
	testthat::expect_equal(object = result$mu1, expected = as.numeric(stats::predict(
		object = raw$target, newx = x, s = 0.02, type = "response"
	)))
	testthat::expect_identical(object = result$plce, expected = result$mu0 - result$mu1)
	testthat::expect_identical(
		object = PatientLevelCausalEffect:::collectTable(fixture$data$covariates), expected = before
	)
})

newGlmnetCallRecorder <- function() {
	record <- new.env(parent = emptyenv())
	record$explicit <- NULL
	record$cv <- NULL
	record$inner <- list()
	record$explicitCount <- 0L
	record$cvCount <- 0L
	record$inCv <- FALSE
	record
}

resetGlmnetCallRecorder <- function(record) {
	record$explicit <- NULL
	record$cv <- NULL
	record$inner <- list()
	record$explicitCount <- 0L
	record$cvCount <- 0L
	record$inCv <- FALSE
	invisible(record)
}

installGlmnetCallRecorder <- function(record, envir) {
	realGlmnet <- glmnet::glmnet
	realCv <- glmnet::cv.glmnet
	testthat::local_mocked_bindings(
		glmnet = function(...) {
			arguments <- list(...)
			if (isTRUE(record$inCv)) {
				record$inner[[length(record$inner) + 1L]] <- arguments
			} else {
				record$explicit <- arguments
				record$explicitCount <- record$explicitCount + 1L
			}
			do.call(what = realGlmnet, args = arguments)
		},
		cv.glmnet = function(...) {
			arguments <- list(...)
			record$cv <- arguments
			record$cvCount <- record$cvCount + 1L
			record$inCv <- TRUE
			on.exit(record$inCv <- FALSE, add = TRUE)
			do.call(what = realCv, args = arguments)
		},
		.package = "glmnet",
		.env = envir
	)
	invisible(record)
}

testthat::test_that(desc = "glmnet CV selector changes only the named lambda lookup", code = {
	record <- newGlmnetCallRecorder()
	installGlmnetCallRecorder(record = record, envir = environment())
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	cvArguments <- list()
	cvFits <- list()
	for (lambdaSelection in c("lambda.1se", "lambda.min")) {
		resetGlmnetCallRecorder(record = record)
		settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			outcomeType = "binary", alpha = 0.5, lambda = NULL,
			nfolds = 3L, seed = 19L, lambdaSelection = lambdaSelection
		)
		model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
			outcomeModelSettings = settings
		)
		path <- glmnetTestDirectory()
		fitted <- model$fit(
			data = fixture$data, population = fixture$population,
			outputDirectory = path
		)
		testthat::expect_identical(object = record$cvCount, expected = 1L)
		testthat::expect_identical(object = record$explicitCount, expected = 0L)
		testthat::expect_true(object = length(record$inner) > 0L)
		testthat::expect_false(object = "lambdaSelection" %in% names(record$cv))
		testthat::expect_true(object = all(vapply(
			X = record$inner,
			FUN = function(arguments) !"lambdaSelection" %in% names(arguments),
			FUN.VALUE = logical(1L)
		)))
		testthat::expect_setequal(
			object = names(record$cv),
			expected = c(
				"x", "y", "family", "alpha", "standardize", "foldid",
				"nfolds", "type.measure"
			)
		)
		artifact <- readRDS(file = file.path(path, "model.rds"))
		testthat::expect_identical(
			object = artifact$selectedLambda,
			expected = fitted[[lambdaSelection]]
		)
		cvArguments[[lambdaSelection]] <- record$cv
		cvFits[[lambdaSelection]] <- fitted
	}
	testthat::expect_identical(
		object = cvArguments$lambda.1se, expected = cvArguments$lambda.min
	)
	testthat::expect_identical(
		object = cvArguments$lambda.1se$foldid,
		expected = PatientLevelCausalEffect:::createGlmnetFolds(
			y = cvArguments$lambda.1se$y,
			settings = PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
				outcomeType = "binary", alpha = 0.5, lambda = NULL,
				nfolds = 3L, seed = 19L, lambdaSelection = "lambda.1se"
			)
		)
	)
	testthat::expect_identical(
		object = cvFits$lambda.1se$lambda, expected = cvFits$lambda.min$lambda
	)
	testthat::expect_identical(
		object = cvFits$lambda.1se$cvm, expected = cvFits$lambda.min$cvm
	)
	testthat::expect_identical(
		object = cvFits$lambda.1se$cvsd, expected = cvFits$lambda.min$cvsd
	)

	resetGlmnetCallRecorder(record = record)
	fixedSettings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
		outcomeType = "binary", alpha = 0.5, lambda = 0.02,
		nfolds = 60L, seed = 19L, lambdaSelection = "lambda.min"
	)
	fixedModel <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
		outcomeModelSettings = fixedSettings
	)
	fixedPath <- glmnetTestDirectory()
	fixedFitted <- fixedModel$fit(
		data = fixture$data, population = fixture$population,
		outputDirectory = fixedPath
	)
	testthat::expect_s3_class(object = fixedFitted, class = "glmnet")
	testthat::expect_identical(object = record$cvCount, expected = 0L)
	testthat::expect_identical(object = record$explicitCount, expected = 1L)
	testthat::expect_length(object = record$inner, n = 0L)
	testthat::expect_false(object = "lambdaSelection" %in% names(record$explicit))
	testthat::expect_false(object = "foldid" %in% names(record$explicit))
	testthat::expect_false(object = "nfolds" %in% names(record$explicit))
	testthat::expect_false(object = "type.measure" %in% names(record$explicit))
	testthat::expect_identical(object = record$explicit$lambda, expected = 0.02)
	fixedArtifact <- readRDS(file = file.path(fixedPath, "model.rds"))
	testthat::expect_identical(object = fixedArtifact$selectedLambda, expected = 0.02)
	testthat::expect_identical(
		object = fixedArtifact$settings$lambdaSelection, expected = "lambda.min"
	)
})

testthat::test_that(desc = "legacy glmnet settings use one-SE only in fit-local artifacts", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	predictionPopulation <- data.frame(rowId = c(81, 4, 72, 15, 2))
	for (outcomeType in c("binary", "continuous")) {
		settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			outcomeType = outcomeType, alpha = 0.5, nfolds = 3L, seed = 19L
		)
		legacy <- settings
		legacy$lambdaSelection <- NULL
		legacyBefore <- legacy
		testthat::expect_false(object = "lambdaSelection" %in% names(legacy))
		testthat::expect_identical(object = class(legacy), expected = class(settings))
		response <- if (outcomeType == "continuous") {
			fixture$response
		} else {
			NULL
		}
		legacyModel <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
			outcomeModelSettings = legacy
		)
		legacyPath <- glmnetTestDirectory()
		legacyFitted <- legacyModel$fit(
			data = fixture$data, population = fixture$population,
			outputDirectory = legacyPath, response = response
		)
		explicitModel <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
			outcomeModelSettings = settings
		)
		explicitPath <- glmnetTestDirectory()
		explicitFitted <- explicitModel$fit(
			data = fixture$data, population = fixture$population,
			outputDirectory = explicitPath, response = response
		)
		testthat::expect_identical(object = legacy, expected = legacyBefore)
		testthat::expect_false(object = "lambdaSelection" %in% names(legacyModel$getSettings()))
		testthat::expect_identical(object = legacyModel$getSettings(), expected = legacy)
		testthat::expect_identical(object = explicitModel$getSettings(), expected = settings)
		legacyArtifact <- readRDS(file = file.path(legacyPath, "model.rds"))
		explicitArtifact <- readRDS(file = file.path(explicitPath, "model.rds"))
		testthat::expect_identical(
			object = legacyArtifact$settings$lambdaSelection, expected = "lambda.1se"
		)
		testthat::expect_identical(object = legacyArtifact$settings, expected = settings)
		testthat::expect_identical(
			object = legacyArtifact$selectedLambda, expected = legacyFitted$lambda.1se
		)
		testthat::expect_identical(
			object = explicitArtifact$selectedLambda, expected = explicitFitted$lambda.1se
		)
		testthat::expect_identical(object = legacyArtifact$model, expected = explicitArtifact$model)
		testthat::expect_identical(
			object = legacyArtifact$featureSchema, expected = explicitArtifact$featureSchema
		)
		testthat::expect_identical(
			object = legacyArtifact$outcomeType, expected = explicitArtifact$outcomeType
		)
		testthat::expect_equal(
			object = legacyModel$predict(
				data = fixture$data, population = predictionPopulation
			),
			expected = explicitModel$predict(
				data = fixture$data, population = predictionPopulation
			)
		)
	}
})

testthat::test_that(desc = "malformed CV selector candidates reject refits without fallback", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	realCv <- glmnet::cv.glmnet
	predictionPopulation <- data.frame(rowId = c(81, 4, 72, 15, 2))
	for (selector in c("lambda.1se", "lambda.min")) {
		other <- if (selector == "lambda.1se") {
			"lambda.min"
		} else {
			"lambda.1se"
		}
		settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			outcomeType = "binary", alpha = 0.5, lambda = NULL,
			nfolds = 3L, seed = 19L, lambdaSelection = selector
		)
		model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
			outcomeModelSettings = settings
		)
		path <- glmnetTestDirectory()
		model$fit(
			data = fixture$data, population = fixture$population,
			outputDirectory = path
		)
		predictions <- model$predict(
			data = fixture$data, population = predictionPopulation
		)
		artifact <- readRDS(file = file.path(path, "model.rds"))
		invalidCandidates <- list(
			removed = NULL, missing = NA_real_, infinite = Inf, zero = 0,
			nonscalar = c(0.01, 0.02), matrix = matrix(0.01, nrow = 1L, ncol = 1L),
			character = "0.01"
		)
		for (case in names(invalidCandidates)) {
			candidate <- invalidCandidates[[case]]
			local({
				testthat::local_mocked_bindings(
					cv.glmnet = function(...) {
						malformed <- do.call(what = realCv, args = list(...))
						otherValue <- malformed[[other]]
						if (!is.numeric(otherValue) || length(otherValue) != 1L ||
							!is.null(dim(otherValue)) || !is.finite(otherValue) ||
							otherValue <= 0) {
							stop("The other CV candidate must remain valid.")
						}
						malformed[[selector]] <- candidate
						malformed
					},
					.package = "glmnet"
				)
				freshPath <- glmnetTestDirectory()
				testthat::expect_error(
					object = model$fit(
						data = fixture$data, population = fixture$population,
						outputDirectory = freshPath
					),
					regexp = "glmnet fitting did not return a valid model and selected lambda"
				)
				testthat::expect_false(file.exists(file.path(freshPath, "model.rds")))
				testthat::expect_true(model$isFitted())
				testthat::expect_equal(
					object = model$predict(
						data = fixture$data, population = predictionPopulation
					),
					expected = predictions
				)
				testthat::expect_identical(
					object = readRDS(file = file.path(path, "model.rds")),
					expected = artifact
				)
			})
		}
		local({
			testthat::local_mocked_bindings(
				cv.glmnet = function(...) {
					validFit <- do.call(what = realCv, args = list(...))
					list(
						lambda.1se = validFit$lambda.1se,
						lambda.min = validFit$lambda.min
					)
				},
				.package = "glmnet"
			)
			freshPath <- glmnetTestDirectory()
			testthat::expect_error(
				object = model$fit(
					data = fixture$data, population = fixture$population,
					outputDirectory = freshPath
				),
				regexp = "glmnet fitting did not return a valid model and selected lambda"
			)
			testthat::expect_false(file.exists(file.path(freshPath, "model.rds")))
			testthat::expect_true(model$isFitted())
			testthat::expect_equal(
				object = model$predict(
					data = fixture$data, population = predictionPopulation
				),
				expected = predictions
			)
		})
	}
})

testthat::test_that(desc = "S-learner glmnet fits exempt only treatment from the penalty", code = {
	record <- newGlmnetCallRecorder()
	installGlmnetCallRecorder(record = record, envir = environment())
	specifications <- list(
		list(baselineIds = c(101, 102), shuffled = FALSE),
		list(baselineIds = c(1001, 1002), shuffled = FALSE),
		list(baselineIds = c(101, 1002), shuffled = TRUE)
	)
	for (specification in specifications) {
		fixture <- makeGlmnetFixture(covariateIds = specification$baselineIds)
		withr::defer(Andromeda::close(fixture$data))
		if (specification$shuffled) {
			reference <- PatientLevelCausalEffect:::collectTable(fixture$data$covariateRef)
			fixture$data[["covariateRef"]] <- reference[
				order(reference$covariateId, decreasing = TRUE), , drop = FALSE
			]
			covariates <- PatientLevelCausalEffect:::collectTable(fixture$data$covariates)
			fixture$data[["covariates"]] <- covariates[
				order(covariates$covariateId, decreasing = TRUE), , drop = FALSE
			]
		}
		for (useCv in c(FALSE, TRUE)) {
			resetGlmnetCallRecorder(record = record)
			settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
				alpha = 0.5,
				lambda = if (useCv) {
					NULL
				} else {
					0.02
				},
				nfolds = 3L,
				seed = 19L
			)
			learner <- PatientLevelCausalEffect::createPlceLearner(
				plceSettings = PatientLevelCausalEffect::createSLearnerSettings(
					outcomeId = 30L,
					outcomeModelSettings = settings
				)
			)
			path <- glmnetTestDirectory()
			learner$fit(data = fixture$data, outputDirectory = path)
			arguments <- if (useCv) {
				record$cv
			} else {
				record$explicit
			}
			schemaIds <- as.numeric(colnames(arguments$x))
			expectedFactor <- rep.int(x = 1, times = length(schemaIds))
			expectedFactor[match(x = 999, table = schemaIds)] <- 0
			testthat::expect_identical(
				object = record$explicitCount, expected = if (useCv) 0L else 1L
			)
			testthat::expect_identical(object = record$cvCount, expected = if (useCv) 1L else 0L)
			testthat::expect_s4_class(object = arguments$x, class = "dgCMatrix")
			testthat::expect_setequal(
				object = schemaIds, expected = c(specification$baselineIds, 999)
			)
			testthat::expect_identical(object = arguments$penalty.factor, expected = expectedFactor)
			testthat::expect_identical(
				object = arguments$penalty.factor[schemaIds == 999], expected = 0
			)
			testthat::expect_true(all(arguments$penalty.factor[schemaIds != 999] == 1))
			testthat::expect_identical(object = arguments$family, expected = "binomial")
			testthat::expect_identical(object = arguments$alpha, expected = 0.5)
			testthat::expect_true(object = arguments$standardize)
			if (useCv) {
				testthat::expect_identical(object = arguments$nfolds, expected = 3L)
				testthat::expect_identical(object = arguments$type.measure, expected = "deviance")
				testthat::expect_identical(
					object = arguments$foldid,
					expected = PatientLevelCausalEffect:::createGlmnetFolds(
						y = arguments$y, settings = settings
					)
				)
				testthat::expect_true(object = length(record$inner) > 0L)
				testthat::expect_true(object = all(vapply(
					X = record$inner,
					FUN = function(innerArguments) {
						identical(innerArguments$penalty.factor, expectedFactor)
					},
					FUN.VALUE = logical(1L)
				)))
			} else {
				testthat::expect_identical(object = arguments$lambda, expected = 0.02)
				testthat::expect_length(object = record$inner, n = 0L)
			}
			artifact <- readRDS(file = file.path(path, "model.rds"))
			testthat::expect_identical(
				object = artifact$featureSchema$covariateIds,
				expected = sort(c(specification$baselineIds, 999))
			)
			testthat::expect_identical(
				object = artifact$selectedLambda,
				expected = if (useCv) {
					learner$getModel()$lambda.1se
				} else {
					0.02
				}
			)
			testthat::expect_s3_class(
				object = learner$getModel(),
				class = if (useCv) {
					"cv.glmnet"
				} else {
					"glmnet"
				}
			)
			predictions <- learner$predict(
				data = fixture$data, population = data.frame(rowId = c(1, 2, 3))
			)
			testthat::expect_true(object = all(is.finite(predictions$mu0)))
			testthat::expect_true(object = all(predictions$mu0 >= 0 & predictions$mu0 <= 1))
			testthat::expect_true(object = all(predictions$mu1 >= 0 & predictions$mu1 <= 1))
			testthat::expect_identical(
				object = predictions$plce, expected = predictions$mu0 - predictions$mu1
			)
		}
	}
})

testthat::test_that(desc = "public S-learner fits at lambda.min predict ordered counterfactuals", code = {
	fixture <- makeGlmnetFixture()
	withr::defer(Andromeda::close(fixture$data))
	settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
		outcomeType = "binary", alpha = 0.5, lambda = NULL,
		nfolds = 3L, seed = 19L, lambdaSelection = "lambda.min"
	)
	learner <- PatientLevelCausalEffect::createPlceLearner(
		plceSettings = PatientLevelCausalEffect::createSLearnerSettings(
			outcomeId = 30L, outcomeModelSettings = settings
		)
	)
	path <- glmnetTestDirectory()
	learner$fit(data = fixture$data, outputDirectory = path)
	raw <- learner$getModel()
	testthat::expect_s3_class(object = raw, class = "cv.glmnet")
	artifact <- readRDS(file = file.path(path, "model.rds"))
	testthat::expect_identical(
		object = artifact$settings$lambdaSelection, expected = "lambda.min"
	)
	testthat::expect_identical(object = artifact$selectedLambda, expected = raw$lambda.min)
	testthat::expect_true(object = is.numeric(artifact$selectedLambda) &&
		length(artifact$selectedLambda) == 1L &&
		is.finite(artifact$selectedLambda) && artifact$selectedLambda > 0)
	population <- data.frame(rowId = c(92, 7, 51, 26))
	prepared <- PatientLevelCausalEffect:::addTreatmentAsCovariate(data = fixture$data)
	withr::defer(Andromeda::close(prepared))
	result <- learner$predict(data = fixture$data, population = population)
	testthat::expect_identical(object = result$rowId, expected = population$rowId)
	testthat::expect_identical(object = result$plce, expected = result$mu0 - result$mu1)
	for (arm in c(0L, 1L)) {
		counterfactual <- PatientLevelCausalEffect:::setTreatment(
			data = prepared, setTo = arm
		)
		withr::defer(Andromeda::close(counterfactual))
		x <- PatientLevelCausalEffect::toSparseMatrix(
			data = counterfactual, population = population
		)$dataMatrix
		colnames(x) <- as.character(artifact$featureSchema$covariateIds)
		testthat::expect_equal(
			object = result[[paste0("mu", arm)]],
			expected = as.numeric(stats::predict(
				object = raw, newx = x, s = as.numeric(artifact$selectedLambda),
				type = "response"
			))
		)
	}
})

testthat::test_that(desc = "direct glmnet adapters keep baseline ID 999 penalized by default", code = {
	record <- newGlmnetCallRecorder()
	installGlmnetCallRecorder(record = record, envir = environment())
	fixture <- makeGlmnetFixture(covariateIds = c(101, 999))
	withr::defer(Andromeda::close(fixture$data))
	for (useCv in c(FALSE, TRUE)) {
		resetGlmnetCallRecorder(record = record)
		settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			lambda = if (useCv) {
				NULL
			} else {
				0.02
			},
			nfolds = 3L
		)
		model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
			outcomeModelSettings = settings,
			treatmentCovariateId = NULL
		)
		model$fit(
			data = fixture$data, population = fixture$population,
			outputDirectory = glmnetTestDirectory()
		)
		arguments <- if (useCv) {
			record$cv
		} else {
			record$explicit
		}
		testthat::expect_null(object = arguments$penalty.factor)
		if (useCv) {
			testthat::expect_true(object = length(record$inner) > 0L)
			testthat::expect_true(object = all(vapply(
				X = record$inner,
				FUN = function(innerArguments) is.null(innerArguments$penalty.factor),
				FUN.VALUE = logical(1L)
			)))
		}
		testthat::expect_true(object = model$isFitted())
	}
})

testthat::test_that(desc = "requested glmnet treatment feature must exist in the fit schema", code = {
	record <- newGlmnetCallRecorder()
	installGlmnetCallRecorder(record = record, envir = environment())
	fixture <- makeGlmnetFixture(covariateIds = c(101, 102))
	withr::defer(Andromeda::close(fixture$data))
	for (useCv in c(FALSE, TRUE)) {
		resetGlmnetCallRecorder(record = record)
		settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
			lambda = if (useCv) {
				NULL
			} else {
				0.02
			},
			nfolds = 3L
		)
		model <- PatientLevelCausalEffect:::GlmnetOutcomeModel$new(
			outcomeModelSettings = settings,
			treatmentCovariateId = 999
		)
		path <- glmnetTestDirectory()
		testthat::expect_error(
			object = model$fit(
				data = fixture$data, population = fixture$population,
				outputDirectory = path
			),
			regexp = "treatmentCovariateId must identify exactly one fitted feature"
		)
		testthat::expect_false(object = model$isFitted())
		testthat::expect_false(object = dir.exists(path))
		testthat::expect_identical(object = record$explicitCount, expected = 0L)
		testthat::expect_identical(object = record$cvCount, expected = 0L)
		testthat::expect_length(object = record$inner, n = 0L)
	}
})
