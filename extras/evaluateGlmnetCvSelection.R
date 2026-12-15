# Developer-only benchmark for glmnet cross-validated lambda selection.
#
# Run from the repository root in the active renv:
#   Rscript extras/evaluateGlmnetCvSelection.R /path/to/metrics.csv

benchmarkFeatureProbabilities <- c(0.3, 0.2, 0.1, rep(x = 0.05, times = 29L))

benchmarkScenarios <- list(
	list(
		name = "Randomized, main effect",
		trainRows = 2000L,
		propensity = function(features) {
			rep(x = 0.5, times = nrow(features))
		},
		tau = function(features) {
			rep(x = -0.7, times = nrow(features))
		}
	),
	list(
		name = "Confounded, main effect",
		trainRows = 2000L,
		propensity = function(features) {
			stats::plogis(-0.3 + 1.1 * features[, 1L] - 0.8 * features[, 2L] + 0.5 * features[, 3L])
		},
		tau = function(features) {
			rep(x = -0.7, times = nrow(features))
		}
	),
	list(
		name = "Confounded, effect modification",
		trainRows = 2000L,
		propensity = function(features) {
			stats::plogis(-0.3 + 1.1 * features[, 1L] - 0.8 * features[, 2L] + 0.5 * features[, 3L])
		},
		tau = function(features) {
			-0.45 + 1.1 * features[, 1L] - 0.8 * features[, 2L]
		}
	),
	list(
		name = "Confounded, null",
		trainRows = 2000L,
		propensity = function(features) {
			stats::plogis(-0.3 + 1.1 * features[, 1L] - 0.8 * features[, 2L] + 0.5 * features[, 3L])
		},
		tau = function(features) {
			rep(x = 0, times = nrow(features))
		}
	),
	list(
		name = "Randomized, weak effect",
		trainRows = 400L,
		propensity = function(features) {
			rep(x = 0.5, times = nrow(features))
		},
		tau = function(features) {
			rep(x = -0.35, times = nrow(features))
		}
	)
)

benchmarkReplicates <- 30L
benchmarkHeldoutRows <- 4000L
benchmarkMetricNames <- c(
	"selectedLambda", "treatmentCoefficient", "meanAbsPlce", "sdPlce",
	"plceBias", "plceRmse", "plceCorrelation", "mu0Rmse", "mu1Rmse",
	"mu0CalibrationError", "mu1CalibrationError", "factualBrier",
	"factualLogLoss", "factualCalibrationError"
)

abortBenchmark <- function(message, scenarioName, replicate, cell, parent = NULL) {
	rlang::abort(
		message = sprintf(
			"Benchmark failed [scenario='%s', replicate=%d, cell='%s']: %s",
			scenarioName, replicate, cell, message
		),
		class = "glmnetCvBenchmarkError",
		parent = parent
	)
}

assertBenchmark <- function(condition, message, scenarioName, replicate, cell) {
	if (!isTRUE(condition)) {
		abortBenchmark(
			message = message, scenarioName = scenarioName,
			replicate = replicate, cell = cell
		)
	}
	invisible(TRUE)
}

simulateFeatures <- function(rowCount) {
	features <- matrix(
		data = NA_real_, nrow = rowCount,
		ncol = length(benchmarkFeatureProbabilities)
	)
	for (columnIndex in seq_along(benchmarkFeatureProbabilities)) {
		features[, columnIndex] <- stats::rbinom(
			n = rowCount, size = 1L,
			prob = benchmarkFeatureProbabilities[[columnIndex]]
		)
	}
	colnames(features) <- paste0("X", seq_len(ncol(features)))
	features
}

simulateCohort <- function(rowCount, scenario) {
	features <- simulateFeatures(rowCount = rowCount)
	eta <- -2 + 0.9 * features[, 1L] - 0.6 * features[, 2L] +
		0.5 * features[, 3L]
	propensity <- scenario$propensity(features)
	treatment <- stats::rbinom(n = rowCount, size = 1L, prob = propensity)
	tau <- scenario$tau(features)
	mu0True <- stats::plogis(eta)
	mu1True <- stats::plogis(eta + tau)
	factualRisk <- ifelse(
		test = treatment == 1L, yes = mu1True, no = mu0True
	)
	outcome <- stats::rbinom(n = rowCount, size = 1L, prob = factualRisk)
	list(
		features = features,
		treatment = as.integer(treatment),
		outcome = as.integer(outcome),
		mu0True = mu0True,
		mu1True = mu1True
	)
}

createCohortIds <- function(rowCount, rowOffset, subjectOffset) {
	list(
		rowId = as.numeric(as.numeric(rowOffset) + seq_len(rowCount)),
		subjectId = as.numeric(as.numeric(subjectOffset) + seq_len(rowCount))
	)
}

createBaselineReferences <- function() {
	covariateIds <- as.numeric(101:132)
	list(
		covariateRef = data.frame(
			covariateId = covariateIds,
			covariateName = paste0("Feature ", 101:132),
			analysisId = rep(x = 1, times = length(covariateIds)),
			conceptId = rep(x = 0, times = length(covariateIds)),
			stringsAsFactors = FALSE
		),
		analysisRef = data.frame(
			analysisId = 1,
			analysisName = "Baseline",
			domainId = "Measurement",
			startDay = -30,
			endDay = -1,
			isBinary = "Y",
			missingMeansZero = "Y",
			stringsAsFactors = FALSE
		)
	)
}

buildPlceDataForCohort <- function(cohort, ids, baselineReferences) {
	rowCount <- length(ids$rowId)
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1L, aggregated = FALSE, temporal = FALSE
	)
	ones <- which(x = cohort$features == 1, arr.ind = TRUE)
	covariateData[["covariates"]] <- data.frame(
		rowId = as.numeric(ids$rowId[ones[, 1L]]),
		covariateId = as.numeric(100L + ones[, 2L]),
		covariateValue = rep(x = 1, times = nrow(ones)),
		stringsAsFactors = FALSE
	)
	covariateData[["covariateRef"]] <- baselineReferences$covariateRef
	covariateData[["analysisRef"]] <- baselineReferences$analysisRef
	indexDate <- as.Date("2020-01-01")
	population <- data.frame(
		rowId = as.numeric(ids$rowId),
		subjectId = as.numeric(ids$subjectId),
		treatment = as.integer(cohort$treatment),
		cohortDefinitionId = ifelse(
			test = cohort$treatment == 1L, yes = 10, no = 20
		),
		indexDate = rep(x = indexDate, times = rowCount),
		cohortEndDate = rep(x = indexDate + 31L, times = rowCount),
		observationPeriodStartDate = rep(
			x = indexDate - 365L, times = rowCount
		),
		observationPeriodEndDate = rep(
			x = indexDate + 60L, times = rowCount
		),
		followUpEndDate = rep(x = indexDate + 31L, times = rowCount),
		stringsAsFactors = FALSE
	)
	eventRows <- which(x = cohort$outcome == 1L)
	outcomes <- data.frame(
		rowId = as.numeric(ids$rowId[eventRows]),
		outcomeId = rep(x = 30, times = length(eventRows)),
		outcomeDate = rep(
			x = indexDate + 5L, times = length(eventRows)
		),
		daysToEvent = rep(x = 5L, times = length(eventRows)),
		stringsAsFactors = FALSE
	)
	PatientLevelCausalEffect:::newPlceData(
		covariateData = covariateData,
		population = population,
		outcomes = outcomes,
		studySettings = PatientLevelCausalEffect::createPlceStudySettings(
			targetId = 10L,
			comparatorId = 20L,
			outcomeIds = 30L,
			riskWindowStart = 1L,
			riskWindowEnd = 14L
		)
	)
}

computeCalibrationError <- function(predictedRisk, targetRisk) {
	bins <- cut(
		x = predictedRisk,
		breaks = seq(from = 0, to = 1, length.out = 11L),
		include.lowest = TRUE,
		right = TRUE,
		labels = FALSE
	)
	nonEmptyBins <- sort(unique(bins[!is.na(bins)]))
	error <- 0
	for (binIndex in nonEmptyBins) {
		inBin <- !is.na(bins) & bins == binIndex
		error <- error + (sum(inBin) / length(predictedRisk)) *
			abs(
				mean(predictedRisk[inBin]) -
					mean(targetRisk[inBin])
			)
	}
	error
}

computeCellMetrics <- function(
	mu0Hat,
	mu1Hat,
	oracle,
	selectedLambda,
	treatmentCoefficient
) {
	mu0True <- oracle$mu0True
	mu1True <- oracle$mu1True
	outcome <- oracle$outcome
	treatment <- oracle$treatment
	plceHat <- mu0Hat - mu1Hat
	plceTrue <- mu0True - mu1True
	sdPlce <- stats::sd(plceHat)
	sdPlceTrue <- stats::sd(plceTrue)
	plceCorrelation <- if (!is.finite(sdPlce) || !is.finite(sdPlceTrue) ||
		sdPlce <= 1e-12 || sdPlceTrue <= 1e-12) {
		NA_real_
	} else {
		stats::cor(x = plceHat, y = plceTrue, method = "pearson")
	}
	factualRisk <- ifelse(
		test = treatment == 1L, yes = mu1Hat, no = mu0Hat
	)
	clippedRisk <- pmin(pmax(factualRisk, 1e-15), 1 - 1e-15)
	list(
		selectedLambda = as.numeric(selectedLambda),
		treatmentCoefficient = as.numeric(treatmentCoefficient),
		meanAbsPlce = mean(abs(plceHat)),
		sdPlce = as.numeric(sdPlce),
		plceBias = mean(plceHat - plceTrue),
		plceRmse = sqrt(mean((plceHat - plceTrue)^2)),
		plceCorrelation = as.numeric(plceCorrelation),
		mu0Rmse = sqrt(mean((mu0Hat - mu0True)^2)),
		mu1Rmse = sqrt(mean((mu1Hat - mu1True)^2)),
		mu0CalibrationError = computeCalibrationError(
			predictedRisk = mu0Hat, targetRisk = mu0True
		),
		mu1CalibrationError = computeCalibrationError(
			predictedRisk = mu1Hat, targetRisk = mu1True
		),
		factualBrier = mean((factualRisk - outcome)^2),
		factualLogLoss = -mean(
			outcome * log(clippedRisk) +
				(1 - outcome) * log(1 - clippedRisk)
		),
		factualCalibrationError = computeCalibrationError(
			predictedRisk = factualRisk, targetRisk = outcome
		)
	)
}

runBenchmarkCell <- function(
	scenarioName,
	replicate,
	lambdaSelection,
	treatmentPenalized,
	trainingPrepared,
	trainingPopulation,
	heldoutComparator,
	heldoutTarget,
	heldoutPopulation,
	oracle,
	cvSeed,
	fitDirectory
) {
	cellLabel <- sprintf(
		"lambdaSelection=%s,treatmentPenalized=%s",
		lambdaSelection, treatmentPenalized
	)
	tryCatch(
		expr = {
			settings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
				outcomeType = "binary",
				alpha = 0,
				lambda = NULL,
				nfolds = 10L,
				seed = cvSeed,
				lambdaSelection = lambdaSelection
			)
			adapter <- PatientLevelCausalEffect:::createOutcomeModel(
				outcomeModelSettings = settings,
				treatmentCovariateId = if (treatmentPenalized) {
					NULL
				} else {
					999
				}
			)
			fitted <- adapter$fit(
				data = trainingPrepared,
				population = trainingPopulation,
				outputDirectory = fitDirectory
			)
			assertBenchmark(
				condition = inherits(x = fitted, what = "cv.glmnet"),
				message = "returned fit does not inherit from cv.glmnet.",
				scenarioName = scenarioName, replicate = replicate,
				cell = cellLabel
			)
			artifact <- readRDS(file = file.path(fitDirectory, "model.rds"))
			assertBenchmark(
				condition = identical(
					x = artifact$settings$lambdaSelection,
					y = lambdaSelection
				),
				message = "artifact does not record the configured selector.",
				scenarioName = scenarioName, replicate = replicate,
				cell = cellLabel
			)
			selectedLambda <- artifact$selectedLambda
			assertBenchmark(
				condition = is.numeric(selectedLambda) &&
					length(selectedLambda) == 1L &&
					is.finite(selectedLambda) && selectedLambda > 0 &&
					identical(
						x = as.numeric(selectedLambda),
						y = as.numeric(fitted[[lambdaSelection]])
					),
				message = "artifact selectedLambda does not match the named CV field.",
				scenarioName = scenarioName, replicate = replicate,
				cell = cellLabel
			)
			mu0Hat <- adapter$predict(
				data = heldoutComparator, population = heldoutPopulation
			)
			mu1Hat <- adapter$predict(
				data = heldoutTarget, population = heldoutPopulation
			)
			alignedPredictions <- data.frame(
				rowId = as.numeric(heldoutPopulation$rowId),
				mu0Hat = as.numeric(mu0Hat),
				mu1Hat = as.numeric(mu1Hat),
				stringsAsFactors = FALSE
			)
			assertBenchmark(
				condition = nrow(alignedPredictions) == nrow(oracle) &&
					!anyDuplicated(alignedPredictions$rowId) &&
					setequal(x = alignedPredictions$rowId, y = oracle$rowId),
				message = "held-out predictions do not contain one row per held-out rowId.",
				scenarioName = scenarioName, replicate = replicate,
				cell = cellLabel
			)
			positions <- match(
				x = oracle$rowId, table = alignedPredictions$rowId
			)
			assertBenchmark(
				condition = !anyNA(positions),
				message = "held-out predictions could not be aligned by rowId.",
				scenarioName = scenarioName, replicate = replicate,
				cell = cellLabel
			)
			alignedPredictions <- alignedPredictions[positions, , drop = FALSE]
			coefficientMatrix <- as.matrix(stats::coef(
				object = fitted, s = as.numeric(selectedLambda)
			))
			assertBenchmark(
				condition = "999" %in% rownames(coefficientMatrix) &&
					ncol(coefficientMatrix) >= 1L,
				message = "raw CV fit does not contain a treatment coefficient.",
				scenarioName = scenarioName, replicate = replicate,
				cell = cellLabel
			)
			treatmentCoefficient <- as.numeric(
				coefficientMatrix["999", 1L]
			)
			assertBenchmark(
				condition = length(treatmentCoefficient) == 1L &&
					is.finite(treatmentCoefficient),
				message = "treatment coefficient is not a finite numeric scalar.",
				scenarioName = scenarioName, replicate = replicate,
				cell = cellLabel
			)
			metrics <- computeCellMetrics(
				mu0Hat = alignedPredictions$mu0Hat,
				mu1Hat = alignedPredictions$mu1Hat,
				oracle = oracle,
				selectedLambda = selectedLambda,
				treatmentCoefficient = treatmentCoefficient
			)
			assertBenchmark(
				condition = all(vapply(
					X = metrics[benchmarkMetricNames],
					FUN = function(value) {
						is.numeric(value) && length(value) == 1L &&
							(is.finite(value) || is.na(value))
					},
					FUN.VALUE = logical(1L)
				)),
				message = "one or more cell metrics are not numeric scalars.",
				scenarioName = scenarioName, replicate = replicate,
				cell = cellLabel
			)
			list(
				cellLabel = cellLabel,
				lambdaSelection = lambdaSelection,
				treatmentPenalized = treatmentPenalized,
				fit = fitted,
				artifact = artifact,
				selectedLambda = selectedLambda,
				treatmentCoefficient = treatmentCoefficient,
				predictions = data.frame(
					rowId = oracle$rowId,
					mu0 = alignedPredictions$mu0Hat,
					mu1 = alignedPredictions$mu1Hat,
					plce = alignedPredictions$mu0Hat - alignedPredictions$mu1Hat,
					stringsAsFactors = FALSE
				),
				metrics = metrics
			)
		},
		error = function(error) {
			if (inherits(x = error, what = "glmnetCvBenchmarkError")) {
				stop(error)
			}
			abortBenchmark(
				message = conditionMessage(error),
				scenarioName = scenarioName,
				replicate = replicate,
				cell = cellLabel,
				parent = error
			)
		}
	)
}

cellResultKey <- function(lambdaSelection, treatmentPenalized) {
	paste(
		lambdaSelection,
		if (treatmentPenalized) "penalized" else "exempt",
		sep = "|"
	)
}

runBenchmarkReplicate <- function(scenario, scenarioIndex, replicate) {
	scenarioName <- scenario$name
	trainSeed <- as.integer(10000L * scenarioIndex + 2L * replicate)
	testSeed <- as.integer(trainSeed + 1L)
	cvSeed <- as.integer(50000L + replicate)
	trainingData <- NULL
	heldoutData <- NULL
	trainingPrepared <- NULL
	heldoutPrepared <- NULL
	heldoutComparator <- NULL
	heldoutTarget <- NULL
	replicateDirectory <- tempfile(pattern = sprintf(
		"glmnet-cv-benchmark-s%02d-r%02d-", scenarioIndex, replicate
	))
	on.exit(
		expr = {
			for (store in list(
				trainingData, heldoutData, trainingPrepared,
				heldoutPrepared, heldoutComparator, heldoutTarget
			)) {
				if (!is.null(store)) {
					try(Andromeda::close(store), silent = TRUE)
				}
			}
			unlink(x = replicateDirectory, recursive = TRUE, force = TRUE)
		},
		add = TRUE
	)
	tryCatch(
		expr = {
			baselineReferences <- createBaselineReferences()
			trainingCohort <- withr::with_seed(
				seed = trainSeed,
				code = simulateCohort(
					rowCount = scenario$trainRows, scenario = scenario
				)
			)
			heldoutCohort <- withr::with_seed(
				seed = testSeed,
				code = simulateCohort(
					rowCount = benchmarkHeldoutRows, scenario = scenario
				)
			)
			trainingIds <- createCohortIds(
				rowCount = scenario$trainRows,
				rowOffset = 0,
				subjectOffset = 1000000
			)
			heldoutIds <- createCohortIds(
				rowCount = benchmarkHeldoutRows,
				rowOffset = 3000000,
				subjectOffset = 5000000
			)
			trainingData <- buildPlceDataForCohort(
				cohort = trainingCohort, ids = trainingIds,
				baselineReferences = baselineReferences
			)
			heldoutData <- buildPlceDataForCohort(
				cohort = heldoutCohort, ids = heldoutIds,
				baselineReferences = baselineReferences
			)
			oracle <- data.frame(
				rowId = as.numeric(heldoutIds$rowId),
				treatment = as.integer(heldoutCohort$treatment),
				outcome = as.integer(heldoutCohort$outcome),
				mu0True = as.numeric(heldoutCohort$mu0True),
				mu1True = as.numeric(heldoutCohort$mu1True),
				stringsAsFactors = FALSE
			)
			trainingPopulation <- PatientLevelCausalEffect:::deriveTrainingPopulation(
				data = trainingData, outcomeId = 30L
			)
			trainingPrepared <- PatientLevelCausalEffect:::addTreatmentAsCovariate(
				data = trainingData
			)
			heldoutPrepared <- PatientLevelCausalEffect:::addTreatmentAsCovariate(
				data = heldoutData
			)
			heldoutComparator <- PatientLevelCausalEffect:::setTreatment(
				data = heldoutPrepared, setTo = 0L
			)
			heldoutTarget <- PatientLevelCausalEffect:::setTreatment(
				data = heldoutPrepared, setTo = 1L
			)
			heldoutPopulation <- data.frame(rowId = oracle$rowId)
			dir.create(path = replicateDirectory, recursive = TRUE)
			cellSpecifications <- list(
				list(
					lambdaSelection = "lambda.1se",
					treatmentPenalized = FALSE
				),
				list(
					lambdaSelection = "lambda.min",
					treatmentPenalized = FALSE
				),
				list(
					lambdaSelection = "lambda.1se",
					treatmentPenalized = TRUE
				),
				list(
					lambdaSelection = "lambda.min",
					treatmentPenalized = TRUE
				)
			)
			cellResults <- list()
			for (cellSpecification in cellSpecifications) {
				cellKey <- cellResultKey(
					lambdaSelection = cellSpecification$lambdaSelection,
					treatmentPenalized = cellSpecification$treatmentPenalized
				)
				fitDirectory <- file.path(
					replicateDirectory,
					if (cellSpecification$treatmentPenalized) {
						paste0(cellSpecification$lambdaSelection, "-penalized")
					} else {
						paste0(cellSpecification$lambdaSelection, "-exempt")
					}
				)
				cellResults[[cellKey]] <- runBenchmarkCell(
					scenarioName = scenarioName,
					replicate = replicate,
					lambdaSelection = cellSpecification$lambdaSelection,
					treatmentPenalized = cellSpecification$treatmentPenalized,
					trainingPrepared = trainingPrepared,
					trainingPopulation = trainingPopulation,
					heldoutComparator = heldoutComparator,
					heldoutTarget = heldoutTarget,
					heldoutPopulation = heldoutPopulation,
					oracle = oracle,
					cvSeed = cvSeed,
					fitDirectory = fitDirectory
				)
			}

			expectedSettings <- PatientLevelCausalEffect:::createGlmnetOutcomeModelSettings(
				outcomeType = "binary", alpha = 0, lambda = NULL,
				nfolds = 10L, seed = cvSeed, lambdaSelection = "lambda.1se"
			)
			expectedFoldIds <- PatientLevelCausalEffect:::createGlmnetFolds(
				y = trainingPopulation$outcomeCount,
				settings = expectedSettings
			)
			for (cellResult in cellResults) {
				artifactSettings <- cellResult$artifact$settings
				assertBenchmark(
					condition = identical(x = artifactSettings$outcomeType, y = "binary") &&
						identical(x = artifactSettings$alpha, y = 0) &&
						is.null(artifactSettings$lambda) &&
						identical(x = artifactSettings$nfolds, y = 10L) &&
						identical(x = artifactSettings$seed, y = cvSeed),
					message = "CV settings differ from the fixed simulation design.",
					scenarioName = scenarioName, replicate = replicate,
					cell = cellResult$cellLabel
				)
				cellFoldIds <- PatientLevelCausalEffect:::createGlmnetFolds(
					y = trainingPopulation$outcomeCount,
					settings = artifactSettings
				)
				assertBenchmark(
					condition = identical(x = cellFoldIds, y = expectedFoldIds),
					message = "fold IDs differ across the four cells.",
					scenarioName = scenarioName, replicate = replicate,
					cell = cellResult$cellLabel
				)
			}

			for (treatmentPenalized in c(FALSE, TRUE)) {
				oneSeCell <- cellResults[[cellResultKey(
					lambdaSelection = "lambda.1se",
					treatmentPenalized = treatmentPenalized
				)]]
				minCell <- cellResults[[cellResultKey(
					lambdaSelection = "lambda.min",
					treatmentPenalized = treatmentPenalized
				)]]
				contrastCell <- sprintf(
					"lambdaSelection=lambda.1se vs lambda.min,treatmentPenalized=%s",
					treatmentPenalized
				)
				for (component in c("lambda", "cvm", "cvsd")) {
					assertBenchmark(
						condition = identical(
							x = oneSeCell$fit[[component]],
							y = minCell$fit[[component]]
						),
						message = sprintf(
							"CV path component '%s' differs across selectors.", component
						),
						scenarioName = scenarioName, replicate = replicate,
						cell = contrastCell
					)
				}
			}

			if (scenarioIndex == 1L && replicate == 1L) {
				publicCell <- cellResults[[cellResultKey(
					lambdaSelection = "lambda.1se",
					treatmentPenalized = FALSE
				)]]
				publicCellLabel <- paste0(
					publicCell$cellLabel, ",public S-learner check"
				)
				tryCatch(
					expr = {
						publicLearner <- PatientLevelCausalEffect::createPlceLearner(
							plceSettings = PatientLevelCausalEffect::createSLearnerSettings(
								outcomeId = 30L,
								outcomeModelSettings = expectedSettings
							)
						)
						publicPath <- file.path(
							replicateDirectory, "public-s-learner"
						)
						publicLearner$fit(
							data = trainingData,
							outputDirectory = publicPath
						)
						publicPredictions <- publicLearner$predict(
							data = heldoutData,
							population = heldoutPopulation
						)
						assertBenchmark(
							condition = identical(
								x = publicPredictions$rowId,
								y = oracle$rowId
							),
							message = "public S-learner predictions are not ordered by held-out rowId.",
							scenarioName = scenarioName, replicate = replicate,
							cell = publicCellLabel
						)
						publicArtifact <- readRDS(file.path(
							publicPath, "model.rds"
						))
						maxMu0Difference <- max(abs(
							publicPredictions$mu0 - publicCell$predictions$mu0
						))
						maxMu1Difference <- max(abs(
							publicPredictions$mu1 - publicCell$predictions$mu1
						))
						maxPlceDifference <- max(abs(
							publicPredictions$plce - publicCell$predictions$plce
						))
						maxDifference <- max(
							maxMu0Difference, maxMu1Difference, maxPlceDifference
						)
						assertBenchmark(
							condition = is.finite(maxDifference) &&
								maxDifference <= 1e-10 &&
								identical(
									x = as.numeric(publicArtifact$selectedLambda),
									y = as.numeric(publicCell$selectedLambda)
								),
							message = sprintf(
								"public S-learner predictions differ from the exempt adapter by %g.",
								maxDifference
							),
							scenarioName = scenarioName, replicate = replicate,
							cell = publicCellLabel
						)
					},
					error = function(error) {
						if (inherits(x = error, what = "glmnetCvBenchmarkError")) {
							stop(error)
						}
						abortBenchmark(
							message = conditionMessage(error),
							scenarioName = scenarioName,
							replicate = replicate,
							cell = publicCellLabel,
							parent = error
						)
					}
				)
			}

			lapply(
				X = cellResults,
				FUN = function(cellResult) {
					metrics <- cellResult$metrics
					data.frame(
						scenario = as.character(scenarioName),
						replicate = as.integer(replicate),
						trainSeed = as.integer(trainSeed),
						testSeed = as.integer(testSeed),
						cvSeed = as.integer(cvSeed),
						treatmentPenalized = as.logical(
							cellResult$treatmentPenalized
						),
						lambdaSelection = as.character(
							cellResult$lambdaSelection
						),
						selectedLambda = as.numeric(metrics$selectedLambda),
						treatmentCoefficient = as.numeric(
							metrics$treatmentCoefficient
						),
						meanAbsPlce = as.numeric(metrics$meanAbsPlce),
						sdPlce = as.numeric(metrics$sdPlce),
						plceBias = as.numeric(metrics$plceBias),
						plceRmse = as.numeric(metrics$plceRmse),
						plceCorrelation = as.numeric(
							metrics$plceCorrelation
						),
						mu0Rmse = as.numeric(metrics$mu0Rmse),
						mu1Rmse = as.numeric(metrics$mu1Rmse),
						mu0CalibrationError = as.numeric(
							metrics$mu0CalibrationError
						),
						mu1CalibrationError = as.numeric(
							metrics$mu1CalibrationError
						),
						factualBrier = as.numeric(metrics$factualBrier),
						factualLogLoss = as.numeric(
							metrics$factualLogLoss
						),
						factualCalibrationError = as.numeric(
							metrics$factualCalibrationError
						),
						stringsAsFactors = FALSE
					)
				}
			)
		},
		error = function(error) {
			if (inherits(x = error, what = "glmnetCvBenchmarkError")) {
				stop(error)
			}
			abortBenchmark(
				message = conditionMessage(error),
				scenarioName = scenarioName,
				replicate = replicate,
				cell = "replicate setup",
				parent = error
			)
		}
	)
}

computePairedSummary <- function(metrics) {
	findRows <- function(scenarioName, treatmentPenalized, lambdaSelection) {
		selected <- metrics$scenario == scenarioName &
			metrics$treatmentPenalized == treatmentPenalized &
			metrics$lambdaSelection == lambdaSelection
		rows <- metrics[selected, , drop = FALSE]
		rows[order(rows$replicate), , drop = FALSE]
	}
	summaryRows <- list()
	addContrast <- function(
		scenarioName,
		contrastLabel,
		firstRows,
		secondRows
	) {
		replicateIds <- intersect(
			x = unique(firstRows$replicate),
			y = unique(secondRows$replicate)
		)
		replicateIds <- sort(replicateIds)
		rows <- vector(mode = "list", length = length(benchmarkMetricNames))
		for (metricIndex in seq_along(benchmarkMetricNames)) {
			metric <- benchmarkMetricNames[[metricIndex]]
			first <- firstRows[[metric]][
				match(x = replicateIds, table = firstRows$replicate)
			]
			second <- secondRows[[metric]][
				match(x = replicateIds, table = secondRows$replicate)
			]
			if (metric == "plceCorrelation") {
				defined <- is.finite(first) & is.finite(second)
				first <- first[defined]
				second <- second[defined]
			}
			pairCount <- length(first)
			differences <- first - second
			meanFirst <- if (pairCount > 0L) {
				mean(first)
			} else {
				NA_real_
			}
			meanSecond <- if (pairCount > 0L) {
				mean(second)
			} else {
				NA_real_
			}
			meanDifference <- if (pairCount > 0L) {
				mean(differences)
			} else {
				NA_real_
			}
			if (pairCount >= 2L && all(is.finite(differences))) {
				standardError <- stats::sd(differences) / sqrt(pairCount)
				criticalValue <- stats::qt(p = 0.975, df = pairCount - 1L)
				ciLower <- meanDifference - criticalValue * standardError
				ciUpper <- meanDifference + criticalValue * standardError
			} else {
				ciLower <- NA_real_
				ciUpper <- NA_real_
			}
			rows[[metricIndex]] <- data.frame(
				scenario = as.character(scenarioName),
				contrast = as.character(contrastLabel),
				metric = as.character(metric),
				meanFirst = as.numeric(meanFirst),
				meanSecond = as.numeric(meanSecond),
				meanDifference = as.numeric(meanDifference),
				ciLower = as.numeric(ciLower),
				ciUpper = as.numeric(ciUpper),
				pairCount = as.integer(pairCount),
				stringsAsFactors = FALSE
			)
		}
		rows
	}
	for (scenario in benchmarkScenarios) {
		scenarioName <- scenario$name
		for (treatmentPenalized in c(FALSE, TRUE)) {
			penaltyLabel <- if (treatmentPenalized) {
				"penalized"
			} else {
				"exempt"
			}
			summaryRows <- c(summaryRows, addContrast(
				scenarioName = scenarioName,
				contrastLabel = paste0(
					"lambda.min - lambda.1se [", penaltyLabel, "]"
				),
				firstRows = findRows(
					scenarioName = scenarioName,
					treatmentPenalized = treatmentPenalized,
					lambdaSelection = "lambda.min"
				),
				secondRows = findRows(
					scenarioName = scenarioName,
					treatmentPenalized = treatmentPenalized,
					lambdaSelection = "lambda.1se"
				)
			))
		}
		for (lambdaSelection in c("lambda.1se", "lambda.min")) {
			summaryRows <- c(summaryRows, addContrast(
				scenarioName = scenarioName,
				contrastLabel = paste0(
					"exempt - penalized [", lambdaSelection, "]"
				),
				firstRows = findRows(
					scenarioName = scenarioName,
					treatmentPenalized = FALSE,
					lambdaSelection = lambdaSelection
				),
				secondRows = findRows(
					scenarioName = scenarioName,
					treatmentPenalized = TRUE,
					lambdaSelection = lambdaSelection
				)
			))
		}
	}
	result <- do.call(rbind, summaryRows)
	rownames(result) <- NULL
	result
}

validateBenchmarkOutputFile <- function(outputFile) {
	if (!is.character(outputFile) || length(outputFile) != 1L ||
		is.na(outputFile) || !nzchar(outputFile)) {
		rlang::abort(
			"outputFile must be one nonempty character path."
		)
	}
	parentDirectory <- dirname(outputFile)
	if (!dir.exists(parentDirectory)) {
		rlang::abort(
			"outputFile must have an existing parent directory."
		)
	}
	if (file.exists(outputFile)) {
		rlang::abort("outputFile must not already exist.")
	}
	invisible(outputFile)
}

evaluateGlmnetCvSelection <- function(outputFile) {
	validateBenchmarkOutputFile(outputFile = outputFile)
	rows <- list()
	for (scenarioIndex in seq_along(benchmarkScenarios)) {
		scenario <- benchmarkScenarios[[scenarioIndex]]
		for (replicate in seq_len(benchmarkReplicates)) {
			replicateRows <- runBenchmarkReplicate(
				scenario = scenario,
				scenarioIndex = scenarioIndex,
				replicate = replicate
			)
			rows <- c(rows, replicateRows)
		}
	}
	metrics <- do.call(rbind, rows)
	rownames(metrics) <- NULL
	utils::write.csv(
		x = metrics, file = outputFile,
		row.names = FALSE, na = "NA"
	)
	pairedSummary <- computePairedSummary(metrics = metrics)
	print(pairedSummary, row.names = FALSE)
	cat(sprintf("R version: %s\n", R.version.string))
	cat(sprintf(
		"glmnet version: %s\n",
		as.character(utils::packageVersion("glmnet"))
	))
	invisible(metrics)
}

if (sys.nframe() == 0L) {
	if (requireNamespace("devtools", quietly = TRUE)) {
		devtools::load_all(quiet = TRUE)
	} else {
		pkgload::load_all(quiet = TRUE)
	}
	arguments <- commandArgs(trailingOnly = TRUE)
	if (length(arguments) != 1L) {
		stop(
			"Usage: Rscript extras/evaluateGlmnetCvSelection.R /path/to/metrics.csv",
			call. = FALSE
		)
	}
	evaluateGlmnetCvSelection(outputFile = arguments[[1L]])
}
