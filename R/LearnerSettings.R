#' Create PatientLevelPrediction outcome model settings
#'
#' @param modelSettings An opaque PatientLevelPrediction modelSettings object.
#' @param hyperParameterSettings Optional hyperparameterSettings object.
#' @returns A `PlpOutcomeModelSettings` and `OutcomeModelSettings` list.
#' @export
createPlpOutcomeModelSettings <- function(modelSettings, hyperParameterSettings = NULL) {
	settings <- structure(
		.Data = list(
			backend = "plp",
			modelSettings = modelSettings,
			hyperParameterSettings = hyperParameterSettings
		),
		class = c("PlpOutcomeModelSettings", "OutcomeModelSettings")
	)
	validateOutcomeModelSettings(settings = settings)
	settings
}

#' Create linear-regression meta-model settings
#'
#' @param prior A `cyclopsPrior` object created by [Cyclops::createPrior()].
#'   Supported prior types are `"none"`, `"laplace"`, `"normal"`, and
#'   `"elasticnet"`.
#' @param control A `cyclopsControl` object created by
#'   [Cyclops::createControl()].
#' @param normalize Character scalar specifying the per-covariate scaling mode
#'   applied consistently across `fit()` and `predict()` inside
#'   `CyclopsLinearMetaModel`. Supported values are `"max"` (default), `"stdev"`,
#'   and `"none"`.
#' @returns A `LinearRegressionMetaModelSettings` and `MetaModelSettings` list.
#' @details Covariate scaling is managed inside `CyclopsLinearMetaModel` before
#'   calling [Cyclops::convertToCyclopsData()] with `normalize = NULL`, and the
#'   fitted per-`covariateId` training-arm scales are persisted in
#'   `model.rds$featureScales`:
#'
#'   - `"max"`: Divide each covariate by its training-arm
#'     `max(abs(covariateValue))`, preserving sparsity and leaving binary `0/1`
#'     features at scale `1`.
#'   - `"stdev"`: Divide each non-indicator covariate by its training-arm
#'     population standard deviation across all `nrow(population)` rows
#'     (including implicit zeros), keeping binary `0/1` indicators at scale `1`.
#'   - `"none"`: Disable covariate scaling.
#'
#'   When `normalize` is not `"none"`, raw `cyclopsFit` coefficients returned by
#'   `learner$getModel()` or stored in `model.rds$model` live on the scaled
#'   covariate space; direct callers of `stats::predict()` on that raw fit must
#'   apply `featureScales` first (or fit with `normalize = "none"`).
#'   `XLearner$predict()` applies stored scales automatically and still clamps
#'   finite linear extrapolations to `[-1, 1]`.
#' @export
createLinearRegressionMetaModelSettings <- function(
	prior = Cyclops::createPrior(priorType = "laplace", useCrossValidation = TRUE),
	control = Cyclops::createControl(
		cvType = "auto",
		fold = 10L,
		seed = 1L,
		noiseLevel = "silent"
	),
	normalize = "max"
) {
	settings <- structure(
		.Data = list(
			method = "linearRegression",
			prior = prior,
			control = control,
			normalize = normalize
		),
		class = c("LinearRegressionMetaModelSettings", "MetaModelSettings")
	)
	validateMetaModelSettings(settings = settings)
	settings
}

#' Create random-forest meta-model settings
#'
#' @param numberOfTrees Positive whole-number vector of tree counts to grow or
#'   tune.
#' @param numberOfVariablesToTry Optional positive whole-number vector of
#'   variables to try per split.
#' @param importance Variable-importance calculation mode.
#' @param minimumNodeSize Positive whole-number vector of minimum node sizes
#'   eligible for splitting.
#' @param minimumTerminalNodeSize Positive whole-number vector of minimum
#'   terminal node sizes.
#' @param maximumDepth Optional nonnegative whole-number vector of maximum tree
#'   depths (`0L` specifies unlimited depth, matching `ranger`).
#' @param sampleWithReplacement Whether to sample rows with replacement.
#' @param sampleFraction Optional numeric vector in `(0, 1]` of row fractions
#'   sampled per tree.
#' @param splitRule Regression split rule.
#' @param numberOfRandomSplits Number of random splits for `"extraTrees"`.
#' @param maximumStatisticAlpha Maximum-statistic splitting threshold.
#' @param minimumStatisticProportion Minimum covariate proportion for
#'   maximum-statistic splitting.
#' @param splitSelectionWeights Optional named covariate-ID weight vector.
#' @param alwaysSplitCovariateIds Optional covariate IDs always considered for
#'   splitting.
#' @param scalePermutationImportance Whether to scale permutation importance.
#' @param calculateLocalImportance Whether to calculate local importance.
#' @param regularizationFactor Numeric vector in `(0, 1]` of gain
#'   regularization factors.
#' @param regularizationUsesDepth Whether regularization uses tree depth.
#' @param calculateOutOfBagError Whether to calculate out-of-bag error.
#' @param seed Nonnegative integer random seed. Positive integers (`>= 1L`)
#'   produce reproducible fits, while `0L` delegates random seed generation to
#'   `ranger` (non-deterministic, matching `ranger::ranger()`).
#' @param numberOfThreads Optional positive integer number of threads passed to
#'   `ranger` (`NULL` delegates thread selection to `ranger`).
#' @returns A `RandomForestMetaModelSettings` and `MetaModelSettings` list.
#' @details Seven parameters (`numberOfTrees`, `numberOfVariablesToTry`,
#'   `minimumNodeSize`, `minimumTerminalNodeSize`, `maximumDepth`,
#'   `sampleFraction`, and `regularizationFactor`) accept non-empty vectors of
#'   unique finite candidate values defining a Cartesian hyperparameter grid.
#'   For `maximumDepth`, `NULL` leaves the depth unset (defaulting to
#'   unlimited depth in `ranger`), and `0L` also explicitly requests unlimited
#'   depth in either single-value or multi-value vectors.
#'
#'   When the Cartesian grid contains more than one candidate, out-of-bag error
#'   tuning requires `calculateOutOfBagError = TRUE`, and when
#'   `sampleWithReplacement = FALSE`, any explicit `sampleFraction` vector must
#'   be strictly less than `1` (leaving `sampleFraction = NULL` is permitted
#'   because `ranger` defaults to `0.632` without replacement).
#'
#'   When tuning multiple candidates with `importance = "impurityCorrected"`,
#'   the winning refit computes corrected impurity importance using permuted
#'   shadow variables—so its forest and `prediction.error` may differ from the
#'   `importance = "none"` selection pass recorded in
#'   `tuningResults$bestOobMse`—and `ranger::predict()` emits an advisory
#'   warning against using an `impurity_corrected` forest for prediction.
#' @export
createRandomForestMetaModelSettings <- function(
	numberOfTrees = 500L,
	numberOfVariablesToTry = NULL,
	importance = "none",
	minimumNodeSize = 5L,
	minimumTerminalNodeSize = 1L,
	maximumDepth = NULL,
	sampleWithReplacement = TRUE,
	sampleFraction = NULL,
	splitRule = "variance",
	numberOfRandomSplits = 1L,
	maximumStatisticAlpha = 0.5,
	minimumStatisticProportion = 0.1,
	splitSelectionWeights = NULL,
	alwaysSplitCovariateIds = NULL,
	scalePermutationImportance = FALSE,
	calculateLocalImportance = FALSE,
	regularizationFactor = 1,
	regularizationUsesDepth = FALSE,
	calculateOutOfBagError = TRUE,
	seed = 1L,
	numberOfThreads = 1L
) {
	settings <- structure(
		.Data = list(
			method = "randomForest",
			numberOfTrees = numberOfTrees,
			numberOfVariablesToTry = numberOfVariablesToTry,
			importance = importance,
			minimumNodeSize = minimumNodeSize,
			minimumTerminalNodeSize = minimumTerminalNodeSize,
			maximumDepth = maximumDepth,
			sampleWithReplacement = sampleWithReplacement,
			sampleFraction = sampleFraction,
			splitRule = splitRule,
			numberOfRandomSplits = numberOfRandomSplits,
			maximumStatisticAlpha = maximumStatisticAlpha,
			minimumStatisticProportion = minimumStatisticProportion,
			splitSelectionWeights = splitSelectionWeights,
			alwaysSplitCovariateIds = alwaysSplitCovariateIds,
			scalePermutationImportance = scalePermutationImportance,
			calculateLocalImportance = calculateLocalImportance,
			regularizationFactor = regularizationFactor,
			regularizationUsesDepth = regularizationUsesDepth,
			calculateOutOfBagError = calculateOutOfBagError,
			seed = seed,
			numberOfThreads = numberOfThreads
		),
		class = c("RandomForestMetaModelSettings", "MetaModelSettings")
	)
	validateMetaModelSettings(settings = settings)
	settings$numberOfTrees <- as.integer(settings$numberOfTrees)
	if (!is.null(settings$numberOfVariablesToTry)) {
		settings$numberOfVariablesToTry <- as.integer(settings$numberOfVariablesToTry)
	}
	settings$minimumNodeSize <- as.integer(settings$minimumNodeSize)
	settings$minimumTerminalNodeSize <- as.integer(settings$minimumTerminalNodeSize)
	if (!is.null(settings$maximumDepth)) {
		settings$maximumDepth <- as.integer(settings$maximumDepth)
	}
	if (!is.null(settings$sampleFraction)) {
		settings$sampleFraction <- as.numeric(settings$sampleFraction)
	}
	settings$regularizationFactor <- as.numeric(settings$regularizationFactor)
	settings$numberOfRandomSplits <- as.integer(settings$numberOfRandomSplits)
	settings$seed <- as.integer(settings$seed)
	if (!is.null(settings$numberOfThreads)) {
		settings$numberOfThreads <- as.integer(settings$numberOfThreads)
	}
	settings
}

#' Create binary S-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param outcomeModelSettings A binary outcome model specification.
#' @param interactionCovariateIds Optional explicit covariate identifiers.
#' @returns A classed `SLearnerSettings` list.
#' @details Outcome model adapters return probabilities before PLCE is calculated.
#'   Recognized PatientLevelPrediction Ridge logistic models produced by
#'   `setRidgeRegression()` add the S-learner treatment covariate with ID `999`
#'   to the Cyclops prior exclusions in a fit-local copy of `modelSettings`;
#'   the caller's settings and the adapter's `getSettings()` value are
#'   unchanged, although the fitted PLP artifact may record the effective
#'   exclusion. Other PatientLevelPrediction models are forwarded unchanged
#'   and receive no exemption guarantee, and T- and X-learner fits are
#'   unchanged.
#'
#'   When a recognized PLP Ridge model has a nonempty
#'   `param$includeCovariateIds`, that selection must include `999`; otherwise
#'   fitting fails rather than silently dropping treatment. The exemption is
#'   mandatory for supported S-learner models and cannot be enabled or
#'   disabled per fit. Baseline features and any future treatment interactions
#'   remain penalized. The exemption does not guarantee a nonzero treatment
#'   estimate and does not protect against confounding or other sources of
#'   bias.
#' @examples
#' settings <- createSLearnerSettings(
#' 	outcomeId = 30L,
#' 	outcomeModelSettings = createPlpOutcomeModelSettings(
#' 		modelSettings = PatientLevelPrediction::setLassoLogisticRegression()
#' 	)
#' )
#' stopifnot(inherits(x = settings, what = "SLearnerSettings"))
#' @export
createSLearnerSettings <- function(
	outcomeId,
	outcomeModelSettings,
	interactionCovariateIds = NULL
) {
	result <- tryCatch(
		expr = {
			validatedOutcomeId <- validateOutcomeId(outcomeId = outcomeId)
			validateBinaryOutcomeModelSettings(
				settings = outcomeModelSettings,
				argumentName = "outcomeModelSettings"
			)
			interactionIds <- if (missing(interactionCovariateIds)) {
				NULL
			} else if (is.null(interactionCovariateIds)) {
				rlang::abort("interactionCovariateIds must not be an empty vector.")
			} else {
				validateCovariateIds(
					covariateIds = interactionCovariateIds,
					argumentName = "interactionCovariateIds"
				)
			}
			structure(
				.Data = list(
					outcomeId = validatedOutcomeId,
					outcomeModelSettings = outcomeModelSettings,
					interactionCovariateIds = interactionIds
				),
				class = "SLearnerSettings"
			)
		},
		error = function(error) {
			logPlceEvent(
				level = "error", event = "validation.failed", fields = list(stage = "settings.s")
			)
			stop(error = error)
		}
	)
	logPlceEvent(
		level = "info", event = "settings.s.created",
		fields = list(learner_type = "S", outcome_id = result$outcomeId)
	)
	result
}

#' Create binary T-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param targetOutcomeModelSettings Target-arm binary outcome model specification.
#' @param comparatorOutcomeModelSettings Comparator-arm binary outcome model specification.
#' @returns A classed `TLearnerSettings` list.
#' @examples
#' settings <- createTLearnerSettings(
#' 	outcomeId = 30L,
#' 	targetOutcomeModelSettings = createPlpOutcomeModelSettings(
#' 		modelSettings = PatientLevelPrediction::setLassoLogisticRegression()
#' 	),
#' 	comparatorOutcomeModelSettings = createPlpOutcomeModelSettings(
#' 		modelSettings = PatientLevelPrediction::setLassoLogisticRegression()
#' 	)
#' )
#' stopifnot(inherits(x = settings, what = "TLearnerSettings"))
#' @export
createTLearnerSettings <- function(
	outcomeId,
	targetOutcomeModelSettings,
	comparatorOutcomeModelSettings
) {
	result <- tryCatch(
		expr = {
			validatedOutcomeId <- validateOutcomeId(outcomeId = outcomeId)
			validateBinaryOutcomeModelSettings(
				settings = targetOutcomeModelSettings,
				argumentName = "targetOutcomeModelSettings"
			)
			validateBinaryOutcomeModelSettings(
				settings = comparatorOutcomeModelSettings,
				argumentName = "comparatorOutcomeModelSettings"
			)
			structure(
				.Data = list(
					outcomeId = validatedOutcomeId,
					targetOutcomeModelSettings = targetOutcomeModelSettings,
					comparatorOutcomeModelSettings = comparatorOutcomeModelSettings
				),
				class = "TLearnerSettings"
			)
		},
		error = function(error) {
			logPlceEvent(
				level = "error", event = "validation.failed", fields = list(stage = "settings.t")
			)
			stop(error = error)
		}
	)
	logPlceEvent(
		level = "info", event = "settings.t.created",
		fields = list(learner_type = "T", outcome_id = result$outcomeId)
	)
	result
}

#' Create binary X-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param targetOutcomeModelSettings Target-arm binary outcome model settings.
#' @param comparatorOutcomeModelSettings Comparator-arm binary outcome model settings.
#' @param weightsModelSettings Binary outcome-model settings for future
#'   propensity-score estimation.
#' @param targetMetaModelSettings Target-arm pseudo-outcome meta-model settings.
#' @param comparatorMetaModelSettings Comparator-arm pseudo-outcome meta-model
#'   settings.
#' @returns A classed `XLearnerSettings` list.
#' @details This constructor configures a future X-learner only. It does not
#'   construct, fit, register, or evaluate an X-learner.
#' @export
createXLearnerSettings <- function(
	outcomeId,
	targetOutcomeModelSettings,
	comparatorOutcomeModelSettings,
	weightsModelSettings,
	targetMetaModelSettings,
	comparatorMetaModelSettings
) {
	result <- tryCatch(
		expr = {
			validatedOutcomeId <- validateOutcomeId(outcomeId = outcomeId)
			validateBinaryOutcomeModelSettings(
				settings = targetOutcomeModelSettings,
				argumentName = "targetOutcomeModelSettings"
			)
			validateBinaryOutcomeModelSettings(
				settings = comparatorOutcomeModelSettings,
				argumentName = "comparatorOutcomeModelSettings"
			)
			validateBinaryOutcomeModelSettings(
				settings = weightsModelSettings,
				argumentName = "weightsModelSettings"
			)
			validateMetaModelSettings(
				settings = targetMetaModelSettings,
				argumentName = "targetMetaModelSettings"
			)
			validateMetaModelSettings(
				settings = comparatorMetaModelSettings,
				argumentName = "comparatorMetaModelSettings"
			)
			structure(
				.Data = list(
					outcomeId = validatedOutcomeId,
					targetOutcomeModelSettings = targetOutcomeModelSettings,
					comparatorOutcomeModelSettings = comparatorOutcomeModelSettings,
					weightsModelSettings = weightsModelSettings,
					targetMetaModelSettings = targetMetaModelSettings,
					comparatorMetaModelSettings = comparatorMetaModelSettings
				),
				class = "XLearnerSettings"
			)
		},
		error = function(error) {
			logPlceEvent(
				level = "error",
				event = "validation.failed",
				fields = list(stage = "settings.x")
			)
			stop(error = error)
		}
	)
	logPlceEvent(
		level = "info",
		event = "settings.x.created",
		fields = list(learner_type = "X", outcome_id = result$outcomeId)
	)
	result
}

validateMetaModelSettings <- function(settings, argumentName = "metaModelSettings") {
	isNumericScalar <- function(value) {
		is.numeric(value) && !is.complex(value) && !is.object(value) &&
			is.null(dim(value)) && length(value) == 1L &&
			!is.na(value) && is.finite(value)
	}
	isWholeNumber <- function(value, minimum) {
		isNumericScalar(value) && value == floor(value) && value >= minimum &&
			value <= .Machine$integer.max
	}
	isNumericVector <- function(value) {
		is.numeric(value) && !is.complex(value) && !is.object(value) &&
			is.null(dim(value)) && length(value) >= 1L &&
			!anyNA(value) && all(is.finite(value)) && !anyDuplicated(value)
	}
	isWholeNumberVector <- function(value, minimum) {
		isNumericVector(value) && all(value == floor(value)) &&
			all(value >= minimum) && all(value <= .Machine$integer.max)
	}
	isCharacterScalar <- function(value) {
		is.character(value) && !is.object(value) && is.null(dim(value)) &&
			length(value) == 1L && !is.na(value)
	}
	isLogicalScalar <- function(value) {
		is.logical(value) && is.null(dim(value)) && length(value) == 1L &&
			!is.na(value)
	}
	abortInvalidField <- function(field) {
		rlang::abort(paste0(argumentName, "$", field, " is invalid."))
	}

	isLinearRegression <- inherits(
		x = settings,
		what = "LinearRegressionMetaModelSettings"
	)
	isRandomForest <- inherits(
		x = settings,
		what = "RandomForestMetaModelSettings"
	)
	if (!is.list(settings) || !inherits(x = settings, what = "MetaModelSettings") ||
		isLinearRegression == isRandomForest) {
		rlang::abort(paste0(
			argumentName,
			" must be a supported MetaModelSettings specification."
		))
	}

	specificClass <- if (isLinearRegression) {
		"LinearRegressionMetaModelSettings"
	} else {
		"RandomForestMetaModelSettings"
	}
	expectedClasses <- c(specificClass, "MetaModelSettings")
	if (!identical(x = class(settings), y = expectedClasses)) {
		rlang::abort(paste0(
			argumentName,
			" must be a supported MetaModelSettings specification."
		))
	}

	requiredFields <- if (isLinearRegression) {
		c("method", "prior", "control", "normalize")
	} else {
		c(
			"method",
			"numberOfTrees",
			"numberOfVariablesToTry",
			"importance",
			"minimumNodeSize",
			"minimumTerminalNodeSize",
			"maximumDepth",
			"sampleWithReplacement",
			"sampleFraction",
			"splitRule",
			"numberOfRandomSplits",
			"maximumStatisticAlpha",
			"minimumStatisticProportion",
			"splitSelectionWeights",
			"alwaysSplitCovariateIds",
			"scalePermutationImportance",
			"calculateLocalImportance",
			"regularizationFactor",
			"regularizationUsesDepth",
			"calculateOutOfBagError",
			"seed",
			"numberOfThreads"
		)
	}
	hasExactFields <- !is.null(names(settings)) &&
		length(names(settings)) == length(requiredFields) &&
		!anyNA(names(settings)) && !anyDuplicated(names(settings)) &&
		setequal(x = names(settings), y = requiredFields)
	if (!hasExactFields) {
		rlang::abort(paste0(
			argumentName,
			" must contain exactly the required fields without duplicate names."
		))
	}

	expectedMethod <- if (isLinearRegression) {
		"linearRegression"
	} else {
		"randomForest"
	}
	if (!isCharacterScalar(settings[["method"]]) ||
		!identical(x = settings[["method"]], y = expectedMethod)) {
		abortInvalidField(field = "method")
	}

	if (isLinearRegression) {
		prior <- settings[["prior"]]
		if (!is.list(prior) || !inherits(x = prior, what = "cyclopsPrior")) {
			abortInvalidField(field = "prior")
		}
		priorType <- prior[["priorType"]]
		validPriorType <- is.character(priorType) &&
			is.null(dim(priorType)) &&
			length(priorType) > 0L &&
			!anyNA(priorType) &&
			all(priorType %in% c("none", "laplace", "normal", "elasticnet"))
		if (!validPriorType) {
			abortInvalidField(field = "prior")
		}
		useCv <- prior[["useCrossValidation"]]
		if (!isLogicalScalar(useCv)) {
			abortInvalidField(field = "prior")
		}
		if (isTRUE(useCv) && all(priorType == "none")) {
			rlang::abort(paste0(
				argumentName,
				"$prior cannot enable useCrossValidation with priorType 'none'."
			))
		}
		control <- settings[["control"]]
		if (!is.list(control) || !inherits(x = control, what = "cyclopsControl")) {
			abortInvalidField(field = "control")
		}
		if (isTRUE(useCv)) {
			if (!isWholeNumber(control[["fold"]], minimum = 2)) {
				abortInvalidField(field = "control$fold")
			}
			if (!isWholeNumber(control[["minCVData"]], minimum = 1)) {
				abortInvalidField(field = "control$minCVData")
			}
		}
		normalize <- settings[["normalize"]]
		if (!isCharacterScalar(normalize) ||
			!normalize %in% c("max", "stdev", "none")) {
			abortInvalidField(field = "normalize")
		}
		return(invisible(settings))
	}

	if (!isWholeNumberVector(settings[["numberOfTrees"]], minimum = 1)) {
		abortInvalidField(field = "numberOfTrees")
	}
	if (!is.null(settings[["numberOfVariablesToTry"]]) &&
		!isWholeNumberVector(settings[["numberOfVariablesToTry"]], minimum = 1)) {
		abortInvalidField(field = "numberOfVariablesToTry")
	}
	if (!isCharacterScalar(settings[["importance"]]) ||
		!settings[["importance"]] %in% c(
			"none", "impurity", "impurityCorrected", "permutation"
		)) {
		abortInvalidField(field = "importance")
	}
	if (!isWholeNumberVector(settings[["minimumNodeSize"]], minimum = 1)) {
		abortInvalidField(field = "minimumNodeSize")
	}
	if (!isWholeNumberVector(settings[["minimumTerminalNodeSize"]], minimum = 1)) {
		abortInvalidField(field = "minimumTerminalNodeSize")
	}
	if (!is.null(settings[["maximumDepth"]]) &&
		!isWholeNumberVector(settings[["maximumDepth"]], minimum = 0)) {
		abortInvalidField(field = "maximumDepth")
	}
	if (!isLogicalScalar(settings[["sampleWithReplacement"]])) {
		abortInvalidField(field = "sampleWithReplacement")
	}
	if (!is.null(settings[["sampleFraction"]]) &&
		(!isNumericVector(settings[["sampleFraction"]]) ||
			any(settings[["sampleFraction"]] <= 0) ||
			any(settings[["sampleFraction"]] > 1))) {
		abortInvalidField(field = "sampleFraction")
	}
	if (!isCharacterScalar(settings[["splitRule"]]) ||
		!settings[["splitRule"]] %in% c("variance", "extraTrees", "maxStat")) {
		abortInvalidField(field = "splitRule")
	}
	if (!isWholeNumber(settings[["numberOfRandomSplits"]], minimum = 1)) {
		abortInvalidField(field = "numberOfRandomSplits")
	}
	if (!isNumericScalar(settings[["maximumStatisticAlpha"]]) ||
		settings[["maximumStatisticAlpha"]] <= 0 ||
		settings[["maximumStatisticAlpha"]] >= 1) {
		abortInvalidField(field = "maximumStatisticAlpha")
	}
	if (!isNumericScalar(settings[["minimumStatisticProportion"]]) ||
		settings[["minimumStatisticProportion"]] <= 0 ||
		settings[["minimumStatisticProportion"]] >= 0.5) {
		abortInvalidField(field = "minimumStatisticProportion")
	}

	splitSelectionWeightIds <- NULL
	if (!is.null(settings[["splitSelectionWeights"]])) {
		splitSelectionWeights <- settings[["splitSelectionWeights"]]
		splitSelectionWeightIds <- suppressWarnings(
			as.numeric(names(splitSelectionWeights))
		)
		validWeights <- is.numeric(splitSelectionWeights) &&
			!is.object(splitSelectionWeights) &&
			is.null(dim(splitSelectionWeights)) &&
			length(splitSelectionWeights) > 0L &&
			!anyNA(splitSelectionWeights) &&
			all(is.finite(splitSelectionWeights)) &&
			all(splitSelectionWeights >= 0 & splitSelectionWeights <= 1) &&
			any(splitSelectionWeights > 0) &&
			!is.null(names(splitSelectionWeights)) &&
			!anyNA(names(splitSelectionWeights)) &&
			all(is.finite(splitSelectionWeightIds)) &&
			all(splitSelectionWeightIds == floor(splitSelectionWeightIds)) &&
			all(splitSelectionWeightIds > 0) &&
			!anyDuplicated(splitSelectionWeightIds)
		if (!validWeights) {
			abortInvalidField(field = "splitSelectionWeights")
		}
	}

	alwaysSplitIds <- NULL
	if (!is.null(settings[["alwaysSplitCovariateIds"]])) {
		alwaysSplitIds <- validateCovariateIds(
			covariateIds = settings[["alwaysSplitCovariateIds"]],
			argumentName = paste0(argumentName, "$alwaysSplitCovariateIds"),
			allowNull = FALSE
		)
	}
	if (!is.null(splitSelectionWeightIds) && !is.null(alwaysSplitIds) &&
		length(intersect(x = splitSelectionWeightIds, y = alwaysSplitIds)) > 0L) {
		rlang::abort(paste0(
			argumentName,
			"$splitSelectionWeights and ",
			argumentName,
			"$alwaysSplitCovariateIds must not contain overlapping covariate IDs."
		))
	}

	for (field in c(
		"scalePermutationImportance",
		"calculateLocalImportance",
		"regularizationUsesDepth",
		"calculateOutOfBagError"
	)) {
		if (!isLogicalScalar(settings[[field]])) {
			abortInvalidField(field = field)
		}
	}
	if (!isNumericVector(settings[["regularizationFactor"]]) ||
		any(settings[["regularizationFactor"]] <= 0) ||
		any(settings[["regularizationFactor"]] > 1)) {
		abortInvalidField(field = "regularizationFactor")
	}
	if (!isWholeNumber(settings[["seed"]], minimum = 0)) {
		abortInvalidField(field = "seed")
	}
	if (!is.null(settings[["numberOfThreads"]]) &&
		!isWholeNumber(settings[["numberOfThreads"]], minimum = 1)) {
		abortInvalidField(field = "numberOfThreads")
	}

	tunableFields <- c(
		"numberOfTrees",
		"numberOfVariablesToTry",
		"minimumNodeSize",
		"minimumTerminalNodeSize",
		"maximumDepth",
		"sampleFraction",
		"regularizationFactor"
	)
	gridSize <- prod(as.numeric(vapply(
		X = tunableFields,
		FUN = function(field) max(1L, length(settings[[field]])),
		FUN.VALUE = integer(1L)
	)))
	if (gridSize > 1) {
		if (!isTRUE(settings[["calculateOutOfBagError"]])) {
			rlang::abort(paste0(
				argumentName,
				"$calculateOutOfBagError must be TRUE when tuning multiple candidate values."
			))
		}
		if (!isTRUE(settings[["sampleWithReplacement"]]) &&
			!is.null(settings[["sampleFraction"]]) &&
			any(settings[["sampleFraction"]] == 1)) {
			rlang::abort(paste0(
				argumentName,
				"$sampleFraction cannot contain 1 when sampleWithReplacement is FALSE ",
				"and tuning multiple candidate values."
			))
		}
	}

	if (settings[["numberOfRandomSplits"]] != 1L &&
		settings[["splitRule"]] != "extraTrees") {
		rlang::abort(paste0(
			argumentName,
			"$numberOfRandomSplits requires splitRule to be extraTrees."
		))
	}
	if ((settings[["maximumStatisticAlpha"]] != 0.5 ||
		settings[["minimumStatisticProportion"]] != 0.1) &&
		settings[["splitRule"]] != "maxStat") {
		rlang::abort(paste0(
			argumentName,
			"$maximumStatisticAlpha and $minimumStatisticProportion require ",
			"splitRule to be maxStat when nondefault."
		))
	}
	if (settings[["scalePermutationImportance"]] &&
		settings[["importance"]] != "permutation") {
		rlang::abort(paste0(
			argumentName,
			"$scalePermutationImportance requires permutation importance."
		))
	}
	if (settings[["calculateLocalImportance"]] &&
		settings[["importance"]] != "permutation") {
		rlang::abort(paste0(
			argumentName,
			"$calculateLocalImportance requires permutation importance."
		))
	}
	invisible(settings)
}

validateOutcomeModelSettings <- function(settings, argumentName = "outcomeModelSettings") {
	isPlp <- inherits(x = settings, what = "PlpOutcomeModelSettings")
	if (!is.list(settings) || !inherits(x = settings, what = "OutcomeModelSettings") ||
		!isPlp ||
		!identical(x = class(settings), y = c("PlpOutcomeModelSettings", "OutcomeModelSettings")) ||
		is.null(names(settings)) ||
		anyDuplicated(names(settings))) {
		rlang::abort(paste0(argumentName, " must be a supported OutcomeModelSettings specification."))
	}
	requiredFields <- c("backend", "modelSettings", "hyperParameterSettings")
	if (!all(requiredFields %in% names(settings))) {
		rlang::abort(paste0(argumentName, " is missing required fields."))
	}
	if (!identical(x = settings[["backend"]], y = "plp")) {
		rlang::abort(paste0(argumentName, "$backend must be plp."))
	}
	validateModelSettings(
		modelSettings = settings[["modelSettings"]],
		argumentName = paste0(argumentName, "$modelSettings")
	)
	validateHyperparameterSettings(
		hyperparameterSettings = settings[["hyperParameterSettings"]],
		argumentName = paste0(argumentName, "$hyperParameterSettings")
	)
	invisible(settings)
}

validateBinaryOutcomeModelSettings <- function(settings, argumentName) {
	validateOutcomeModelSettings(settings = settings, argumentName = argumentName)
	invisible(settings)
}

validateOutcomeId <- function(outcomeId, argumentName = "outcomeId") {
	valid <- is.numeric(outcomeId) && is.null(dim(outcomeId)) &&
		length(outcomeId) == 1L && !is.na(outcomeId) &&
		is.finite(outcomeId) && outcomeId == floor(outcomeId) &&
		outcomeId > 0 && outcomeId <= .Machine$integer.max
	if (!valid) {
		rlang::abort(paste0(argumentName, " must be one positive whole number."))
	}
	as.integer(outcomeId)
}

validateModelSettings <- function(modelSettings, argumentName) {
	if (!inherits(x = modelSettings, what = "modelSettings")) {
		rlang::abort(paste0(argumentName, " must inherit from modelSettings."))
	}
	invisible(modelSettings)
}

validateHyperparameterSettings <- function(hyperparameterSettings, argumentName) {
	if (!is.null(hyperparameterSettings) &&
		!inherits(x = hyperparameterSettings, what = "hyperparameterSettings")) {
		rlang::abort(paste0(argumentName, " must inherit from hyperparameterSettings."))
	}
	invisible(hyperparameterSettings)
}

validateCovariateIds <- function(covariateIds, argumentName, allowNull = TRUE) {
	if (is.null(covariateIds) && allowNull) {
		return(NULL)
	}
	valid <- is.numeric(covariateIds) && is.null(dim(covariateIds)) &&
		length(covariateIds) > 0L && !anyNA(covariateIds) &&
		all(is.finite(covariateIds)) &&
		all(covariateIds == floor(covariateIds)) &&
		all(covariateIds > 0) && !anyDuplicated(covariateIds)
	if (!valid) {
		rlang::abort(paste0(
			argumentName, " must contain unique positive whole-number numeric values."
		))
	}
	unclass(as.numeric(covariateIds))
}
