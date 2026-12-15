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

#' Create glmnet outcome model settings
#'
#' @param outcomeType Either binary or continuous.
#' @param alpha Elastic-net mixing parameter in `[0, 1]`.
#' @param lambda Optional single positive penalty. NULL uses cross-validation.
#' @param nfolds Number of cross-validation folds, at least three.
#' @param seed Nonnegative integer random seed.
#' @param lambdaSelection Cross-validation rule: either `"lambda.1se"` (default)
#'   or `"lambda.min"`. `lambda.min` minimizes mean CV error; `lambda.1se` is
#'   the largest lambda within one standard error of the minimum. Both use the
#'   existing outcome-model CV loss and neither selects directly for CATE error.
#' @details With `lambda = NULL`, deterministic folds select the configured
#'   `lambdaSelection` rule from `glmnet::cv.glmnet()`. Binary tuning requires
#'   at least `nfolds` rows of each outcome class; continuous tuning requires at
#'   least `nfolds` rows. Supply a positive lambda to bypass tuning; the
#'   selector is still validated but unused. Fits standardize covariates
#'   internally and require at least two covariate columns. These folds perform
#'   model tuning, not causal cross-fitting; repeated episodes from one subject
#'   are not grouped.
#' @returns A `GlmnetOutcomeModelSettings` and `OutcomeModelSettings` list.
#' @export
createGlmnetOutcomeModelSettings <- function(
	outcomeType = c("binary", "continuous"),
	alpha = 1,
	lambda = NULL,
	nfolds = 10L,
	seed = 1L,
	lambdaSelection = "lambda.1se"
) {
	if (missing(outcomeType)) {
		outcomeType <- "binary"
	}
	settings <- structure(
		.Data = list(
			backend = "glmnet", outcomeType = outcomeType, alpha = alpha,
			lambda = lambda, nfolds = nfolds, seed = seed,
			lambdaSelection = lambdaSelection
		),
		class = c("GlmnetOutcomeModelSettings", "OutcomeModelSettings")
	)
	validateOutcomeModelSettings(settings = settings)
	settings$nfolds <- as.integer(nfolds)
	settings$seed <- as.integer(seed)
	settings
}

#' Create linear-regression meta-model settings
#'
#' @param lambda Optional positive penalty. `NULL` uses cross-validation.
#' @param nfolds Number of cross-validation folds, at least three.
#' @param seed Nonnegative integer random seed.
#' @returns A `LinearRegressionMetaModelSettings` and `MetaModelSettings` list.
#' @export
createLinearRegressionMetaModelSettings <- function(
	lambda = NULL,
	nfolds = 10L,
	seed = 1L
) {
	settings <- structure(
		.Data = list(
			method = "linearRegression",
			lambda = lambda,
			nfolds = nfolds,
			seed = seed
		),
		class = c("LinearRegressionMetaModelSettings", "MetaModelSettings")
	)
	validateMetaModelSettings(settings = settings)
	settings$nfolds <- as.integer(settings$nfolds)
	settings$seed <- as.integer(settings$seed)
	settings
}

#' Create random-forest meta-model settings
#'
#' @param numberOfTrees Number of trees to grow.
#' @param numberOfVariablesToTry Optional number of variables to try per split.
#' @param importance Variable-importance calculation mode.
#' @param minimumNodeSize Minimum node size eligible for splitting.
#' @param minimumTerminalNodeSize Minimum terminal node size.
#' @param maximumDepth Optional maximum tree depth.
#' @param sampleWithReplacement Whether to sample rows with replacement.
#' @param sampleFraction Optional fraction of rows sampled per tree.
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
#' @param regularizationFactor Gain regularization factor.
#' @param regularizationUsesDepth Whether regularization uses tree depth.
#' @param calculateOutOfBagError Whether to calculate out-of-bag error.
#' @param seed Nonnegative integer random seed.
#' @returns A `RandomForestMetaModelSettings` and `MetaModelSettings` list.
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
	seed = 1L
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
			seed = seed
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
	settings$numberOfRandomSplits <- as.integer(settings$numberOfRandomSplits)
	settings$seed <- as.integer(settings$seed)
	settings
}

#' Create binary S-learner settings
#'
#' @param outcomeId Positive outcome cohort identifier.
#' @param outcomeModelSettings A binary outcome model specification.
#' @param interactionCovariateIds Optional explicit covariate identifiers.
#' @returns A classed `SLearnerSettings` list.
#' @details Outcome model adapters return probabilities before PLCE is calculated.
#'   For native glmnet fits, the S-learner treatment covariate with ID `999` is
#'   exempt from regularization in both explicit-lambda and cross-validated
#'   fits: a column-aligned `penalty.factor` of zero is passed to `glmnet()` or
#'   `cv.glmnet()`, while baseline features retain factor one. Recognized
#'   PatientLevelPrediction Ridge logistic models produced by
#'   `setRidgeRegression()` add `999` to the Cyclops prior exclusions in a
#'   fit-local copy of `modelSettings`; the caller's settings and the adapter's
#'   `getSettings()` value are unchanged, although the fitted PLP artifact may
#'   record the effective exclusion. Other PatientLevelPrediction models
#'   are forwarded unchanged and receive no exemption guarantee, and T- and
#'   X-learner fits are unchanged.
#'
#'   When a recognized PLP Ridge model has a nonempty
#'   `param$includeCovariateIds`, that selection must include `999`; otherwise
#'   fitting fails rather than silently dropping treatment. The exemption is
#'   mandatory for supported S-learner backends and cannot be enabled or
#'   disabled per fit. Baseline features and any future treatment interactions
#'   remain penalized. glmnet rescales submitted penalty factors to sum to the
#'   number of variables internally, so effective baseline penalties need not
#'   match an all-penalized fit. Treatment exemption applies independently of
#'   the cross-validated `lambdaSelection` rule; see
#'   `createGlmnetOutcomeModelSettings()`. The exemption does not guarantee a
#'   nonzero treatment estimate and does not protect against confounding or
#'   other sources of bias.
#' @examples
#' settings <- createSLearnerSettings(
#' 	outcomeId = 30L,
#' 	outcomeModelSettings = createGlmnetOutcomeModelSettings()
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
#' 	targetOutcomeModelSettings = createGlmnetOutcomeModelSettings(),
#' 	comparatorOutcomeModelSettings = createGlmnetOutcomeModelSettings()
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
		is.numeric(value) && !is.complex(value) && is.null(dim(value)) &&
			length(value) == 1L && !is.na(value) && is.finite(value)
	}
	isWholeNumber <- function(value, minimum) {
		isNumericScalar(value) && value == floor(value) && value >= minimum &&
			value <= .Machine$integer.max
	}
	isCharacterScalar <- function(value) {
		is.character(value) && is.null(dim(value)) && length(value) == 1L &&
			!is.na(value)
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
		c("method", "lambda", "nfolds", "seed")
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
			"seed"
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
		if (!is.null(settings[["lambda"]]) &&
			(!isNumericScalar(settings[["lambda"]]) || settings[["lambda"]] <= 0)) {
			abortInvalidField(field = "lambda")
		}
		if (!isWholeNumber(settings[["nfolds"]], minimum = 3)) {
			abortInvalidField(field = "nfolds")
		}
		if (!isWholeNumber(settings[["seed"]], minimum = 0)) {
			abortInvalidField(field = "seed")
		}
		return(invisible(settings))
	}

	if (!isWholeNumber(settings[["numberOfTrees"]], minimum = 1)) {
		abortInvalidField(field = "numberOfTrees")
	}
	if (!is.null(settings[["numberOfVariablesToTry"]]) &&
		!isWholeNumber(settings[["numberOfVariablesToTry"]], minimum = 1)) {
		abortInvalidField(field = "numberOfVariablesToTry")
	}
	if (!isCharacterScalar(settings[["importance"]]) ||
		!settings[["importance"]] %in% c(
			"none", "impurity", "impurityCorrected", "permutation"
		)) {
		abortInvalidField(field = "importance")
	}
	if (!isWholeNumber(settings[["minimumNodeSize"]], minimum = 1)) {
		abortInvalidField(field = "minimumNodeSize")
	}
	if (!isWholeNumber(settings[["minimumTerminalNodeSize"]], minimum = 1)) {
		abortInvalidField(field = "minimumTerminalNodeSize")
	}
	if (!is.null(settings[["maximumDepth"]]) &&
		!isWholeNumber(settings[["maximumDepth"]], minimum = 1)) {
		abortInvalidField(field = "maximumDepth")
	}
	if (!isLogicalScalar(settings[["sampleWithReplacement"]])) {
		abortInvalidField(field = "sampleWithReplacement")
	}
	if (!is.null(settings[["sampleFraction"]]) &&
		(!isNumericScalar(settings[["sampleFraction"]]) ||
			settings[["sampleFraction"]] <= 0 || settings[["sampleFraction"]] > 1)) {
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
	if (!isNumericScalar(settings[["regularizationFactor"]]) ||
		settings[["regularizationFactor"]] <= 0 ||
		settings[["regularizationFactor"]] > 1) {
		abortInvalidField(field = "regularizationFactor")
	}
	if (!isWholeNumber(settings[["seed"]], minimum = 0)) {
		abortInvalidField(field = "seed")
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
	isGlmnet <- inherits(x = settings, what = "GlmnetOutcomeModelSettings")
	if (!is.list(settings) || !inherits(x = settings, what = "OutcomeModelSettings") ||
		isPlp == isGlmnet || anyDuplicated(names(settings))) {
		rlang::abort(paste0(argumentName, " must be a supported OutcomeModelSettings specification."))
	}
	requiredFields <- if (isPlp) {
		c("backend", "modelSettings", "hyperParameterSettings")
	} else {
		c("backend", "outcomeType", "alpha", "lambda", "nfolds", "seed")
	}
	if (!all(requiredFields %in% names(settings))) {
		rlang::abort(paste0(argumentName, " is missing required fields."))
	}
	backend <- if (isPlp) {
		"plp"
	} else {
		"glmnet"
	}
	if (!identical(x = settings[["backend"]], y = backend)) {
		rlang::abort(paste0(argumentName, "$backend must be ", backend, "."))
	}
	if (isPlp) {
		validateModelSettings(
			modelSettings = settings[["modelSettings"]],
			argumentName = paste0(argumentName, "$modelSettings")
		)
		validateHyperparameterSettings(
			hyperparameterSettings = settings[["hyperParameterSettings"]],
			argumentName = paste0(argumentName, "$hyperParameterSettings")
		)
	} else {
		outcomeType <- settings[["outcomeType"]]
		if (!is.character(outcomeType) || length(outcomeType) != 1L ||
			!is.null(dim(outcomeType)) || is.na(outcomeType) ||
			!outcomeType %in% c("binary", "continuous")) {
			rlang::abort(paste0(argumentName, "$outcomeType must be binary or continuous."))
		}
		for (field in c("alpha", "lambda", "nfolds", "seed")) {
			value <- settings[[field]]
			if (field == "lambda" && is.null(value)) {
				next
			}
			valid <- is.numeric(value) && !is.complex(value) &&
				is.null(dim(value)) && length(value) == 1L &&
				!is.na(value) && is.finite(value)
			if (valid) {
				valid <- switch(
					field,
					alpha = value >= 0 && value <= 1,
					lambda = value > 0,
					nfolds = value >= 3 && value == floor(value) && value <= .Machine$integer.max,
					seed = value >= 0 && value == floor(value) && value <= .Machine$integer.max
				)
			}
			if (!valid) {
				rlang::abort(paste0(argumentName, "$", field, " is invalid."))
			}
		}
		if ("lambdaSelection" %in% names(settings)) {
			value <- settings[["lambdaSelection"]]
			validSelection <- is.character(value) &&
				is.null(attributes(value)) && length(value) == 1L &&
				!is.na(value) &&
				value %in% c("lambda.1se", "lambda.min")
			if (!validSelection) {
				rlang::abort(paste0(
					argumentName,
					"$lambdaSelection must be \"lambda.1se\" or \"lambda.min\"."
				))
			}
		}
	}
	invisible(settings)
}

validateBinaryOutcomeModelSettings <- function(settings, argumentName) {
	validateOutcomeModelSettings(settings = settings, argumentName = argumentName)
	if (identical(x = settings[["backend"]], y = "glmnet") &&
		settings[["outcomeType"]] != "binary") {
		rlang::abort(paste0(argumentName, " must specify a binary outcome model."))
	}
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
