validateRowIds <- function(
	rowIds,
	argumentName,
	requireUnique = TRUE,
	allowEmpty = FALSE
) {
	valid <- is.numeric(rowIds) &&
		is.null(dim(rowIds)) && is.null(attributes(rowIds)) &&
		!inherits(x = rowIds, what = "integer64") &&
		(allowEmpty || length(rowIds) > 0L) &&
		!anyNA(rowIds) && all(is.finite(rowIds)) &&
		all(rowIds == floor(rowIds))
	if (valid && requireUnique) {
		valid <- !anyDuplicated(rowIds)
	}
	if (!valid) {
		rlang::abort(
			stringr::str_c(
				argumentName,
				" must be nonempty finite, unique whole-number numeric values."
			)
		)
	}
	invisible(rowIds)
}

validateCovariateRefIds <- function(covariateIds) {
	valid <- is.numeric(covariateIds) &&
		is.null(dim(covariateIds)) &&
		!inherits(x = covariateIds, what = "integer64") && !anyNA(covariateIds) &&
		all(is.finite(covariateIds)) &&
		all(covariateIds == floor(covariateIds)) &&
		!anyDuplicated(covariateIds)
	if (!valid) {
		rlang::abort(
			stringr::str_c(
				"covariateRef$covariateId must contain unique finite ",
				"whole-number numeric values."
			)
		)
	}
	invisible(covariateIds)
}

validateBinaryValues <- function(values, argumentName) {
	valid <- (is.integer(values) || is.double(values)) &&
		is.null(dim(values)) && length(values) > 0L && !anyNA(values) &&
		all(is.finite(values)) && all(values == floor(values)) &&
		all(values %in% c(0, 1))
	if (!valid) {
		rlang::abort(
			stringr::str_c(argumentName, " must contain only 0 and 1.")
		)
	}
	invisible(values)
}

createFeatureSchema <- function(covariateRef) {
	covariateRefData <- collectTable(covariateRef)
	if (!is.data.frame(covariateRefData) ||
		!"covariateId" %in% names(covariateRefData)) {
		rlang::abort("covariateRef must contain a covariateId column.")
	}
	ids <- covariateRefData$covariateId
	validateCovariateRefIds(covariateIds = ids)
	ids <- sort(as.numeric(ids))
	structure(
		.Data = list(covariateIds = ids),
		class = "PlceFeatureSchema"
	)
}

validateFeatureSchema <- function(covariateRef, featureSchema) {
	if (!inherits(x = featureSchema, what = "PlceFeatureSchema") ||
		!is.list(featureSchema) || is.null(featureSchema$covariateIds)) {
		rlang::abort("featureSchema must inherit from PlceFeatureSchema.")
	}
	reference <- createFeatureSchema(covariateRef)$covariateIds
	expected <- sort(featureSchema$covariateIds)
	if (!identical(x = reference, y = expected)) {
		missingIds <- setdiff(x = expected, y = reference)
		unexpectedIds <- setdiff(x = reference, y = expected)
		rlang::abort(
			stringr::str_c(
				"Feature schema mismatch; missing IDs: ",
				stringr::str_c(missingIds, collapse = ", "),
				"; unexpected IDs: ",
				stringr::str_c(unexpectedIds, collapse = ", ")
			)
		)
	}
	invisible(TRUE)
}

validateProbabilities <- function(rowIds, mu0, mu1) {
	validateRowIds(rowIds = rowIds, argumentName = "rowIds")
	valid <- (is.integer(mu0) || is.double(mu0)) &&
		(is.integer(mu1) || is.double(mu1)) && is.null(dim(mu0)) &&
		is.null(dim(mu1)) && length(mu0) == length(rowIds) &&
		length(mu1) == length(rowIds) && !anyNA(mu0) && !anyNA(mu1) &&
		all(is.finite(mu0)) && all(is.finite(mu1)) &&
		all(mu0 >= 0 & mu0 <= 1) && all(mu1 >= 0 & mu1 <= 1)
	if (!valid) {
		rlang::abort("mu0 and mu1 must be finite numeric probabilities.")
	}
	invisible(TRUE)
}

validateFittedState <- function(isFitted) {
	if (!is.logical(isFitted) || length(isFitted) != 1L ||
		is.na(isFitted) || !identical(x = isFitted, y = TRUE)) {
		rlang::abort("Call fit() before predict().")
	}
	invisible(TRUE)
}

validatePlceData <- function(
	data,
	purpose = c("training", "prediction"),
	outcomeId = NULL,
	featureSchema = NULL
) {
	purpose <- match.arg(purpose)
	result <- tryCatch(
		expr = {
			if (!methods::is(object = data, class2 = "PlceData")) {
				rlang::abort("data must inherit from PlceData.")
			}
			population <- collectTable(data@population)
			outcomes <- collectTable(data@outcomes)
			covariates <- collectTable(data$covariates)
			checkPlceDataContract(
				population = data@population,
				outcomes = data@outcomes,
				covariateData = data,
				studySettings = data@studySettings,
				populationData = population,
				outcomesData = outcomes,
				covariatesData = covariates
			)
			if (purpose == "training") {
				selectedId <- validateOutcomeId(outcomeId = outcomeId)
				if (!selectedId %in% data@studySettings$outcomeIds ||
					!selectedId %in% outcomes$outcomeId) {
					rlang::abort("outcomeId must occur in study settings and outcomes.")
				}
				validateBinaryValues(
					values = population$treatment,
					argumentName = "population$treatment"
				)
				if (!all(c(0, 1) %in% population$treatment)) {
					rlang::abort("population$treatment must contain both treatment arms.")
				}
			}
			if (!is.null(featureSchema)) {
				validateFeatureSchema(
					covariateRef = data$covariateRef,
					featureSchema = featureSchema
				)
			}
			invisible(data)
		},
		error = function(error) {
			logPlceEvent(
				level = "error",
				event = "validation.failed",
				fields = list(stage = purpose)
			)
			stop(error = error)
		}
	)
	invisible(result)
}

logPlceEvent <- function(
	level = c("info", "warn", "error", "debug"),
	event,
	fields = list()
) {
	level <- match.arg(level)
	validEvent <- is.character(event) && length(event) == 1L &&
		!is.na(event) && stringr::str_detect(
			event,
			"^[a-z][a-z0-9_]*(\\.[a-z][a-z0-9_]*)*$"
		)
	validFields <- validateOperationalFields(fields = fields)
	if (!validEvent || !validFields) {
		rlang::abort("event and fields must be valid operational metadata.")
	}
	fields <- fields[order(names(fields))]
	fieldText <- if (length(fields) == 0L) {
		character()
	} else {
		purrr::map2_chr(
			.x = names(fields),
			.y = fields,
			.f = function(name, value) stringr::str_c(name, "=", value)
		)
	}
	message <- stringr::str_c(
		"PatientLevelCausalEffect event=", event,
		if (length(fieldText) > 0L) {
			stringr::str_c(" ", stringr::str_c(fieldText, collapse = " "))
		} else {
			""
		}
	)
	logger <- switch(
		level,
		info = ParallelLogger::logInfo,
		warn = ParallelLogger::logWarn,
		error = ParallelLogger::logError,
		debug = ParallelLogger::logDebug
	)
	tryCatch(
		expr = logger(message = message),
		error = function(error) {
			try(
				expr = warning(message = "PatientLevelCausalEffect logging failed."),
				silent = TRUE
			)
			invisible(NULL)
		}
	)
	invisible(NULL)
}

validateOperationalFields <- function(fields) {
	isTextScalar <- function(value) {
		is.character(value) &&
			is.null(dim(value)) &&
			length(value) == 1L &&
			!is.na(value) &&
			nzchar(value)
	}
	isIdentifierScalar <- function(value) {
		is.numeric(value) &&
			is.null(dim(value)) &&
			length(value) == 1L &&
			!inherits(x = value, what = "integer64") &&
			!is.na(value) &&
			is.finite(value) &&
			value == floor(value) &&
			value > 0
	}
	isCountScalar <- function(value) {
		is.numeric(value) &&
			is.null(dim(value)) &&
			length(value) == 1L &&
			!inherits(x = value, what = "integer64") &&
			!is.na(value) &&
			is.finite(value) &&
			value == floor(value) &&
			value >= 0
	}
	isElapsedScalar <- function(value) {
		is.numeric(value) &&
			is.null(dim(value)) &&
			length(value) == 1L &&
			!inherits(x = value, what = "integer64") &&
			!is.na(value) &&
			is.finite(value) &&
			value >= 0
	}
	validators <- list(
		learner_type = isTextScalar,
		outcome_id = isIdentifierScalar,
		stage = isTextScalar,
		row_count = isCountScalar,
		feature_count = isCountScalar,
		outcome_count = isCountScalar,
		clipped_tau0_count = isCountScalar,
		clipped_tau1_count = isCountScalar,
		elapsed_seconds = isElapsedScalar
	)
	valid <- is.list(fields) &&
		(length(fields) == 0L || !is.null(names(fields))) &&
		!anyNA(names(fields)) &&
		!anyDuplicated(names(fields)) &&
		all(names(fields) %in% names(validators))
	if (valid && length(fields) > 0L) {
		valid <- all(purrr::map_lgl(
			.x = names(fields),
			.f = function(name) rlang::exec(
				.fn = validators[[name]],
				value = fields[[name]]
			)
		))
	}
	if (!valid) {
		return(FALSE)
	}
	TRUE
}

withPlceEvent <- function(event, fields, code) {
	started <- stringr::str_c(event, ".started")
	completed <- stringr::str_c(event, ".completed")
	failed <- stringr::str_c(event, ".failed")
	logPlceEvent(level = "info", event = started, fields = fields)
	startTime <- proc.time()[["elapsed"]]
	tryCatch(
		expr = {
			value <- force(code)
			elapsed <- proc.time()[["elapsed"]] - startTime
			logPlceEvent(
				level = "info",
				event = completed,
				fields = c(fields, list(elapsed_seconds = elapsed))
			)
			value
		},
		error = function(error) {
			logPlceEvent(level = "error", event = failed, fields = fields)
			stop(error = error)
		}
	)
}
