validateOutcomeModelOutputDirectory <- function(outputDirectory) {
	if (!is.character(outputDirectory) || length(outputDirectory) != 1L ||
		is.na(outputDirectory) || !nzchar(outputDirectory)) {
		rlang::abort("outputDirectory must be one nonempty character path.")
	}
	if (file.exists(outputDirectory) && !dir.exists(outputDirectory)) {
		rlang::abort("outputDirectory must be a directory path.")
	}
	if (dir.exists(outputDirectory)) {
		if (length(list.files(path = outputDirectory, all.files = TRUE, no.. = TRUE)) > 0L) {
			rlang::abort("outputDirectory must be empty before fitting.")
		}
	} else if (!dir.create(path = outputDirectory, recursive = TRUE)) {
		rlang::abort("outputDirectory could not be created.")
	}
	invisible(outputDirectory)
}

validateOutcomeModelPopulationRowIds <- function(data, population, argumentName) {
	validateRowIds(rowIds = population$rowId, argumentName = paste0(argumentName, "$rowId"))
	if (any(!population$rowId %in% collectTable(data@population)$rowId)) {
		rlang::abort(paste0(argumentName, "$rowId must reference rows in data."))
	}
	invisible(population)
}

validateOutcomeModelPredictionPopulation <- function(data, population) {
	if (!is.data.frame(population) || !"rowId" %in% names(population)) {
		rlang::abort("population must be a data.frame containing rowId.")
	}
	validateOutcomeModelPopulationRowIds(
		data = data, population = population, argumentName = "population"
	)
	invisible(population)
}

validateContinuousModelResponse <- function(response, population) {
	if (!is.data.frame(response) || !identical(names(response), c("rowId", "value"))) {
		rlang::abort("response must be a data.frame with exactly rowId and value columns.")
	}
	validateRowIds(rowIds = response$rowId, argumentName = "response$rowId")
	positions <- match(x = population$rowId, table = response$rowId)
	if (anyNA(positions) || nrow(response) != nrow(population)) {
		rlang::abort("response$rowId must match population$rowId exactly.")
	}
	if (!is.numeric(response$value) || !is.null(attributes(response$value)) ||
		anyNA(response$value) || !all(is.finite(response$value))) {
		rlang::abort("response$value must contain finite numeric values.")
	}
	response$value[positions]
}

validateOutcomeModelPredictions <- function(predictions, rowIds, outcomeType) {
	if (!is.numeric(predictions) || !is.null(dim(predictions)) ||
		length(predictions) != length(rowIds) || anyNA(predictions) ||
		!all(is.finite(predictions))) {
		rlang::abort("Outcome model predictions must contain one finite numeric value per row.")
	}
	if (identical(outcomeType, "binary") && any(predictions < 0 | predictions > 1)) {
		rlang::abort("Binary outcome model predictions must be probabilities in [0, 1].")
	}
	invisible(predictions)
}

logOutcomeModelEvent <- function(level, event, fields) {
	try(expr = logCateEvent(level = level, event = event, fields = fields), silent = TRUE)
	invisible(NULL)
}
