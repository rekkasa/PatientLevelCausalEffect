validateTrainingDateColumns <- function(population) {
	dateColumns <- c("indexDate", "followUpEndDate")
	for (columnName in dateColumns) {
		values <- population[[columnName]]
		valid <- inherits(x = values, what = "Date") &&
			length(values) == nrow(population) && !anyNA(values)
		if (!valid) {
			rlang::abort(
				stringr::str_c(
					"population$",
					columnName,
					" must contain nonmissing Date values."
				)
			)
		}
	}
	if (any(population$followUpEndDate < population$indexDate)) {
		rlang::abort(
			"population$followUpEndDate must not precede population$indexDate."
		)
	}
	invisible(population)
}

coerceTrainingDays <- function(values, argumentName, allowMissing = FALSE) {
	valid <- is.numeric(values) &&
		is.null(dim(values)) &&
		(length(values) > 0L) &&
		(all(is.finite(values[!is.na(values)]))) &&
		all(values[!is.na(values)] == floor(values[!is.na(values)])) &&
		all(abs(values[!is.na(values)]) <= .Machine$integer.max)
	if (!allowMissing) {
		valid <- valid && !anyNA(values)
	}
	if (!valid) {
		rlang::abort(
			stringr::str_c(
				argumentName,
				" must contain whole-number day values."
			)
		)
	}
	as.integer(values)
}

validateTrainingPopulation <- function(
	trainingPopulation,
	requireBothTreatmentArms = TRUE
) {
	if (!is.logical(requireBothTreatmentArms) ||
		length(requireBothTreatmentArms) != 1L ||
		is.na(requireBothTreatmentArms)) {
		rlang::abort("requireBothTreatmentArms must be a scalar logical.")
	}
	if (!is.data.frame(trainingPopulation)) {
		rlang::abort("trainingPopulation must be a data.frame.")
	}
	requiredColumns <- c(
		"rowId",
		"treatment",
		"outcomeCount",
		"timeAtRisk",
		"daysToEvent",
		"survivalTime"
	)
	missingColumns <- setdiff(x = requiredColumns, y = names(trainingPopulation))
	if (length(missingColumns) > 0L) {
		rlang::abort(
			stringr::str_c(
				"trainingPopulation must contain columns: ",
				stringr::str_c(missingColumns, collapse = ", ")
			)
		)
	}
	if (nrow(trainingPopulation) == 0L) {
		rlang::abort("No eligible training rows remain.")
	}
	validateRowIds(
		rowIds = trainingPopulation$rowId,
		argumentName = "trainingPopulation$rowId"
	)
	validateBinaryValues(
		values = trainingPopulation$treatment,
		argumentName = "trainingPopulation$treatment"
	)
	if (requireBothTreatmentArms &&
		!all(c(0, 1) %in% trainingPopulation$treatment)) {
		rlang::abort(
			"trainingPopulation$treatment must contain both treatment arms."
		)
	}
	validateBinaryValues(
		values = trainingPopulation$outcomeCount,
		argumentName = "trainingPopulation$outcomeCount"
	)
	if (!all(c(0, 1) %in% trainingPopulation$outcomeCount)) {
		rlang::abort(
			"trainingPopulation$outcomeCount must contain both outcome classes."
		)
	}
	coerceTrainingDays(
		values = trainingPopulation$timeAtRisk,
		argumentName = "trainingPopulation$timeAtRisk"
	)
	coerceTrainingDays(
		values = trainingPopulation$survivalTime,
		argumentName = "trainingPopulation$survivalTime"
	)
	coerceTrainingDays(
		values = trainingPopulation$daysToEvent,
		argumentName = "trainingPopulation$daysToEvent",
		allowMissing = TRUE
	)
	if (any(trainingPopulation$timeAtRisk < 1L) ||
		any(trainingPopulation$survivalTime < 1L)) {
		rlang::abort(
			"trainingPopulation time-at-risk values must be positive."
		)
	}
	eventRows <- trainingPopulation$outcomeCount == 1
	if (anyNA(trainingPopulation$daysToEvent[eventRows]) ||
		any(!is.na(trainingPopulation$daysToEvent[!eventRows]))) {
		rlang::abort(
			"trainingPopulation outcome labels and event times are inconsistent."
		)
	}
	if (any(
		trainingPopulation$survivalTime[eventRows] >
			trainingPopulation$timeAtRisk[eventRows]
	)) {
		rlang::abort(
			"trainingPopulation event survival times exceed time at risk."
		)
	}
	invisible(trainingPopulation)
}

validateTreatmentArmOutcomes <- function(trainingPopulation) {
	validateTrainingPopulation(trainingPopulation = trainingPopulation)
	for (treatment in c(0L, 1L)) {
		labels <- trainingPopulation$outcomeCount[
			trainingPopulation$treatment == treatment
		]
		if (!all(c(0, 1) %in% labels)) {
			rlang::abort(
				"Each treatment arm in trainingPopulation must contain both outcome classes."
			)
		}
	}
	invisible(trainingPopulation)
}

selectFirstTrainingEvents <- function(
	population,
	selectedOutcomes,
	tarStart,
	tarEnd
) {
	firstEventDays <- rep(NA_integer_, nrow(population))
	if (nrow(selectedOutcomes) == 0L) {
		return(firstEventDays)
	}
	populationPosition <- match(
		x = selectedOutcomes$rowId,
		table = population$rowId
	)
	inRiskWindow <- selectedOutcomes$daysToEvent >= tarStart &
		selectedOutcomes$daysToEvent <= tarEnd[populationPosition]
	eventRows <- which(inRiskWindow)
	if (length(eventRows) == 0L) {
		return(firstEventDays)
	}
	eventRows <- eventRows[
		order(
			populationPosition[eventRows],
			selectedOutcomes$daysToEvent[eventRows],
			method = "radix"
		)
	]
	eventRows <- eventRows[
		!duplicated(selectedOutcomes$rowId[eventRows])
	]
	rowPositions <- populationPosition[eventRows]
	firstEventDays[rowPositions] <- selectedOutcomes$daysToEvent[eventRows]
	firstEventDays
}

#' Derive a PLP-compatible training population for one configured outcome
#'
#' @param data A validated `CateData` object.
#' @param outcomeId The configured outcome cohort identifier.
#' @returns A data frame containing one row per eligible treatment episode with
#'   `rowId`, `treatment`, `outcomeCount`, `timeAtRisk`, `daysToEvent`, and
#'   `survivalTime` columns.
#' @description
#' Applies the outcome-specific risk-window, prior-outcome, follow-up, and
#' time-at-risk rules without modifying the caller-owned `CateData` object.
deriveTrainingPopulation <- function(data, outcomeId) {
	validateCateData(
		data = data,
		purpose = "training",
		outcomeId = outcomeId
	)
	population <- collectTable(data@population)
	outcomes <- collectTable(data@outcomes)
	settings <- data@studySettings
	validateTrainingDateColumns(population = population)
	selectedOutcomes <- outcomes[
		outcomes$outcomeId == outcomeId,
		c("rowId", "daysToEvent"),
		drop = FALSE
	]
	selectedOutcomes$daysToEvent <- coerceTrainingDays(
		values = selectedOutcomes$daysToEvent,
		argumentName = "outcomes$daysToEvent"
	)
	tarStart <- settings$riskWindowStart
	followUpDays <- as.integer(
		population$followUpEndDate - population$indexDate
	)
	tarEnd <- pmin(settings$riskWindowEnd, followUpDays)
	priorOutcomeRows <- selectedOutcomes$rowId[
		selectedOutcomes$daysToEvent < tarStart &
			selectedOutcomes$daysToEvent > -settings$priorOutcomeLookback
	]
	priorOutcomeRows <- unique(priorOutcomeRows)
	firstEventDays <- selectFirstTrainingEvents(
		population = population,
		selectedOutcomes = selectedOutcomes,
		tarStart = tarStart,
		tarEnd = tarEnd
	)
	outcomeCount <- as.integer(!is.na(firstEventDays))
	if (settings$requireTimeAtRisk) {
		sufficientTimeAtRisk <- tarEnd >= tarStart + settings$minTimeAtRisk
		eligible <- if (settings$includeAllOutcomes) {
			outcomeCount == 1L | sufficientTimeAtRisk
		} else {
			sufficientTimeAtRisk
		}
	} else {
		eligible <- tarEnd >= tarStart
	}
	if (settings$removeSubjectsWithPriorOutcome &&
		length(priorOutcomeRows) > 0L) {
		eligible <- eligible & !(population$rowId %in% priorOutcomeRows)
	}
	trainingPopulation <- data.frame(
		rowId = population$rowId[eligible],
		treatment = as.integer(population$treatment[eligible]),
		outcomeCount = outcomeCount[eligible],
		timeAtRisk = as.integer(
			tarEnd[eligible] - tarStart + 1L
		),
		daysToEvent = firstEventDays[eligible],
		survivalTime = as.integer(ifelse(
			outcomeCount[eligible] == 1L,
			firstEventDays[eligible] - tarStart + 1L,
			tarEnd[eligible] - tarStart + 1L
		)),
		stringsAsFactors = FALSE
	)
	validateTrainingPopulation(
		trainingPopulation = trainingPopulation
	)
	trainingPopulation
}
