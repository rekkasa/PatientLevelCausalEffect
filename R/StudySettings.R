assertIntegerish <- function(
	name,
	value,
	requiredLength = NULL,
	minimum = NULL
) {
	valid <- is.numeric(value) && is.null(dim(value)) &&
		length(value) > 0L &&
		!anyNA(value) && all(is.finite(value)) &&
		all(value == floor(value))
	if (!is.null(requiredLength)) {
		valid <- valid && length(value) == requiredLength
	}
	if (!is.null(minimum) && valid) {
		valid <- valid && all(value >= minimum)
	}
	if (!valid) {
		rlang::abort(
			stringr::str_c(name, " must be a valid integer vector.")
		)
	}
	as.integer(value)
}

assertFlag <- function(name, value) {
	if (!is.logical(value) || !is.null(dim(value)) ||
		length(value) != 1L || is.na(value)) {
		rlang::abort(stringr::str_c(name, " must be a scalar logical."))
	}
	value
}

#' Create PLCE study extraction settings
#'
#' @param targetId Positive cohort definition ID encoded as treatment 1.
#' @param comparatorId Positive cohort definition ID encoded as treatment 0.
#' @param outcomeIds Nonempty, unique positive outcome cohort IDs.
#' @param riskWindowStart First eligible outcome day.
#' @param riskWindowEnd Last eligible outcome day.
#' @param washoutPeriod Days without either treatment before an episode.
#' @param firstExposureOnly Keep only each subject's earliest episode.
#' @param includeAllOutcomes Keep all eligible outcome episodes.
#' @param requireTimeAtRisk Require observation through the risk-window start.
#' @param minTimeAtRisk Minimum observed follow-up days.
#' @param removeSubjectsWithPriorOutcome Exclude prior selected outcomes.
#' @param priorOutcomeLookback Maximum days searched before index.
#' @details IDs and day counts are normalized to integer values. Missing,
#'   non-finite, fractional, duplicate, or out-of-range values are rejected.
#'   Treatment IDs must differ, and behavioral options must be scalar logicals.
#' @returns A classed `PlceStudySettings` list.
#' @examples
#' settings <- createPlceStudySettings(
#'   targetId = 10L,
#'   comparatorId = 20L,
#'   outcomeIds = c(30L, 40L)
#' )
#' stopifnot(inherits(x = settings, what = "PlceStudySettings"))
#' @export
createPlceStudySettings <- function(
	targetId,
	comparatorId,
	outcomeIds,
	riskWindowStart = 1L,
	riskWindowEnd = 365L,
	washoutPeriod = 0L,
	firstExposureOnly = TRUE,
	includeAllOutcomes = TRUE,
	requireTimeAtRisk = TRUE,
	minTimeAtRisk = 1L,
	removeSubjectsWithPriorOutcome = TRUE,
	priorOutcomeLookback = 99999L
) {
	targetId <- assertIntegerish(
		name = "targetId",
		value = targetId,
		requiredLength = 1L,
		minimum = 1L
	)
	comparatorId <- assertIntegerish(
		name = "comparatorId",
		value = comparatorId,
		requiredLength = 1L,
		minimum = 1L
	)
	outcomeIds <- assertIntegerish(
		name = "outcomeIds",
		value = outcomeIds,
		minimum = 1L
	)
	if (targetId == comparatorId) {
		rlang::abort("targetId and comparatorId must differ.")
	}
	if (anyDuplicated(outcomeIds)) {
		rlang::abort("outcomeIds must contain unique IDs.")
	}
	riskWindowStart <- assertIntegerish(
		name = "riskWindowStart",
		value = riskWindowStart,
		requiredLength = 1L,
		minimum = 0L
	)
	riskWindowEnd <- assertIntegerish(
		name = "riskWindowEnd",
		value = riskWindowEnd,
		requiredLength = 1L
	)
	washoutPeriod <- assertIntegerish(
		name = "washoutPeriod",
		value = washoutPeriod,
		requiredLength = 1L,
		minimum = 0L
	)
	minTimeAtRisk <- assertIntegerish(
		name = "minTimeAtRisk",
		value = minTimeAtRisk,
		requiredLength = 1L,
		minimum = 0L
	)
	priorOutcomeLookback <- assertIntegerish(
		name = "priorOutcomeLookback",
		value = priorOutcomeLookback,
		requiredLength = 1L,
		minimum = 0L
	)
	if (riskWindowEnd < riskWindowStart) {
		rlang::abort("riskWindowEnd must not precede riskWindowStart.")
	}
	settings <- list(
		targetId = targetId,
		comparatorId = comparatorId,
		outcomeIds = outcomeIds,
		riskWindowStart = riskWindowStart,
		riskWindowEnd = riskWindowEnd,
		washoutPeriod = washoutPeriod,
		firstExposureOnly = assertFlag(
			name = "firstExposureOnly",
			value = firstExposureOnly
		),
		includeAllOutcomes = assertFlag(
			name = "includeAllOutcomes",
			value = includeAllOutcomes
		),
		requireTimeAtRisk = assertFlag(
			name = "requireTimeAtRisk",
			value = requireTimeAtRisk
		),
		minTimeAtRisk = minTimeAtRisk,
		removeSubjectsWithPriorOutcome = assertFlag(
			name = "removeSubjectsWithPriorOutcome",
			value = removeSubjectsWithPriorOutcome
		),
		priorOutcomeLookback = priorOutcomeLookback
	)
	class(settings) <- "PlceStudySettings"
	settings
}
