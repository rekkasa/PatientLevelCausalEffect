assert_integerish <- function(
  name,
  value,
  length = NULL,
  minimum = NULL
) {
  valid <- is.numeric(value) && is.null(dim(value)) &&
    base::length(value) > 0L &&
    !anyNA(value) && all(is.finite(value)) &&
    all(value == floor(value))
  if (!is.null(length)) {
    valid <- valid && base::length(value) == length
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

assert_flag <- function(name, value) {
  if (!is.logical(value) || !is.null(dim(value)) ||
      length(value) != 1L || is.na(value)) {
    rlang::abort(stringr::str_c(name, " must be a scalar logical."))
  }
  value
}

#' Create CATE study extraction settings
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
#' @returns A classed `CateStudySettings` list.
#' @examples
#' settings <- createCateStudySettings(
#'   targetId = 10L,
#'   comparatorId = 20L,
#'   outcomeIds = c(30L, 40L)
#' )
#' stopifnot(inherits(settings, "CateStudySettings"))
#' @export
createCateStudySettings <- function(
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
  target_id <- assert_integerish(
    name = "targetId",
    value = targetId,
    length = 1L,
    minimum = 1L
  )
  comparator_id <- assert_integerish(
    name = "comparatorId",
    value = comparatorId,
    length = 1L,
    minimum = 1L
  )
  outcome_ids <- assert_integerish(
    name = "outcomeIds",
    value = outcomeIds,
    minimum = 1L
  )
  if (target_id == comparator_id) {
    rlang::abort("targetId and comparatorId must differ.")
  }
  if (anyDuplicated(outcome_ids)) {
    rlang::abort("outcomeIds must contain unique IDs.")
  }
  risk_window_start <- assert_integerish(
    name = "riskWindowStart",
    value = riskWindowStart,
    length = 1L,
    minimum = 0L
  )
  risk_window_end <- assert_integerish(
    name = "riskWindowEnd",
    value = riskWindowEnd,
    length = 1L
  )
  washout_period <- assert_integerish(
    name = "washoutPeriod",
    value = washoutPeriod,
    length = 1L,
    minimum = 0L
  )
  min_time_at_risk <- assert_integerish(
    name = "minTimeAtRisk",
    value = minTimeAtRisk,
    length = 1L,
    minimum = 0L
  )
  prior_outcome_lookback <- assert_integerish(
    name = "priorOutcomeLookback",
    value = priorOutcomeLookback,
    length = 1L,
    minimum = 0L
  )
  if (risk_window_end < risk_window_start) {
    rlang::abort("riskWindowEnd must not precede riskWindowStart.")
  }
  settings <- list(
    targetId = target_id,
    comparatorId = comparator_id,
    outcomeIds = outcome_ids,
    riskWindowStart = risk_window_start,
    riskWindowEnd = risk_window_end,
    washoutPeriod = washout_period,
    firstExposureOnly = assert_flag("firstExposureOnly", firstExposureOnly),
    includeAllOutcomes = assert_flag("includeAllOutcomes", includeAllOutcomes),
    requireTimeAtRisk = assert_flag("requireTimeAtRisk", requireTimeAtRisk),
    minTimeAtRisk = min_time_at_risk,
    removeSubjectsWithPriorOutcome = assert_flag(
      "removeSubjectsWithPriorOutcome",
      removeSubjectsWithPriorOutcome
    ),
    priorOutcomeLookback = prior_outcome_lookback
  )
  class(settings) <- "CateStudySettings"
  settings
}
