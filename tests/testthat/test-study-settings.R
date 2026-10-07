testthat::test_that("study settings match the documented defaults", {
  settings <- createCateStudySettings(
    targetId = 10L,
    comparatorId = 20L,
    outcomeIds = c(30L, 40L)
  )
  expected <- structure(
    list(
      targetId = 10L,
      comparatorId = 20L,
      outcomeIds = c(30L, 40L),
      riskWindowStart = 1L,
      riskWindowEnd = 365L,
      washoutPeriod = 0L,
      firstExposureOnly = TRUE,
      includeAllOutcomes = TRUE,
      requireTimeAtRisk = TRUE,
      minTimeAtRisk = 1L,
      removeSubjectsWithPriorOutcome = TRUE,
      priorOutcomeLookback = 99999L
    ),
    class = "CateStudySettings"
  )
  testthat::expect_identical(
    object = settings,
    expected = expected
  )
})

testthat::test_that("study settings normalize whole numeric values", {
  settings <- createCateStudySettings(
    targetId = 10,
    comparatorId = 20,
    outcomeIds = c(30, 40),
    riskWindowStart = 2,
    riskWindowEnd = 4,
    washoutPeriod = 3,
    firstExposureOnly = FALSE,
    includeAllOutcomes = FALSE,
    requireTimeAtRisk = FALSE,
    minTimeAtRisk = 0,
    removeSubjectsWithPriorOutcome = FALSE,
    priorOutcomeLookback = 0
  )
  testthat::expect_true(
    object = all(vapply(settings[1:6], is.integer, logical(1)))
  )
  testthat::expect_identical(
    object = settings$riskWindowStart,
    expected = 2L
  )
  testthat::expect_false(object = settings$firstExposureOnly)
})

testthat::test_that("study settings retain valid custom fields in signature order", {
  settings <- createCateStudySettings(
    targetId = 1L,
    comparatorId = 2L,
    outcomeIds = 3L,
    riskWindowStart = 0L,
    riskWindowEnd = 10L,
    washoutPeriod = 4L,
    firstExposureOnly = FALSE,
    includeAllOutcomes = FALSE,
    requireTimeAtRisk = FALSE,
    minTimeAtRisk = 0L,
    removeSubjectsWithPriorOutcome = FALSE,
    priorOutcomeLookback = 0L
  )
  testthat::expect_identical(
    object = names(settings),
    expected = c(
      "targetId", "comparatorId", "outcomeIds", "riskWindowStart",
      "riskWindowEnd", "washoutPeriod", "firstExposureOnly",
      "includeAllOutcomes", "requireTimeAtRisk", "minTimeAtRisk",
      "removeSubjectsWithPriorOutcome", "priorOutcomeLookback"
    )
  )
  testthat::expect_identical(
    object = settings$outcomeIds,
    expected = 3L
  )
})

testthat::test_that("study settings reject invalid IDs and durations", {
  invalid_values <- list(NA_integer_, Inf, 1.5, 0L, integer())
  purrr::walk(
    .x = invalid_values,
    .f = function(value) {
      testthat::expect_error(
        object = createCateStudySettings(
          targetId = value,
          comparatorId = 2L,
          outcomeIds = 3L
        ),
        regexp = "targetId"
      )
    }
  )
  testthat::expect_error(
    object = createCateStudySettings(
      targetId = 1L,
      comparatorId = 2L,
      outcomeIds = c(3L, 3L)
    ),
    regexp = "unique"
  )
  testthat::expect_error(
    object = createCateStudySettings(
      targetId = 1L,
      comparatorId = 2L,
      outcomeIds = integer()
    ),
    regexp = "outcomeIds"
  )
  testthat::expect_error(
    object = createCateStudySettings(
      targetId = 1L,
      comparatorId = 2L,
      outcomeIds = 3L,
      riskWindowStart = 2L,
      riskWindowEnd = 1L
    ),
    regexp = "riskWindowEnd"
  )
  testthat::expect_error(
    object = createCateStudySettings(
      targetId = 1L,
      comparatorId = 2L,
      outcomeIds = 3L,
      washoutPeriod = -1L
    ),
    regexp = "washoutPeriod"
  )
  testthat::expect_error(
    object = createCateStudySettings(
      targetId = 1L,
      comparatorId = 2L,
      outcomeIds = 3L,
      riskWindowStart = -1L
    ),
    regexp = "riskWindowStart"
  )
  testthat::expect_error(
    object = createCateStudySettings(
      targetId = 1L,
      comparatorId = 2L,
      outcomeIds = 3L,
      minTimeAtRisk = -1L
    ),
    regexp = "minTimeAtRisk"
  )
  testthat::expect_error(
    object = createCateStudySettings(
      targetId = 1L,
      comparatorId = 2L,
      outcomeIds = 3L,
      priorOutcomeLookback = -1L
    ),
    regexp = "priorOutcomeLookback"
  )
})

testthat::test_that("study settings reject equal treatment IDs and bad flags", {
  testthat::expect_error(
    object = createCateStudySettings(
      targetId = 10L,
      comparatorId = 10L,
      outcomeIds = 30L
    ),
    regexp = "targetId and comparatorId must differ."
  )
  purrr::walk(
    .x = list(NA, c(TRUE, FALSE), 1L),
    .f = function(value) {
      testthat::expect_error(
        object = createCateStudySettings(
          targetId = 1L,
          comparatorId = 2L,
          outcomeIds = 3L,
          firstExposureOnly = value
        ),
        regexp = "firstExposureOnly"
      )
    }
  )
})
