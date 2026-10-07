make_study_settings <- function() {
  createCateStudySettings(
    targetId = 10,
    comparatorId = 20,
    outcomeIds = c(30, 40)
  )
}

make_population <- function() {
  tibble::tibble(
    rowId = c(1, 2),
    subjectId = c(101, 102),
    treatment = c(1L, 0L),
    cohortDefinitionId = c(10, 20),
    indexDate = as.Date(c("2020-01-01", "2020-02-01")),
    cohortEndDate = as.Date(c("2020-01-20", "2020-02-20")),
    observationPeriodStartDate = as.Date(c("2019-01-01", "2019-01-01")),
    observationPeriodEndDate = as.Date(c("2020-01-31", "2020-02-28")),
    followUpEndDate = as.Date(c("2020-01-20", "2020-02-20"))
  )
}

make_outcomes <- function() {
  tibble::tibble(
    rowId = 1,
    outcomeId = 30,
    outcomeDate = as.Date("2020-01-05"),
    daysToEvent = 4L
  )
}

make_covariate_data <- function() {
  covariate_data <- FeatureExtraction::createEmptyCovariateData(
    cohortIds = 1,
    aggregated = FALSE,
    temporal = FALSE
  )
  covariate_data[["covariates"]] <- tibble::tibble(
    rowId = c(1, 2),
    covariateId = c(101, 102),
    covariateValue = c(1, 2)
  )
  covariate_data
}

make_covariate_settings <- function() {
  FeatureExtraction::createDefaultCovariateSettings()
}
