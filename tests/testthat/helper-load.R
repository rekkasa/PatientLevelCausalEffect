makeStudySettings <- function() {
	createCateStudySettings(
		targetId = 10,
		comparatorId = 20,
		outcomeIds = c(30, 40)
	)
}

makePopulation <- function() {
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

makeOutcomes <- function() {
	tibble::tibble(
		rowId = 1,
		outcomeId = 30,
		outcomeDate = as.Date("2020-01-05"),
		daysToEvent = 4L
	)
}

makeCovariateData <- function() {
	covariateData <- FeatureExtraction::createEmptyCovariateData(
		cohortIds = 1,
		aggregated = FALSE,
		temporal = FALSE
	)
	covariateData[["covariates"]] <- tibble::tibble(
		rowId = c(1, 2),
		covariateId = c(101, 102),
		covariateValue = c(1, 2)
	)
	covariateData
}

makeCovariateSettings <- function() {
	FeatureExtraction::createDefaultCovariateSettings()
}
