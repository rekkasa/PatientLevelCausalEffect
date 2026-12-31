testthat::test_that(
	desc = "low-level ID and binary validators enforce numeric domains",
	code = {
		testthat::expect_invisible(
			PatientLevelCausalEffect:::validateRowIds(
				rowIds = c(2, 1),
				argumentName = "rowIds"
			)
		)
		testthat::expect_invisible(
			PatientLevelCausalEffect:::validateBinaryValues(
				values = c(0L, 1L),
				argumentName = "labels"
			)
		)
		invalidIds <- list(c(), c(1, NA), c(1, Inf), c(1, 1.5), c(1, 1))
		purrr::walk(
			.x = invalidIds,
			.f = function(value) {
				testthat::expect_error(
					object = PatientLevelCausalEffect:::validateRowIds(
						rowIds = value,
						argumentName = "rowIds"
					),
					regexp = "rowIds"
				)
			}
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateRowIds(
				rowIds = bit64::as.integer64(c(1, 2)),
				argumentName = "rowIds"
			),
			regexp = "rowIds"
		)
		invalidLabels <- list(c(), c(0, NA), c(0, Inf), c(0, 0.5), c(0, 2))
		purrr::walk(
			.x = invalidLabels,
			.f = function(value) {
				testthat::expect_error(
					object = PatientLevelCausalEffect:::validateBinaryValues(
						values = value,
						argumentName = "labels"
					),
					regexp = "labels"
				)
			}
		)
	}
)

testthat::test_that(
	desc = "feature schemas sort IDs and require exact compatibility",
	code = {
		reference <- tibble::tibble(covariateId = c(20, 10))
		schema <- PatientLevelCausalEffect:::createFeatureSchema(covariateRef = reference)
		testthat::expect_identical(
			object = schema$covariateIds,
			expected = c(10, 20)
		)
		testthat::expect_s3_class(object = schema, class = "PlceFeatureSchema")
		testthat::expect_invisible(
			PatientLevelCausalEffect:::validateFeatureSchema(
				covariateRef = reference,
				featureSchema = schema
			)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::createFeatureSchema(
				covariateRef = tibble::tibble(covariateId = c(1, 1))
			),
			regexp = "covariateId"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateFeatureSchema(
				covariateRef = tibble::tibble(covariateId = 10),
				featureSchema = schema
			),
			regexp = "missing"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateFeatureSchema(
				covariateRef = tibble::tibble(covariateId = c(10, 20, 30)),
				featureSchema = schema
			),
			regexp = "unexpected"
		)
	}
)

testthat::test_that(
	desc = "probability and fitted-state validators preserve strict boundaries",
	code = {
		testthat::expect_invisible(
			PatientLevelCausalEffect:::validateProbabilities(
				rowIds = c(2, 1),
				mu0 = c(0, 1),
				mu1 = c(1, 0)
			)
		)
		invalidProbabilities <- list(
			c(-0.1, 0),
			c(0, 1.1),
			c(0, NA),
			c(0, Inf)
		)
		purrr::walk(
			.x = invalidProbabilities,
			.f = function(value) {
				testthat::expect_error(
					object = PatientLevelCausalEffect:::validateProbabilities(
						rowIds = c(1, 2),
						mu0 = value,
						mu1 = c(0, 1)
					),
					regexp = "mu0"
				)
			}
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validateProbabilities(
				rowIds = c(1, 2),
				mu0 = c(0, 1),
				mu1 = 0
			),
			regexp = "probabilities"
		)
		invalidStates <- list(FALSE, NA, c(TRUE, TRUE), 1)
		purrr::walk(
			.x = invalidStates,
			.f = function(value) {
				testthat::expect_error(
					object = PatientLevelCausalEffect:::validateFittedState(isFitted = value),
					regexp = "Call fit\\(\\) before predict\\(\\)"
				)
			}
		)
		testthat::expect_invisible(
			PatientLevelCausalEffect:::validateFittedState(isFitted = TRUE)
		)
	}
)

testthat::test_that(
	desc = "PlceData validation is non-owning and enforces training outcome",
	code = {
		covariateData <- makeCovariateData()
		covariateData[["covariateRef"]] <- tibble::tibble(
			covariateId = c(101, 102)
		)
		plceData <- PatientLevelCausalEffect:::newPlceData(
			covariateData = covariateData,
			population = makePopulation(),
			outcomes = makeOutcomes(),
			studySettings = makeStudySettings()
		)
		withr::defer(expr = Andromeda::close(plceData))
		testthat::expect_invisible(
			PatientLevelCausalEffect:::validatePlceData(
				data = plceData,
				purpose = "training",
				outcomeId = 30L
			)
		)
		testthat::expect_true(object = Andromeda::isAndromeda(plceData))
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validatePlceData(
				data = plceData,
				purpose = "training",
				outcomeId = 40L
			),
			regexp = "outcome"
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::validatePlceData(
				data = list(),
				purpose = "prediction"
			),
			regexp = "PlceData"
		)
	}
)

testthat::test_that(
	desc = "event logging formats extraction counts deterministically",
	code = {
		messages <- character()
		testthat::local_mocked_bindings(
			logInfo = function(message) {
				messages <<- c(messages, message)
			},
			.package = "ParallelLogger"
		)
		testthat::expect_invisible(
			PatientLevelCausalEffect:::logPlceEvent(
				level = "info",
				event = "extraction.started",
				fields = list(
					stage = "database",
					outcome_count = 2L
				)
			)
		)
		testthat::expect_identical(
			object = messages,
			expected = stringr::str_c(
				"PatientLevelCausalEffect event=extraction.started outcome_count=2 ",
				"stage=database"
			)
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::logPlceEvent(
				level = "info",
				event = "invalid event",
				fields = list(outcome_id = 30)
			),
			regexp = "event"
		)
	}
)

testthat::test_that(
	desc = "event logging rejects unsafe outcome count metadata before dispatch",
	code = {
		messages <- character()
		invalidCounts <- list(
			NA_real_,
			-1,
			1.5,
			Inf,
			c(0, 1)
		)
		testthat::local_mocked_bindings(
			logInfo = function(message) {
				messages <<- c(messages, message)
			},
			.package = "ParallelLogger"
		)
		purrr::walk(
			.x = invalidCounts,
			.f = function(outcomeCount) {
				testthat::expect_error(
					object = PatientLevelCausalEffect:::logPlceEvent(
						level = "info",
						event = "extraction.started",
						fields = list(outcome_count = outcomeCount)
					),
					regexp = "event and fields must be valid operational metadata\\."
				)
			}
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::logPlceEvent(
				level = "info",
				event = "extraction.started",
				fields = list(connection_details = "secret")
			),
			regexp = "event and fields must be valid operational metadata\\."
		)
		testthat::expect_identical(
			object = messages,
			expected = character()
		)
	}
)

testthat::test_that(
	desc = "event wrapper preserves values and original errors",
	code = {
		events <- character()
		testthat::local_mocked_bindings(
			logPlceEvent = function(level, event, fields) {
				events <<- c(events, event)
			},
			.package = "PatientLevelCausalEffect"
		)
		testthat::expect_identical(
			object = PatientLevelCausalEffect:::withPlceEvent(
				event = "fit",
				fields = list(),
				code = 42
			),
			expected = 42
		)
		testthat::expect_identical(
			object = events,
			expected = c("fit.started", "fit.completed")
		)
		testthat::expect_error(
			object = PatientLevelCausalEffect:::withPlceEvent(
				event = "fit",
				fields = list(),
				code = rlang::abort("original failure", class = "test_error")
			),
			class = "test_error"
		)
		testthat::expect_identical(
			object = events[3],
			expected = "fit.started"
		)
		testthat::expect_identical(
			object = events[4],
			expected = "fit.failed"
		)
	}
)

testthat::test_that(
	desc = "event logging dispatches warn events and validates clipped meta counts",
	code = {
		messages <- character()
		testthat::local_mocked_bindings(
			logWarn = function(message) {
				messages <<- c(messages, message)
			},
			.package = "ParallelLogger"
		)
		testthat::expect_invisible(
			PatientLevelCausalEffect:::logPlceEvent(
				level = "warn",
				event = "x_learner.predict.meta_clipped",
				fields = list(
					learner_type = "X",
					clipped_tau0_count = 3L,
					clipped_tau1_count = 0L
				)
			)
		)
		testthat::expect_identical(
			object = messages,
			expected = stringr::str_c(
				"PatientLevelCausalEffect event=x_learner.predict.meta_clipped ",
				"clipped_tau0_count=3 clipped_tau1_count=0 learner_type=X"
			)
		)
		messages <- character()
		invalidCounts <- list(
			NA_real_,
			NaN,
			-1,
			1.5,
			Inf,
			c(0, 1),
			"1",
			bit64::as.integer64(1)
		)
		purrr::walk(
			.x = c("clipped_tau0_count", "clipped_tau1_count"),
			.f = function(fieldName) {
				purrr::walk(
					.x = invalidCounts,
					.f = function(invalidCount) {
						fields <- stats::setNames(
							object = list(invalidCount),
							nm = fieldName
						)
						testthat::expect_error(
							object = PatientLevelCausalEffect:::logPlceEvent(
								level = "warn",
								event = "x_learner.predict.meta_clipped",
								fields = fields
							),
							regexp = "event and fields must be valid operational metadata\\."
						)
					}
				)
			}
		)
		testthat::expect_identical(
			object = messages,
			expected = character()
		)
	}
)
