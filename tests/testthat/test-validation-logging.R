testthat::test_that(
  desc = "low-level ID and binary validators enforce numeric domains",
  code = {
    testthat::expect_invisible(
      OmopCate:::validate_row_ids(
        row_ids = c(2, 1),
        argument_name = "row_ids"
      )
    )
    testthat::expect_invisible(
      OmopCate:::validate_binary_values(
        values = c(0L, 1L),
        argument_name = "labels"
      )
    )
    invalid_ids <- list(c(), c(1, NA), c(1, Inf), c(1, 1.5), c(1, 1))
    purrr::walk(
      .x = invalid_ids,
      .f = function(value) {
        testthat::expect_error(
          object = OmopCate:::validate_row_ids(
            row_ids = value,
            argument_name = "row_ids"
          ),
          regexp = "row_ids"
        )
      }
    )
    testthat::expect_error(
      object = OmopCate:::validate_row_ids(
        row_ids = bit64::as.integer64(c(1, 2)),
        argument_name = "row_ids"
      ),
      regexp = "row_ids"
    )
    invalid_labels <- list(c(), c(0, NA), c(0, Inf), c(0, 0.5), c(0, 2))
    purrr::walk(
      .x = invalid_labels,
      .f = function(value) {
        testthat::expect_error(
          object = OmopCate:::validate_binary_values(
            values = value,
            argument_name = "labels"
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
    schema <- OmopCate:::create_feature_schema(covariate_ref = reference)
    testthat::expect_identical(
      object = schema$covariateIds,
      expected = c(10, 20)
    )
    testthat::expect_s3_class(object = schema, class = "CateFeatureSchema")
    testthat::expect_invisible(
      OmopCate:::validate_feature_schema(
        covariate_ref = reference,
        feature_schema = schema
      )
    )
    testthat::expect_error(
      object = OmopCate:::create_feature_schema(
        covariate_ref = tibble::tibble(covariateId = c(1, 1))
      ),
      regexp = "covariateId"
    )
    testthat::expect_error(
      object = OmopCate:::validate_feature_schema(
        covariate_ref = tibble::tibble(covariateId = 10),
        feature_schema = schema
      ),
      regexp = "missing"
    )
    testthat::expect_error(
      object = OmopCate:::validate_feature_schema(
        covariate_ref = tibble::tibble(covariateId = c(10, 20, 30)),
        feature_schema = schema
      ),
      regexp = "unexpected"
    )
  }
)

testthat::test_that(
  desc = "probability and fitted-state validators preserve strict boundaries",
  code = {
    testthat::expect_invisible(
      OmopCate:::validate_probabilities(
        row_ids = c(2, 1),
        mu0 = c(0, 1),
        mu1 = c(1, 0)
      )
    )
    invalid_probabilities <- list(c(-0.1, 0), c(0, 1.1), c(0, NA), c(0, Inf))
    purrr::walk(
      .x = invalid_probabilities,
      .f = function(value) {
        testthat::expect_error(
          object = OmopCate:::validate_probabilities(
            row_ids = c(1, 2),
            mu0 = value,
            mu1 = c(0, 1)
          ),
          regexp = "mu0"
        )
      }
    )
    testthat::expect_error(
      object = OmopCate:::validate_probabilities(
        row_ids = c(1, 2),
        mu0 = c(0, 1),
        mu1 = 0
      ),
      regexp = "probabilities"
    )
    invalid_states <- list(FALSE, NA, c(TRUE, TRUE), 1)
    purrr::walk(
      .x = invalid_states,
      .f = function(value) {
        testthat::expect_error(
          object = OmopCate:::validate_fitted_state(is_fitted = value),
          regexp = "Call fit\\(\\) before predict\\(\\)"
        )
      }
    )
    testthat::expect_invisible(
      OmopCate:::validate_fitted_state(is_fitted = TRUE)
    )
  }
)

testthat::test_that(
  desc = "CateData validation is non-owning and enforces training outcome",
  code = {
    covariate_data <- make_covariate_data()
    covariate_data[["covariateRef"]] <- tibble::tibble(
      covariateId = c(101, 102)
    )
    cate_data <- OmopCate:::new_cate_data(
      covariate_data = covariate_data,
      population = make_population(),
      outcomes = make_outcomes(),
      study_settings = make_study_settings()
    )
    withr::defer(Andromeda::close(cate_data))
    testthat::expect_invisible(
      OmopCate:::validate_cate_data(
        data = cate_data,
        purpose = "training",
        outcome_id = 30L
      )
    )
    testthat::expect_true(object = Andromeda::isAndromeda(cate_data))
    testthat::expect_error(
      object = OmopCate:::validate_cate_data(
        data = cate_data,
        purpose = "training",
        outcome_id = 40L
      ),
      regexp = "outcome"
    )
    testthat::expect_error(
      object = OmopCate:::validate_cate_data(
        data = list(),
        purpose = "prediction"
      ),
      regexp = "CateData"
    )
  }
)

testthat::test_that(
  desc = "event logging formats extraction counts deterministically",
  code = {
    messages <- character()
    testthat::local_mocked_bindings(
      logInfo = function(
        message
      ) {
        messages <<- c(messages, message)
      },
      .package = "ParallelLogger"
    )
    testthat::expect_invisible(
      OmopCate:::log_cate_event(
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
        "OmopCate event=extraction.started outcome_count=2 ",
        "stage=database"
      )
    )
    testthat::expect_error(
      object = OmopCate:::log_cate_event(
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
    invalid_counts <- list(
      NA_real_,
      -1,
      1.5,
      Inf,
      c(0, 1)
    )
    testthat::local_mocked_bindings(
      logInfo = function(
        message
      ) {
        messages <<- c(messages, message)
      },
      .package = "ParallelLogger"
    )
    purrr::walk(
      .x = invalid_counts,
      .f = function(
        outcome_count
      ) {
        testthat::expect_error(
          object = OmopCate:::log_cate_event(
            level = "info",
            event = "extraction.started",
            fields = list(outcome_count = outcome_count)
          ),
          regexp = "event and fields must be valid operational metadata\\."
        )
      }
    )
    testthat::expect_error(
      object = OmopCate:::log_cate_event(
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
      log_cate_event = function(level, event, fields) {
        events <<- c(events, event)
      },
      .package = "OmopCate"
    )
    testthat::expect_identical(
      object = OmopCate:::with_cate_event(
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
      object = OmopCate:::with_cate_event(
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
    testthat::expect_identical(object = events[4], expected = "fit.failed")
  }
)
