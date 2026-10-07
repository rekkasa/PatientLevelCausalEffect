testthat::test_that(
  desc = "new_cate_data preserves numeric identifiers through Andromeda",
  code = {
    covariate_data <- make_covariate_data()
    withr::defer(Andromeda::close(covariate_data))
    population <- make_population()
    outcomes <- make_outcomes()
    cate_data <- OmopCate:::new_cate_data(
      covariate_data = covariate_data,
      population = population,
      outcomes = outcomes,
      study_settings = make_study_settings()
    )

    testthat::expect_s4_class(
      object = cate_data,
      class = "CateData"
    )
    testthat::expect_s4_class(
      object = cate_data,
      class = "CovariateData"
    )
    testthat::expect_identical(
      object = dplyr::collect(cate_data@population)$rowId,
      expected = population$rowId
    )
    testthat::expect_identical(
      object = dplyr::collect(cate_data@outcomes)$outcomeId,
      expected = outcomes$outcomeId
    )
    testthat::expect_identical(
      object = dplyr::collect(cate_data$covariates)$covariateId,
      expected = c(101, 102)
    )
  }
)

testthat::test_that(
  desc = "new_cate_data rejects malformed numeric identifiers",
  code = {
    invalid_values <- list(NA_real_, 1.5, Inf)
    purrr::walk(
      .x = invalid_values,
      .f = function(value) {
        covariate_data <- make_covariate_data()
        population <- make_population()
        population$rowId[1] <- value
        testthat::expect_error(
          object = OmopCate:::new_cate_data(
            covariate_data = covariate_data,
            population = population,
            outcomes = make_outcomes(),
            study_settings = make_study_settings()
          ),
          regexp = "population\\$rowId must contain"
        )
      }
    )
    covariate_data <- make_covariate_data()
    population <- make_population()
    population$subjectId <- bit64::as.integer64(c(101, 102))
    testthat::expect_error(
      object = OmopCate:::new_cate_data(
        covariate_data = covariate_data,
        population = population,
        outcomes = make_outcomes(),
        study_settings = make_study_settings()
      ),
      regexp = "population\\$subjectId must contain"
    )
  }
)

testthat::test_that(
  desc = "new_cate_data enforces identifier domains and treatment coding",
  code = {
    duplicate_population <- dplyr::bind_rows(
      make_population(),
      make_population()[1, ]
    )
    testthat::expect_error(
      object = OmopCate:::new_cate_data(
        covariate_data = make_covariate_data(),
        population = duplicate_population,
        outcomes = make_outcomes(),
        study_settings = make_study_settings()
      ),
      regexp = "population\\$rowId must be unique"
    )
    invalid_treatment <- make_population()
    invalid_treatment$treatment[1] <- 2L
    testthat::expect_error(
      object = OmopCate:::new_cate_data(
        covariate_data = make_covariate_data(),
        population = invalid_treatment,
        outcomes = make_outcomes(),
        study_settings = make_study_settings()
      ),
      regexp = "population\\$treatment"
    )
    invalid_outcomes <- make_outcomes()
    invalid_outcomes$outcomeId <- 99
    testthat::expect_error(
      object = OmopCate:::new_cate_data(
        covariate_data = make_covariate_data(),
        population = make_population(),
        outcomes = invalid_outcomes,
        study_settings = make_study_settings()
      ),
      regexp = "outcomes\\$outcomeId"
    )
    invalid_outcome_rows <- make_outcomes()
    invalid_outcome_rows$rowId <- 99
    testthat::expect_error(
      object = OmopCate:::new_cate_data(
        covariate_data = make_covariate_data(),
        population = make_population(),
        outcomes = invalid_outcome_rows,
        study_settings = make_study_settings()
      ),
      regexp = "outcomes\\$rowId"
    )
    invalid_covariates <- make_covariate_data()
    invalid_covariate_rows <- dplyr::collect(invalid_covariates$covariates)
    invalid_covariate_rows$rowId <- c(1, 99)
    invalid_covariates$covariates <- invalid_covariate_rows
    testthat::expect_error(
      object = OmopCate:::new_cate_data(
        covariate_data = invalid_covariates,
        population = make_population(),
        outcomes = make_outcomes(),
        study_settings = make_study_settings()
      ),
      regexp = "covariates\\$rowId"
    )
  }
)

testthat::test_that(
  desc = "new_cate_data closes a partial store after contract failure",
  code = {
    closed_state <- new.env(parent = emptyenv())
    closed_state$value <- FALSE
    testthat::local_mocked_bindings(
      close = function(x) {
        closed_state$value <- TRUE
      },
      .package = "Andromeda"
    )
    testthat::expect_error(
      object = OmopCate:::new_cate_data(
        covariate_data = make_covariate_data(),
        population = make_population()[, -1],
        outcomes = make_outcomes(),
        study_settings = make_study_settings()
      ),
      regexp = "population must have columns"
    )
    testthat::expect_true(object = closed_state$value)
  }
)
