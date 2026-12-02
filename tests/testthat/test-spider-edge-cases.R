
# Generate reproducible data for edge-case testing
make_edge_case_data <- function() {

  withr::with_seed(123, {

    X <- matrix(rnorm(100), nrow = 20, ncol = 5)
    y <- rnorm(20)

    list(X = X, y = y)
  })
}


# Invariant 10: Preserve single-row candidate matrices

test_that("single candidate rows retain matrix dimensions", {

  dat <- make_edge_case_data()

  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 1,
    m = 1
  )

  expect_equal(
    vapply(result$group, nrow, integer(1)),
    c(5L, 1L, 1L)
  )

  expect_equal(
    vapply(result$group, ncol, integer(1)),
    c(1L, 2L, 3L)
  )

  expect_true(is.matrix(result$group[[2]]))

  expect_true(is.matrix(result$group[[3]]))

  expect_length(result$criteria[[2]], 1)

  expect_length(result$criteria[[3]], 1)

  expect_identical(result$selected_group[[2]], 1L)

  expect_identical(result$selected_group[[3]], 1L)
})


# Invariant 11A: Invalid search parameters

test_that("invalid search parameters produce informative errors", {

  dat <- make_edge_case_data()

  # Invalid maximum dimensions
  for (value in c(0, -1, 6, 2.5, NA, Inf)) {

    expect_error(
      spider(dat$y, dat$X, p_max = value, q = 0.5),
      "p_max"
    )
  }

  # Invalid retention quantiles
  for (value in c(0, -0.5, 1.5, NA, Inf)) {

    expect_error(
      spider(dat$y, dat$X, p_max = 3, q = value),
      "q"
    )
  }

  # Invalid candidate caps
  for (value in c(0, -1, 2.5, NA, Inf)) {

    expect_error(
      spider(
        dat$y, dat$X,
        p_max = 3,
        q = 0.5,
        m = value
      ),
      "m must"
    )
  }

  # Unsupported regression family
  expect_error(
    spider(
      dat$y, dat$X,
      p_max = 3,
      q = 0.5,
      family = "binomial"
    ),
    "gaussian"
  )

  # Invalid evaluation function
  expect_error(
    spider(
      dat$y, dat$X,
      p_max = 3,
      q = 0.5,
      eval_func = "AIC"
    ),
    "eval_func"
  )

  # Invalid random seed
  expect_error(
    spider(
      dat$y, dat$X,
      p_max = 3,
      q = 0.5,
      seed = -1
    ),
    "seed"
  )

  # Invalid quantile type
  expect_error(
    spider(
      dat$y, dat$X,
      p_max = 3,
      q = 0.5,
      quantile_type = 10
    ),
    "quantile_type"
  )
})


# Invariant 11B: Invalid response and predictor inputs

test_that("invalid data inputs produce informative errors", {

  dat <- make_edge_case_data()

  # Incompatible response length
  expect_error(
    spider(
      dat$y[-1], dat$X,
      p_max = 3,
      q = 0.5
    ),
    "length"
  )

  # Predictors supplied as a data frame
  expect_error(
    spider(
      dat$y, as.data.frame(dat$X),
      p_max = 3,
      q = 0.5
    ),
    "numeric predictor matrix"
  )

  # Nonnumeric response
  expect_error(
    spider(
      as.character(dat$y), dat$X,
      p_max = 3,
      q = 0.5
    ),
    "numeric response vector"
  )

  # Missing predictor observation
  X_missing <- dat$X
  X_missing[1, 1] <- NA_real_

  expect_error(
    spider(
      dat$y, X_missing,
      p_max = 3,
      q = 0.5
    ),
    "missing or nonfinite"
  )

  # Nonfinite response observation
  y_nonfinite <- dat$y
  y_nonfinite[1] <- Inf

  expect_error(
    spider(
      y_nonfinite, dat$X,
      p_max = 3,
      q = 0.5
    ),
    "missing or nonfinite"
  )
})


# Invariant 12: Retain all criterion ties

test_that("all models tied at the threshold are retained", {

  dat <- make_edge_case_data()

  constant_score <- function(fit) {
    100
  }

  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.2,
    m = NULL,
    eval_func = constant_score
  )

  # All singleton predictors enter the screening pool
  expect_identical(
    result$id_screening,
    seq_len(ncol(dat$X))
  )

  # Verify all possible candidates are evaluated
  expect_equal(
    vapply(result$group, nrow, integer(1)),
    c(5L, 10L, 10L)
  )

  # Every dimension has the same threshold
  expect_equal(
    result$thresholds,
    rep(100, 3)
  )

  # Every candidate is retained despite q = 0.2
  for (d in seq_along(result$group)) {

    expect_identical(
      result$selected_group[[d]],
      seq_len(nrow(result$group[[d]]))
    )
  }
})


# Invariant 13A: Partial evaluation failures

test_that("partially failed evaluations preserve candidate alignment", {

  dat <- make_edge_case_data()

  # Fail two-predictor models containing X1
  partial_failure <- function(fit) {

    coefficient_names <- names(stats::coef(fit))

    if (length(coefficient_names) == 3L &&
        "X1" %in% coefficient_names) {

      return(Inf)
    }

    stats::AIC(fit)
  }

  result <- spider(
    dat$y, dat$X,
    p_max = 2,
    q = 1,
    m = NULL,
    eval_func = partial_failure
  )

  models <- result$group[[2]]
  scores <- result$criteria[[2]]
  selected <- result$selected_group[[2]]

  # Identify models expected to fail
  failed_rows <- which(
    apply(models, 1, function(indices) {
      1L %in% indices
    })
  )

  expect_equal(nrow(models), 10L)

  expect_length(scores, 10)

  expect_length(failed_rows, 4)

  expect_true(all(is.infinite(scores[failed_rows])))

  expect_true(all(is.finite(scores[-failed_rows])))

  expect_false(any(selected %in% failed_rows))

  expect_length(selected, 6)

  expect_equal(
    result$thresholds[2],
    max(scores[is.finite(scores)])
  )
})


# Invariant 13B: Complete singleton evaluation failure

test_that("complete evaluation failure terminates cleanly", {

  dat <- make_edge_case_data()

  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.5,
    eval_func = function(fit) Inf
  )

  expect_s3_class(result, "spider")

  expect_equal(nrow(result$group[[1]]), 5L)

  expect_length(result$criteria[[1]], 5)

  expect_true(all(is.infinite(result$criteria[[1]])))

  expect_length(result$selected_group[[1]], 0)

  expect_length(result$id_screening, 0)

  expect_true(all(is.na(result$thresholds)))

  expect_equal(result$meta$completed_depth, 1L)

  expect_identical(
    result$meta$stopping_reason,
    "No finite singleton criterion values."
  )

  expect_length(result$meta$warnings, 5)

  expect_equal(dim(result$group[[2]]), c(0L, 2L))

  expect_equal(dim(result$group[[3]]), c(0L, 3L))
})


# Additional edge case: Failure at a higher dimension

test_that("higher-dimensional failures preserve earlier results", {

  dat <- make_edge_case_data()

  higher_dimension_failure <- function(fit) {

    if (length(stats::coef(fit)) > 2L) {
      stop("Artificial higher-dimensional failure.")
    }

    stats::AIC(fit)
  }

  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 1,
    m = NULL,
    eval_func = higher_dimension_failure
  )

  expect_true(all(is.finite(result$criteria[[1]])))

  expect_length(result$selected_group[[1]], 5)

  expect_equal(nrow(result$group[[2]]), 10L)

  expect_length(result$criteria[[2]], 10)

  expect_true(all(is.infinite(result$criteria[[2]])))

  expect_length(result$selected_group[[2]], 0)

  expect_true(is.na(result$thresholds[2]))

  expect_equal(result$meta$completed_depth, 2L)

  expect_match(
    result$meta$stopping_reason,
    "No finite criterion values"
  )

  expect_equal(dim(result$group[[3]]), c(0L, 3L))
})


# Additional edge case: Screening pool exhaustion

test_that("early stopping preserves empty unvisited dimensions", {

  dat <- make_edge_case_data()

  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.1,
    m = 10
  )

  expect_length(result$id_screening, 1)

  expect_equal(result$meta$completed_depth, 1L)

  expect_identical(
    result$meta$stopping_reason,
    "No eligible child models."
  )

  for (d in 2:3) {

    expect_equal(dim(result$group[[d]]), c(0L, d))

    expect_length(result$criteria[[d]], 0)

    expect_length(result$selected_group[[d]], 0)

    expect_true(is.na(result$thresholds[d]))
  }
})


# Additional edge case: Oversized candidate cap

test_that("an oversized candidate cap is equivalent to no cap", {

  dat <- make_edge_case_data()

  result_uncapped <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 1,
    m = NULL
  )

  result_large_cap <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 1,
    m = 1000
  )

  expect_identical(
    result_uncapped$group,
    result_large_cap$group
  )

  expect_identical(
    result_uncapped$criteria,
    result_large_cap$criteria
  )

  expect_identical(
    result_uncapped$selected_group,
    result_large_cap$selected_group
  )

  expect_identical(
    result_uncapped$thresholds,
    result_large_cap$thresholds
  )
})


# Additional edge case: Conflicting predictor names

test_that("unusual predictor names do not alter AIC results", {

  dat <- make_edge_case_data()

  result_original <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.5,
    m = 10
  )

  X_names <- dat$X

  colnames(X_names) <- c(
    "y",
    "y",
    "Predictor 3",
    "4th predictor",
    "X5"
  )

  result_names <- spider(
    dat$y, X_names,
    p_max = 3,
    q = 0.5,
    m = 10
  )

  expect_identical(
    result_original$group,
    result_names$group
  )

  expect_equal(
    result_original$criteria,
    result_names$criteria
  )

  expect_identical(
    result_names$meta$predictor_names,
    colnames(X_names)
  )
})


# Additional edge case: Ordinary evaluation warnings

test_that("warnings are recorded without discarding valid scores", {

  dat <- make_edge_case_data()

  warning_score <- function(fit) {

    warning("Artificial model warning.")

    stats::AIC(fit)
  }

  result_original <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.5,
    m = 10
  )

  result_warning <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.5,
    m = 10,
    eval_func = warning_score
  )

  expect_identical(
    result_original$criteria,
    result_warning$criteria
  )

  expect_identical(
    result_original$selected_group,
    result_warning$selected_group
  )

  expect_length(result_warning$meta$warnings, 9)

  expect_true(all(grepl(
    "Artificial model warning",
    result_warning$meta$warnings
  )))
})
