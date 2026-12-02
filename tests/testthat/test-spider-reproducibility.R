
# Generate reproducible data for testing
make_reproducibility_data <- function() {

  withr::with_seed(123, {

    X <- matrix(rnorm(180), nrow = 30, ncol = 6)
    y <- rnorm(30)

    list(X = X, y = y)
  })
}


# Invariant 8: Identical seeds reproduce search results

test_that("identical seeds reproduce the same search results", {

  dat <- make_reproducibility_data()

  result_a <- spider(
    dat$y, dat$X,
    p_max = 4,
    q = 1,
    m = 5,
    seed = 123
  )

  result_b <- spider(
    dat$y, dat$X,
    p_max = 4,
    q = 1,
    m = 5,
    seed = 123
  )

  expect_identical(result_a$group, result_b$group)

  expect_identical(result_a$criteria, result_b$criteria)

  expect_identical(
    result_a$selected_group,
    result_b$selected_group
  )

  expect_identical(
    result_a$id_screening,
    result_b$id_screening
  )

  expect_identical(
    result_a$thresholds,
    result_b$thresholds
  )

  expect_identical(
    result_a$meta$stopping_reason,
    result_b$meta$stopping_reason
  )
})


# Invariant 9A: Seeds have no effect without sampling

test_that("different seeds do not affect uncapped searches", {

  dat <- make_reproducibility_data()

  result_a <- spider(
    dat$y, dat$X,
    p_max = 4,
    q = 1,
    m = NULL,
    seed = 123
  )

  result_b <- spider(
    dat$y, dat$X,
    p_max = 4,
    q = 1,
    m = NULL,
    seed = 456
  )

  expect_identical(result_a$group, result_b$group)

  expect_identical(result_a$criteria, result_b$criteria)

  expect_identical(
    result_a$selected_group,
    result_b$selected_group
  )

  expect_identical(
    result_a$id_screening,
    result_b$id_screening
  )

  expect_identical(
    result_a$thresholds,
    result_b$thresholds
  )
})


# Invariant 9B: Seeds affect only sampling and its consequences

test_that("seed-dependent differences begin at capped dimensions", {

  dat <- make_reproducibility_data()

  # Establish the complete candidate sets
  result_full <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 1,
    m = NULL
  )

  # Run two capped searches with different seeds
  result_a <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 1,
    m = 15,
    seed = 123
  )

  result_b <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 1,
    m = 15,
    seed = 456
  )

  # Confirm expected candidate counts
  expect_equal(
    vapply(result_full$group, nrow, integer(1)),
    c(6L, 15L, 20L)
  )

  # Dimensions 1 and 2 require no random sampling
  for (d in 1:2) {

    expect_identical(
      result_a$group[[d]],
      result_b$group[[d]]
    )

    expect_identical(
      result_a$criteria[[d]],
      result_b$criteria[[d]]
    )

    expect_identical(
      result_a$selected_group[[d]],
      result_b$selected_group[[d]]
    )
  }

  expect_identical(
    result_a$id_screening,
    result_b$id_screening
  )

  # Dimension 3 requires sampling
  expect_equal(nrow(result_a$group[[3]]), 15L)

  expect_equal(nrow(result_b$group[[3]]), 15L)

  # Independently reproduce the expected sampled rows
  expected_a <- withr::with_seed(
    123,
    sample.int(20, 15, replace = FALSE)
  )

  expected_b <- withr::with_seed(
    456,
    sample.int(20, 15, replace = FALSE)
  )

  expect_identical(
    result_a$group[[3]],
    result_full$group[[3]][
      expected_a, , drop = FALSE
    ]
  )

  expect_identical(
    result_b$group[[3]],
    result_full$group[[3]][
      expected_b, , drop = FALSE
    ]
  )

  # Verify that different candidate sets were sampled
  expect_false(
    setequal(expected_a, expected_b)
  )
})


# Regression test: Preserve the external RNG state

test_that("SPIDER preserves the global RNG state", {

  dat <- make_reproducibility_data()

  withr::with_seed(999, {

    rng_before <- .Random.seed

    kind_before <- RNGkind()

    result <- spider(
      dat$y, dat$X,
      p_max = 4,
      q = 1,
      m = 5,
      seed = 123
    )

    rng_after <- .Random.seed

    kind_after <- RNGkind()

    expect_identical(rng_before, rng_after)

    expect_identical(kind_before, kind_after)
  })
})


# Regression test: Preserve subsequent random sequences

test_that("SPIDER does not change subsequent random numbers", {

  dat <- make_reproducibility_data()

  # Control condition
  expected_random <- withr::with_seed(
    999,
    runif(5)
  )

  # Experimental condition
  observed_random <- withr::with_seed(999, {

    result <- spider(
      dat$y, dat$X,
      p_max = 4,
      q = 1,
      m = 5,
      seed = 123
    )

    runif(5)
  })

  expect_identical(
    expected_random,
    observed_random
  )
})
