
# Default settings meet the project's data requirements

test_that("default simulation meets the project data requirements", {

  sim <- simulate_spider_data()

  expect_true(is.matrix(sim$X))
  expect_true(is.numeric(sim$X))
  expect_true(is.numeric(sim$y))

  expect_gte(nrow(sim$X), 200)
  expect_gte(ncol(sim$X), 12)
  expect_gte(length(sim$blocks), 3)
  expect_gt(length(sim$noise), 0)

  expect_length(sim$y, nrow(sim$X))

  expect_true(all(is.finite(sim$X)))
  expect_true(all(is.finite(sim$y)))

  expect_false(is.null(colnames(sim$X)))
  expect_false(anyDuplicated(colnames(sim$X)) > 0)
})


# Blocks and noise predictors cover every column exactly once

test_that("blocks and noise partition the predictor columns", {

  sim <- simulate_spider_data()

  all_cols <- unname(c(unlist(sim$blocks), sim$noise))

  expect_identical(sort(all_cols), seq_len(ncol(sim$X)))
  expect_identical(names(sim$blocks), c("B1", "B2", "B3"))
  expect_true(all(lengths(sim$blocks) == 3L))

  # Column names identify block membership
  for (b in names(sim$blocks)) {
    expect_true(all(startsWith(
      colnames(sim$X)[sim$blocks[[b]]],
      paste0(b, "_")
    )))
  }

  expect_true(all(startsWith(colnames(sim$X)[sim$noise], "N")))

  # Custom layout without noise predictors
  custom <- simulate_spider_data(
    n = 50, n_blocks = 4, block_size = 2, n_noise = 0
  )

  expect_identical(dim(custom$X), c(50L, 8L))
  expect_identical(custom$noise, integer(0))
  expect_identical(dim(custom$latent), c(50L, 4L))
})


# Correlation structure follows the data-generating mechanism

test_that("predictors are correlated within blocks only", {

  sim <- simulate_spider_data(n = 2000, rho = 0.9, seed = 42)

  R <- stats::cor(sim$X)

  same_block <- matrix(FALSE, nrow(R), ncol(R))

  for (cols in sim$blocks) {
    same_block[cols, cols] <- TRUE
  }

  off_diagonal <- row(R) != col(R)

  # Population correlation is 0.9 within blocks and 0 elsewhere
  expect_true(all(R[same_block & off_diagonal] > 0.85))
  expect_true(all(abs(R[!same_block & off_diagonal]) < 0.1))

  # Population correlation with the block's latent signal is sqrt(0.9)
  for (b in seq_along(sim$blocks)) {

    member_cor <- stats::cor(
      sim$X[, sim$blocks[[b]], drop = FALSE],
      sim$latent[, b]
    )

    expect_true(all(member_cor > 0.9))
  }
})


# The response is generated from the latent signals

test_that("the response is driven by the latent block signals", {

  sim <- simulate_spider_data(
    n = 2000, beta = c(2, 1, 0.5), sigma = 1, seed = 7
  )

  expect_equal(unname(sim$beta), c(2, 1, 0.5))
  expect_identical(names(sim$beta), c("B1", "B2", "B3"))

  fit <- stats::lm(sim$y ~ sim$latent)

  estimates <- unname(stats::coef(fit)[-1])

  expect_true(all(abs(estimates - c(2, 1, 0.5)) < 0.1))
  expect_lt(abs(stats::sigma(fit) - 1), 0.1)

  # Default effects are 1 for every block
  expect_equal(unname(simulate_spider_data()$beta), rep(1, 3))
})


# Reproducibility

test_that("the seed makes simulations reproducible", {

  first <- simulate_spider_data(seed = 5)
  second <- simulate_spider_data(seed = 5)
  other <- simulate_spider_data(seed = 6)

  expect_identical(first, second)

  expect_false(identical(first$X, other$X))
  expect_false(identical(first$y, other$y))

  expect_identical(first$settings$seed, 5)
})


test_that("simulation preserves the global RNG state", {

  withr::with_seed(999, {

    rng_before <- .Random.seed

    sim <- simulate_spider_data(seed = 123)

    expect_identical(.Random.seed, rng_before)
  })

  expected_random <- withr::with_seed(999, stats::runif(5))

  observed_random <- withr::with_seed(999, {
    sim <- simulate_spider_data(seed = 123)
    stats::runif(5)
  })

  expect_identical(observed_random, expected_random)
})


# Input validation

test_that("invalid simulation settings produce informative errors", {

  expect_error(simulate_spider_data(n = 1), "^n must be a whole number")
  expect_error(simulate_spider_data(n = 10.5), "^n must be a whole number")
  expect_error(simulate_spider_data(n = "200"), "^n must be a whole number")
  expect_error(simulate_spider_data(n = c(200, 300)), "^n must be a whole number")

  expect_error(simulate_spider_data(n_blocks = 0), "^n_blocks must be")
  expect_error(simulate_spider_data(block_size = 1), "^block_size must be")
  expect_error(simulate_spider_data(n_noise = -1), "^n_noise must be")

  expect_error(simulate_spider_data(rho = 0), "rho must be")
  expect_error(simulate_spider_data(rho = 1), "rho must be")
  expect_error(simulate_spider_data(rho = NA), "rho must be")

  expect_error(simulate_spider_data(beta = c(1, 1)), "beta must be")
  expect_error(simulate_spider_data(beta = c(1, NA, 1)), "beta must be")

  expect_error(simulate_spider_data(sigma = 0), "sigma must be")
  expect_error(simulate_spider_data(sigma = -1), "sigma must be")

  expect_error(simulate_spider_data(seed = -1), "seed must be")
  expect_error(simulate_spider_data(seed = 1.5), "seed must be")
})


# End-to-end use with the SPIDER search

test_that("simulated data runs through spider end to end", {

  sim <- simulate_spider_data()

  result <- spider(
    sim$y, sim$X,
    p_max = 3,
    q = 0.5,
    m = 20,
    seed = 1
  )

  expect_s3_class(result, "spider")
  expect_equal(result$meta$completed_depth, 3)
  expect_identical(
    result$meta$stopping_reason,
    "Maximum model dimension reached."
  )

  block_cols <- unlist(sim$blocks)

  # Strong block signals dominate the noise predictors at screening
  expect_true(all(result$id_screening %in% block_cols))
  expect_true(which.min(result$criteria[[1]]) %in% block_cols)
})
