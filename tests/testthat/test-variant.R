
# Rank weights

test_that("gamma = 0 gives uniform rank weights", {

  expect_equal(
    rank_weights(c(5, 1, 3, 3, 10), gamma = 0),
    rep(1 / 5, 5)
  )

  expect_equal(rank_weights(c(2, 2, 2), gamma = 0), rep(1 / 3, 3))
})


test_that("positive gamma favors better pre-fit scores", {

  scores <- c(5, 1, 3, 3, 10)
  weights <- rank_weights(scores, gamma = 2)

  expect_equal(sum(weights), 1)

  # Order follows the scores; tied scores share a weight
  expect_true(weights[2] > weights[3])
  expect_true(weights[3] > weights[1])
  expect_true(weights[1] > weights[5])
  expect_equal(weights[3], weights[4])

  # Weights follow 1 / rank^gamma with average ranks for ties
  ranks <- c(4, 1, 2.5, 2.5, 5)
  expect_equal(weights, ranks^-2 / sum(ranks^-2))

  # Best-to-worst ratio is K^gamma when neither end is tied
  expect_equal(weights[2] / weights[5], 5^2)

  # Larger gamma puts more weight on the best candidate
  expect_gt(rank_weights(scores, gamma = 8)[2], weights[2])
})


test_that("rank weights do not depend on the criterion scale", {

  scores <- c(301.2, 299.8, 350.4, 310.0)

  expect_equal(
    rank_weights(scores, gamma = 3),
    rank_weights(1000 * scores + 7, gamma = 3)
  )
})


test_that("very large gamma stays valid and becomes greedy", {

  weights <- rank_weights(1:50, gamma = 5000)

  expect_true(all(weights > 0))
  expect_equal(weights[1], 1)

  # Sampling still works when m exceeds the number of weights that
  # would otherwise underflow, and the best candidate comes first
  candidates <- matrix(1:50, ncol = 1)

  sampled <- withr::with_seed(1, {
    sample_candidates_ranked(candidates, m = 3, scores = 1:50, gamma = 5000)
  })

  expect_identical(dim(sampled), c(3L, 1L))
  expect_identical(sampled[1, 1], 1L)
  expect_false(anyDuplicated(sampled[, 1]) > 0)
})


# Pre-fit scores

test_that("candidates are scored by their best retained parent", {

  parents <- rbind(c(1L, 2L), c(1L, 3L))
  parent_scores <- c(10, 20)

  candidates <- rbind(
    c(1L, 2L, 3L),
    c(1L, 2L, 4L),
    c(1L, 3L, 4L)
  )

  expect_equal(
    candidate_parent_scores(candidates, parents, parent_scores),
    c(10, 10, 20)
  )
})


test_that("weighted sampling draws candidates in proportion to the weights", {

  candidates <- matrix(1:10, ncol = 1)
  scores <- 1:10
  weights <- rank_weights(scores, gamma = 3)

  draws <- withr::with_seed(99, {
    replicate(4000, sample_candidates_ranked(candidates, 1, scores, 3)[1, 1])
  })

  observed <- as.vector(table(factor(draws, levels = 1:10))) / 4000

  expect_true(all(abs(observed - weights) < 0.03))
})


# Relationship to the baseline

test_that("gamma = 0 reproduces the baseline exactly", {

  baseline <- baseline_snapshot_search()
  variant_zero <- baseline_snapshot_search(gamma = 0)

  expect_identical(search_results(variant_zero), search_results(baseline))
  expect_identical(variant_zero$meta$variant$method, "baseline")
  expect_identical(variant_zero$meta$variant$weighted_dimensions, integer(0))
})


test_that("gamma has no effect when no sampling is needed", {

  sim <- simulate_spider_data(seed = 3)

  baseline <- spider(sim$y, sim$X, p_max = 3, q = 0.5, m = NULL)
  variant <- spider(sim$y, sim$X, p_max = 3, q = 0.5, m = NULL, gamma = 5)

  expect_identical(search_results(variant), search_results(baseline))
  expect_identical(variant$meta$variant$weighted_dimensions, integer(0))
})


test_that("weighting is used exactly where the cap is exceeded", {

  result <- baseline_snapshot_search(gamma = 3)

  # Singletons are never sampled, so dimension 1 matches the baseline
  baseline <- baseline_snapshot_search()

  expect_identical(result$group[[1]], baseline$group[[1]])
  expect_identical(result$criteria[[1]], baseline$criteria[[1]])
  expect_identical(result$id_screening, baseline$id_screening)

  # Recount the candidates available at each dimension
  sampled <- integer(0)

  for (d in seq_len(result$meta$completed_depth)[-1]) {

    parents <- result$group[[d - 1L]][
      result$selected_group[[d - 1L]], , drop = FALSE
    ]

    available <- nrow(generate_candidates(parents, result$id_screening))

    if (available > result$meta$m) {
      sampled <- c(sampled, d)
    }
  }

  expect_gt(length(sampled), 0)
  expect_identical(result$meta$variant$weighted_dimensions, sampled)
})


# The object contract holds for the variant

test_that("the variant satisfies the spider object contract", {

  sim <- simulate_spider_data()

  for (gamma in c(0, 1, 5)) {

    result <- spider(
      sim$y, sim$X,
      p_max = 4, q = 0.5, m = 15, seed = 7, gamma = gamma
    )

    expect_s3_class(result, "spider")
    expect_spider_contract(result)
  }

  # The snapshot search with sampling at several dimensions
  expect_spider_contract(baseline_snapshot_search(gamma = 2))
})


test_that("the variant is reproducible and keeps single rows as matrices", {

  first <- baseline_snapshot_search(gamma = 2)
  second <- baseline_snapshot_search(gamma = 2)

  expect_identical(search_results(first), search_results(second))

  sim <- simulate_spider_data()

  single <- spider(
    sim$y, sim$X,
    p_max = 3, q = 1, m = 1, gamma = 2
  )

  expect_identical(vapply(single$group, nrow, integer(1)), c(15L, 1L, 1L))
  expect_true(is.matrix(single$group[[3]]))
  expect_identical(dim(single$group[[3]]), c(1L, 3L))
})


test_that("the variant leaves the global RNG state unchanged", {

  withr::with_seed(999, {

    rng_before <- .Random.seed

    result <- baseline_snapshot_search(gamma = 2)

    expect_identical(.Random.seed, rng_before)
  })
})


# Metadata, printing, and validation

test_that("variant settings are recorded in meta and printed", {

  result <- baseline_snapshot_search(gamma = 2)

  expect_identical(result$meta$variant$method, "rank-weighted")
  expect_identical(result$meta$variant$gamma, 2)
  expect_identical(
    result$meta$variant$pre_fit_score,
    "minimum criterion among retained parents"
  )

  expect_output(print(result), "rank-weighted \\(gamma = 2\\)")

  baseline_output <- capture.output(print(baseline_snapshot_search()))
  expect_false(any(grepl("rank-weighted", baseline_output)))
})


test_that("invalid gamma values produce informative errors", {

  dat <- withr::with_seed(1, {
    list(X = matrix(stats::rnorm(60), 20, 3), y = stats::rnorm(20))
  })

  for (bad in list(-1, NA, NA_real_, Inf, "1", c(1, 2))) {
    expect_error(
      spider(dat$y, dat$X, p_max = 2, q = 0.5, gamma = bad),
      "gamma must be a single nonnegative finite number"
    )
  }
})
