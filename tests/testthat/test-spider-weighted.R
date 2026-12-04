
test_that("rank-based candidate weights are calculated correctly", {

  parents <- matrix(1:3, ncol = 1)
  parent_scores <- c(10, 20, 30)

  candidates <- rbind(
    c(1L, 2L),
    c(1L, 3L),
    c(2L, 3L)
  )

  weights <- rank_candidate_weights(
    candidates, parents, parent_scores, gamma = 1
  )

  expect_equal(weights, c(0.4, 0.4, 0.2))

  expect_equal(sum(weights), 1)

  uniform_weights <- rank_candidate_weights(
    candidates, parents, parent_scores, gamma = 0
  )

  expect_equal(uniform_weights, rep(1/3, 3))
})


test_that("gamma zero reproduces the baseline search", {

  dat <- simulate_spider_data()

  baseline <- spider(
    dat$y, dat$X,
    p_max = 4, q = 0.8, m = 40
  )

  weighted <- spider_weighted(
    dat$y, dat$X,
    p_max = 4, q = 0.8, m = 40,
    gamma = 0
  )

  for (component in c(
    "group", "criteria", "selected_group",
    "thresholds", "id_screening"
  )) {

    expect_identical(
      baseline[[component]],
      weighted[[component]]
    )
  }
})


test_that("weighted searches preserve invariants and reproducibility", {

  dat <- simulate_spider_data()

  a <- spider_weighted(
    dat$y, dat$X,
    p_max = 4, q = 0.8, m = 40,
    seed = 123, gamma = 1
  )

  b <- spider_weighted(
    dat$y, dat$X,
    p_max = 4, q = 0.8, m = 40,
    seed = 123, gamma = 1
  )

  expect_s3_class(a, "spider")

  expect_identical(a$group, b$group)
  expect_identical(a$criteria, b$criteria)
  expect_identical(a$model_weights, b$model_weights)

  for (d in seq_along(a$group)) {

    models <- a$group[[d]]

    expect_equal(ncol(models), d)

    expect_length(a$criteria[[d]], nrow(models))

    expect_length(a$model_weights[[d]], nrow(models))

    expect_true(all(
      is.finite(a$model_weights[[d]]) &
        a$model_weights[[d]] > 0
    ))

    expect_equal(
      anyDuplicated(models, MARGIN = 1),
      0L
    )

    expect_true(all(
      a$criteria[[d]][a$selected_group[[d]]] <=
        a$thresholds[d]
    ))

    if (d >= 2L) {

      expect_true(nrow(models) <= 40)

      parents <- a$group[[d - 1L]][
        a$selected_group[[d - 1L]],
        , drop = FALSE
      ]

      for (i in seq_len(nrow(models))) {

        expect_true(any(vapply(
          seq_len(nrow(parents)),
          function(j) {
            all(parents[j, ] %in% models[i, ])
          },
          logical(1)
        )))
      }
    }
  }

  expect_identical(a$meta$variant, "rank-weighted")
  expect_equal(a$meta$gamma, 1)
})


test_that("weighted searches preserve RNG state", {

  dat <- simulate_spider_data()

  withr::with_seed(999, {

    rng_before <- .Random.seed

    result <- spider_weighted(
      dat$y, dat$X,
      p_max = 4, q = 0.8, m = 40,
      gamma = 1
    )

    expect_identical(rng_before, .Random.seed)
  })
})


test_that("weighted searches match baseline without sampling", {

  dat <- simulate_spider_data()

  baseline <- spider(
    dat$y, dat$X,
    p_max = 3, q = 0.4, m = NULL
  )

  weighted <- spider_weighted(
    dat$y, dat$X,
    p_max = 3, q = 0.4, m = NULL,
    gamma = 2
  )

  expect_identical(baseline$group, weighted$group)
  expect_identical(baseline$criteria, weighted$criteria)
  expect_identical(
    baseline$selected_group,
    weighted$selected_group
  )
})


test_that("invalid gamma values produce informative errors", {

  dat <- simulate_spider_data()

  for (value in c(-1, Inf, NA_real_)) {

    expect_error(
      spider_weighted(
        dat$y, dat$X,
        p_max = 3, q = 0.8,
        gamma = value
      ),
      "gamma"
    )
  }
})


test_that("weighted search handles complete evaluation failure", {

  dat <- simulate_spider_data()

  result <- spider_weighted(
    dat$y, dat$X,
    p_max = 4, q = 0.8, m = 40,
    eval_func = function(fit) Inf
  )

  expect_equal(result$meta$completed_depth, 1L)

  expect_length(result$selected_group[[1]], 0)

  expect_true(all(is.infinite(result$criteria[[1]])))

  expect_identical(
    lengths(result$model_weights),
    vapply(result$group, nrow, integer(1))
  )
})
