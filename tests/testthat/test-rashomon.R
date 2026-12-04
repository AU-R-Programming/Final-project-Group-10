
# Shared search on simulated data with interchangeable blocks
rashomon_test_fit <- function() {

  sim <- simulate_spider_data(seed = 11)

  spider(sim$y, sim$X, p_max = 3, q = 0.5, m = 25, seed = 11)
}


# rashomon_set()

test_that("the Rashomon set holds exactly the models within delta", {

  fit <- rashomon_test_fit()
  models <- extract_models(fit)
  best <- min(models$criterion[is.finite(models$criterion)])

  rs <- rashomon_set(fit, delta = 4)

  expected_keys <- models$model_key[
    is.finite(models$criterion) & models$criterion <= best + 4
  ]

  expect_setequal(rs$model_key, expected_keys)
  expect_identical(anyDuplicated(rs$model_key), 0L)

  # Columns of extract_models() plus delta
  expect_identical(names(rs), c(names(models), "delta"))

  # Sorted, best first, delta measured from the minimum
  expect_false(is.unsorted(rs$criterion))
  expect_equal(rs$criterion[1], best)
  expect_equal(rs$delta, rs$criterion - best)
  expect_true(all(rs$delta >= 0 & rs$delta <= 4))
})


test_that("larger tolerances give nested Rashomon sets", {

  fit <- rashomon_test_fit()

  rs_0 <- rashomon_set(fit, delta = 0)
  rs_2 <- rashomon_set(fit, delta = 2)
  rs_10 <- rashomon_set(fit, delta = 10)
  rs_all <- rashomon_set(fit, delta = Inf)

  expect_true(all(rs_0$delta == 0))
  expect_true(all(rs_0$model_key %in% rs_2$model_key))
  expect_true(all(rs_2$model_key %in% rs_10$model_key))

  # Inf keeps every evaluated model with a finite criterion
  expect_identical(
    nrow(rs_all),
    sum(is.finite(extract_models(fit)$criterion))
  )
})


test_that("the Rashomon set draws on unretained models too", {

  fit <- rashomon_test_fit()

  rs_all <- rashomon_set(fit, delta = Inf)

  # Evaluated but unretained models are eligible
  expect_true(any(!rs_all$selected))
})


test_that("failed evaluations are never in the Rashomon set", {

  dat <- withr::with_seed(5, {
    X <- matrix(stats::rnorm(200), nrow = 40, ncol = 5)
    list(X = X, y = X[, 1] + stats::rnorm(40))
  })

  # Fail every model that contains the strongest predictor
  fail_x1 <- function(fit) {
    if ("X1" %in% names(stats::coef(fit))) Inf else stats::AIC(fit)
  }

  fit <- spider(dat$y, dat$X, p_max = 2, q = 1, eval_func = fail_x1)

  rs <- rashomon_set(fit, delta = Inf)

  expect_gt(nrow(rs), 0)
  expect_true(all(is.finite(rs$criterion)))
  expect_false(any(vapply(rs$predictor_set, function(s) 1L %in% s, logical(1))))

  # When every evaluation fails, the set is empty but well formed
  all_failed <- spider(
    dat$y, dat$X, p_max = 2, q = 0.5,
    eval_func = function(fit) Inf
  )

  empty <- rashomon_set(all_failed)

  expect_identical(nrow(empty), 0L)
  expect_true("delta" %in% names(empty))
})


test_that("rashomon_set() validates its inputs", {

  fit <- rashomon_test_fit()

  expect_error(rashomon_set(list()), "object must be of class 'spider'")

  for (bad in list(-1, NA, NA_real_, "2", c(1, 2))) {
    expect_error(
      rashomon_set(fit, delta = bad),
      "delta must be a single nonnegative number"
    )
  }
})


# jaccard_distance()

test_that("pairwise Jaccard distances are correct", {

  expect_equal(jaccard_distance(c(1, 2, 3), c(1, 2, 3)), 0)
  expect_equal(jaccard_distance(c(1, 2), c(3, 4)), 1)
  expect_equal(jaccard_distance(c(1, 2, 3), c(2, 3, 4)), 0.5)
  expect_equal(jaccard_distance(1, c(1, 2, 3)), 2 / 3)

  # Order and repeats are ignored; the distance is symmetric
  expect_equal(jaccard_distance(c(3, 1, 1), c(1, 3)), 0)
  expect_equal(
    jaccard_distance(c(1, 5), c(5, 6, 7)),
    jaccard_distance(c(5, 6, 7), c(1, 5))
  )

  # Names work as well as positions
  expect_equal(jaccard_distance(c("B1_1", "B2_1"), c("B1_2", "B2_1")), 2 / 3)

  # Empty sets
  expect_equal(jaccard_distance(integer(0), integer(0)), 0)
  expect_equal(jaccard_distance(integer(0), c(1, 2)), 1)
})


test_that("distance matrices are symmetric and match pairwise values", {

  models <- list(a = c(1, 4, 7), b = c(2, 4, 7), c = c(3, 5, 8))

  d <- jaccard_distance(models)

  expect_identical(dim(d), c(3L, 3L))
  expect_identical(rownames(d), c("a", "b", "c"))
  expect_true(isSymmetric(d))
  expect_equal(unname(diag(d)), rep(0, 3))

  expect_equal(d["a", "b"], jaccard_distance(c(1, 4, 7), c(2, 4, 7)))
  expect_equal(d["a", "c"], 1)
})


test_that("every matrix entry equals the pairwise distance", {

  # Random sets including empty sets and repeated positions
  sets <- withr::with_seed(1, {
    lapply(1:30, function(i) sample(1:10, sample(0:5, 1), replace = TRUE))
  })

  pairwise <- outer(
    seq_along(sets),
    seq_along(sets),
    Vectorize(function(i, j) jaccard_distance(sets[[i]], sets[[j]]))
  )

  expect_equal(unname(jaccard_distance(sets)), pairwise)

  # Names work the same way, and mixed types are refused
  named <- list(c("x", "y"), c("y", "z"), character(0))
  expect_equal(jaccard_distance(named)[1, 2], 2 / 3)
  expect_equal(jaccard_distance(named)[3, 3], 0)

  expect_error(
    jaccard_distance(list(c(1, 2), c("a", "b"))),
    "positions or both must use names"
  )
})


test_that("distance matrices accept Rashomon sets", {

  rs <- rashomon_set(rashomon_test_fit(), delta = 10)

  d <- jaccard_distance(rs)

  expect_identical(dim(d), c(nrow(rs), nrow(rs)))
  expect_identical(rownames(d), rs$model_key)
  expect_true(isSymmetric(d))
  expect_true(all(d >= 0 & d <= 1))

  expect_equal(
    d[1, 2],
    jaccard_distance(rs$predictor_set[[1]], rs$predictor_set[[2]])
  )
})


test_that("jaccard_distance() validates its inputs", {

  expect_error(jaccard_distance(c(1, NA), c(1, 2)), "missing values")
  expect_error(jaccard_distance(c(1, 2), c("a", "b")), "positions or both must use names")
  expect_error(jaccard_distance(list(c(1, 2), TRUE)), "vector of predictor positions or names")
  expect_error(jaccard_distance(matrix(1:4, 2), c(1, 2)), "vector of predictor positions or names")
  expect_error(jaccard_distance(data.frame(a = 1)), "predictor_set column")
  expect_error(jaccard_distance(5), "Supply two predictor sets")
})
