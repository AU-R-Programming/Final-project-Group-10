
# Generate a reproducible dataset for invariant testing
make_invariant_data <- function() {

  withr::with_seed(123, {

    X <- matrix(rnorm(100), nrow = 20, ncol = 5)
    y <- rnorm(20)

    list(X = X, y = y)
  })
}


# Invariants 1-2: Matrix dimensions and criterion alignment

test_that("candidate matrices and criterion vectors remain aligned", {

  dat <- make_invariant_data()

  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.5,
    m = 10
  )

  for (d in seq_along(result$group)) {

    models <- result$group[[d]]
    scores <- result$criteria[[d]]

    expect_true(is.matrix(models))

    expect_equal(ncol(models), d)

    expect_equal(length(scores), nrow(models))
  }
})


# Invariants 3-4: Canonical ordering and candidate uniqueness

test_that("candidate subsets are canonical and unique", {

  dat <- make_invariant_data()

  result <- spider(
    dat$y, dat$X,
    p_max = 4,
    q = 1,
    m = 10
  )

  for (d in seq_along(result$group)) {

    models <- result$group[[d]]

    # Check every candidate row
    for (i in seq_len(nrow(models))) {

      indices <- models[i, ]

      expect_true(all(diff(indices) > 0))

      expect_true(all(
        indices %in% seq_len(ncol(dat$X))
      ))
    }

    # Check for duplicate candidate subsets
    expect_equal(anyDuplicated(models, MARGIN = 1), 0L)
  }
})


# Invariants 5-6: Valid selection indices and thresholds

test_that("retained models satisfy the selection rule", {

  dat <- make_invariant_data()

  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.5,
    m = 10
  )

  for (d in seq_along(result$group)) {

    models <- result$group[[d]]
    scores <- result$criteria[[d]]
    selected <- result$selected_group[[d]]
    threshold <- result$thresholds[d]

    # Verify valid retained row indices
    expect_true(all(
      selected %in% seq_len(nrow(models))
    ))

    # Verify selected scores are finite
    expect_true(all(
      is.finite(scores[selected])
    ))

    # Verify threshold satisfaction
    expect_true(all(
      scores[selected] <= threshold
    ))

    # Verify that every eligible model is retained
    expected_selected <- which(
      is.finite(scores) & scores <= threshold
    )

    expect_identical(selected, expected_selected)
  }
})


# Invariant 7: Retained parent relationships

test_that("every higher-dimensional model has a retained parent", {

  dat <- make_invariant_data()

  result <- spider(
    dat$y, dat$X,
    p_max = 4,
    q = 0.8,
    m = 10
  )

  for (d in seq.int(2L, length(result$group))) {

    children <- result$group[[d]]

    parents <- result$group[[d - 1L]][
      result$selected_group[[d - 1L]],
      ,
      drop = FALSE
    ]

    for (i in seq_len(nrow(children))) {

      child <- children[i, ]

      valid_parents <- vapply(
        seq_len(nrow(parents)),
        function(j) {

          parent <- parents[j, ]

          all(parent %in% child)
        },
        logical(1)
      )

      expect_true(any(valid_parents))

      # All child predictors must belong to the screening pool
      expect_true(all(
        child %in% result$id_screening
      ))
    }
  }
})
