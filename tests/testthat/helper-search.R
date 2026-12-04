
# Shared helpers for the baseline snapshot and variant tests.
# testthat sources helper-*.R files before running any test file.

# Fixed search in which m = 8 forces candidate sampling. Extra
# arguments (for example gamma) are passed on to spider().
baseline_snapshot_search <- function(...) {

  dat <- withr::with_seed(2026, {

    X <- matrix(stats::rnorm(100 * 10), nrow = 100, ncol = 10)
    y <- X[, 1] + 0.5 * X[, 2] + stats::rnorm(100)

    list(X = X, y = y)
  })

  spider(dat$y, dat$X, p_max = 4, q = 0.5, m = 8, seed = 42, ...)
}

# The parts of a spider object produced by the search itself
search_results <- function(result) {

  list(
    group = result$group,
    criteria = result$criteria,
    selected_group = result$selected_group,
    id_screening = result$id_screening,
    thresholds = result$thresholds,
    completed_depth = result$meta$completed_depth,
    stopping_reason = result$meta$stopping_reason
  )
}

# Check the SPIDER object contract for any search result
expect_spider_contract <- function(result) {

  m <- result$meta$m

  for (d in seq_along(result$group)) {

    models <- result$group[[d]]
    scores <- result$criteria[[d]]
    selected <- result$selected_group[[d]]

    # Shape and alignment
    expect_true(is.matrix(models))
    expect_identical(ncol(models), d)
    expect_length(scores, nrow(models))

    if (nrow(models) == 0L) {
      expect_length(selected, 0)
      next
    }

    # Canonical, unique rows
    if (d > 1L) {
      expect_true(all(apply(models, 1, function(row) all(diff(row) > 0))))
      expect_equal(anyDuplicated(models), 0)
      expect_lte(nrow(models), m)
    }

    # Retention follows the threshold rule exactly
    if (is.na(result$thresholds[d])) {
      expect_length(selected, 0)
    } else {
      expect_identical(
        selected,
        which(is.finite(scores) & scores <= result$thresholds[d])
      )
    }

    # Every model has a retained parent one dimension down
    if (d > 1L) {

      parents <- result$group[[d - 1L]][
        result$selected_group[[d - 1L]], , drop = FALSE
      ]
      parent_keys <- apply(parents, 1, paste, collapse = ",")

      has_parent <- apply(models, 1, function(child) {
        any(vapply(
          seq_along(child),
          function(k) paste(child[-k], collapse = ",") %in% parent_keys,
          logical(1)
        ))
      })

      expect_true(all(has_parent))
    }
  }
}
