
# Generate reproducible objects for method testing
make_method_results <- function() {

  dat <- withr::with_seed(123, {

    X <- matrix(rnorm(100), nrow = 20, ncol = 5)
    y <- rnorm(20)

    list(X = X, y = y)
  })

  list(
    standard = spider(
      dat$y, dat$X,
      p_max = 3,
      q = 0.5,
      m = 10
    ),

    early = spider(
      dat$y, dat$X,
      p_max = 3,
      q = 0.1,
      m = 10
    ),

    failed = spider(
      dat$y, dat$X,
      p_max = 3,
      q = 0.5,
      eval_func = function(fit) Inf
    ),

    single = spider(
      dat$y, dat$X,
      p_max = 1,
      q = 0.5
    )
  )
}


# Test print.spider()

test_that("print reports search information and returns the object", {

  results <- make_method_results()

  expect_output(
    print(results$standard),
    "SPIDER Model Search"
  )

  expect_output(
    print(results$standard),
    "Models evaluated:[[:space:]]+9"
  )

  expect_output(
    print(results$standard),
    "Models retained:[[:space:]]+6"
  )

  expect_output(
    print(results$early),
    "No eligible child models"
  )

  expect_output(
    print(results$failed),
    "Recorded warnings/errors:[[:space:]]+5"
  )

  # Check the invisible return value
  utils::capture.output(
    printed <- withVisible(print(results$standard))
  )

  expect_identical(
    printed$value,
    results$standard
  )

  expect_false(printed$visible)
})


# Test summary.spider()

test_that("summary returns correct dimension-specific statistics", {

  results <- make_method_results()

  search_summary <- summary(results$standard)

  expect_s3_class(search_summary, "data.frame")

  expect_equal(dim(search_summary), c(3L, 8L))

  expect_identical(
    search_summary$evaluated,
    c(5L, 3L, 1L)
  )

  expect_identical(
    search_summary$retained,
    c(3L, 2L, 1L)
  )

  expect_identical(
    search_summary$failed,
    c(0L, 0L, 0L)
  )

  expect_equal(
    search_summary$best_criterion,
    vapply(results$standard$criteria, min, numeric(1))
  )

  expect_equal(
    search_summary$mean_criterion,
    vapply(results$standard$criteria, mean, numeric(1))
  )

  expect_identical(
    search_summary$threshold,
    results$standard$thresholds
  )

  expect_equal(
    search_summary$retained_proportion,
    c(3/5, 2/3, 1)
  )
})


test_that("summary handles empty and failed dimensions", {

  results <- make_method_results()

  early_summary <- summary(results$early)

  expect_identical(
    early_summary$evaluated,
    c(5L, 0L, 0L)
  )

  expect_identical(
    early_summary$retained,
    c(1L, 0L, 0L)
  )

  expect_true(all(
    is.na(early_summary$best_criterion[2:3])
  ))

  expect_true(all(
    is.na(early_summary$retained_proportion[2:3])
  ))

  failed_summary <- summary(results$failed)

  expect_identical(
    failed_summary$failed,
    c(5L, 0L, 0L)
  )

  expect_true(all(
    is.na(failed_summary$best_criterion)
  ))

  expect_equal(
    failed_summary$retained_proportion[1],
    0
  )

  expect_equal(
    dim(summary(results$single)),
    c(1L, 8L)
  )
})


# Test plot.spider()

test_that("plot returns correct data and handles edge cases", {

  results <- make_method_results()

  # Open a temporary graphics device without creating a file
  grDevices::pdf(file = NULL)

  tryCatch({

    # Verify criterion distributions
    criterion_data <- withVisible(
      plot(results$standard, type = "criterion")
    )

    expect_identical(
      criterion_data$value,
      results$standard$criteria
    )

    expect_false(criterion_data$visible)

    # Verify model counts
    counts_data <- withVisible(
      plot(results$standard, type = "counts")
    )

    expect_identical(
      unname(counts_data$value),
      rbind(
        c(5L, 3L, 1L),
        c(3L, 2L, 1L)
      )
    )

    expect_false(counts_data$visible)

    # Verify early stopping
    early_counts <- plot(
      results$early,
      type = "counts"
    )

    expect_identical(
      unname(early_counts),
      rbind(
        c(5L, 0L, 0L),
        c(1L, 0L, 0L)
      )
    )

    early_criteria <- plot(
      results$early,
      type = "criterion"
    )

    expect_equal(
      lengths(early_criteria),
      c(5L, 0L, 0L)
    )

    # Verify completely failed evaluations
    failed_criteria <- plot(
      results$failed,
      type = "criterion"
    )

    expect_equal(
      lengths(failed_criteria),
      c(0L, 0L, 0L)
    )

    failed_counts <- plot(
      results$failed,
      type = "counts"
    )

    expect_identical(
      unname(failed_counts),
      rbind(
        c(5L, 0L, 0L),
        c(0L, 0L, 0L)
      )
    )

    # Verify single-dimension plots
    expect_length(
      plot(results$single, type = "criterion"),
      1
    )

    expect_equal(
      dim(plot(results$single, type = "counts")),
      c(2L, 1L)
    )

    # Verify custom graphical arguments
    custom_criteria <- plot(
      results$standard,
      type = "criterion",
      main = "Custom Title",
      col = "darkgreen"
    )

    expect_identical(
      custom_criteria,
      results$standard$criteria
    )

    custom_counts <- plot(
      results$standard,
      type = "counts",
      main = "Custom Counts",
      col = c("red", "gray")
    )

    expect_identical(
      custom_counts,
      counts_data$value
    )

    # Verify invalid plot types
    expect_error(
      plot(results$standard, type = "invalid"),
      "criterion"
    )

  }, finally = {

    grDevices::dev.off()
  })
})


# Test extract_models()

test_that("model extraction preserves the evaluated models", {

  results <- make_method_results()

  models <- extract_models(results$standard)

  expect_s3_class(models, "data.frame")

  expect_equal(dim(models), c(9L, 6L))

  expect_equal(sum(models$selected), 6L)

  expect_identical(
    models$dimension,
    c(rep(1L, 5), rep(2L, 3), 3L)
  )

  expect_identical(
    models$criterion,
    unlist(
      results$standard$criteria,
      use.names = FALSE
    )
  )

  expect_identical(
    models$model_key,
    c(
      "1", "2", "3", "4", "5",
      "1,2", "1,5", "2,5", "1,2,5"
    )
  )

  expect_identical(
    models$model_key[models$selected],
    c("1", "2", "5", "1,5", "2,5", "1,2,5")
  )

  expect_equal(anyDuplicated(models$model_key), 0L)

  expect_true(is.list(models$predictor_set))

  expect_identical(
    models$predictor_set[[9]],
    c(1L, 2L, 5L)
  )
})


test_that("model extraction handles unsuccessful and small searches", {

  results <- make_method_results()

  early_models <- extract_models(results$early)

  expect_equal(dim(early_models), c(5L, 6L))

  expect_equal(sum(early_models$selected), 1L)

  expect_identical(
    unique(early_models$dimension),
    1L
  )

  failed_models <- extract_models(results$failed)

  expect_equal(nrow(failed_models), 5L)

  expect_true(all(
    is.infinite(failed_models$criterion)
  ))

  expect_equal(sum(failed_models$selected), 0L)

  single_models <- extract_models(results$single)

  expect_equal(dim(single_models), c(5L, 6L))

  expect_equal(sum(single_models$selected), 3L)

  expect_error(
    extract_models(list()),
    "object must be of class"
  )
})
