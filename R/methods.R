
#' Print a SPIDER Search Object
#'
#' Displays a concise overview of a SPIDER model search,
#' including search settings, model counts, and stopping behavior.
#'
#' @param x An object of class "spider".
#' @param ... Additional arguments, currently unused.
#'
#' @return The original SPIDER object, returned invisibly.
#'
#' @export
print.spider <- function(x, ...) {

  # Calculate total model counts
  n_evaluated <- sum(vapply(
    x$group,
    nrow,
    integer(1)
  ))

  n_retained <- sum(lengths(
    x$selected_group
  ))

  # Display the search overview
  cat("SPIDER Model Search\n\n")

  cat("Predictors:          ", x$meta$p, "\n")
  cat("Observations:        ", x$meta$n, "\n")
  cat("Criterion:           ", x$meta$criterion, "\n")
  cat("Retention quantile:  ", x$meta$q, "\n")
  cat("Maximum dimension:   ", x$meta$p_max, "\n")
  cat("Completed depth:     ", x$meta$completed_depth, "\n")

  # Identify the rank-weighted variant
  if (identical(x$meta$variant$method, "rank-weighted")) {
    cat("Sampling:            ",
        paste0("rank-weighted (gamma = ", x$meta$variant$gamma, ")"),
        "\n")
  }

  # Display model counts
  cat("\n")
  cat("Models evaluated:    ", n_evaluated, "\n")
  cat("Models retained:     ", n_retained, "\n")

  # Display stopping information
  cat("\n")
  cat("Stopping reason:", x$meta$stopping_reason, "\n")

  # Report recorded warnings or failed evaluations
  if (length(x$meta$warnings) > 0L) {
    cat("Recorded warnings/errors:",
        length(x$meta$warnings), "\n")
  }

  # Return the original object invisibly
  invisible(x)
}

#' Summarize a SPIDER Search Object
#'
#' Returns dimension-specific model counts, criterion statistics,
#' retention thresholds, and retained model proportions.
#'
#' @param object An object of class "spider".
#' @param ... Additional arguments, currently unused.
#'
#' @return A data frame containing search statistics for each
#'   requested model dimension. Statistics that cannot be calculated
#'   are represented by NA.
#'
#' @export
summary.spider <- function(object, ...) {

  # Establish model dimensions
  dimensions <- seq_along(object$group)

  # Calculate evaluated and retained model counts
  n_evaluated <- vapply(
    object$group,
    nrow,
    integer(1)
  )

  n_retained <- lengths(
    object$selected_group
  )

  # Calculate failed model counts
  n_failed <- vapply(
    object$criteria,
    function(scores) {
      sum(!is.finite(scores))
    },
    integer(1)
  )

  # Calculate the best finite criterion at each dimension
  best_criterion <- vapply(
    object$criteria,
    function(scores) {

      finite_scores <- scores[is.finite(scores)]

      if (length(finite_scores) == 0L) {
        return(NA_real_)
      }

      min(finite_scores)
    },
    numeric(1)
  )

  # Calculate the mean finite criterion at each dimension
  mean_criterion <- vapply(
    object$criteria,
    function(scores) {

      finite_scores <- scores[is.finite(scores)]

      if (length(finite_scores) == 0L) {
        return(NA_real_)
      }

      mean(finite_scores)
    },
    numeric(1)
  )

  # Calculate retained proportions
  retained_proportion <- rep(
    NA_real_,
    length(dimensions)
  )

  evaluated <- n_evaluated > 0L

  retained_proportion[evaluated] <-
    n_retained[evaluated] / n_evaluated[evaluated]

  # Construct and return the summary data frame
  data.frame(
    dimension = dimensions,
    evaluated = n_evaluated,
    retained = n_retained,
    failed = n_failed,
    best_criterion = best_criterion,
    mean_criterion = mean_criterion,
    threshold = object$thresholds,
    retained_proportion = retained_proportion
  )
}

#' Plot a SPIDER Search Object
#'
#' Visualizes criterion distributions or evaluated and retained
#' model counts across model dimensions.
#'
#' @param x An object of class "spider".
#' @param y Currently unused.
#' @param ... Named graphical arguments passed to the corresponding
#'   plotting function. Supplied arguments override default settings.
#'   When no finite criterion values exist, only the plot title
#'   can be customized.
#' @param type Plot type: "criterion" for criterion distributions
#'   or "counts" for evaluated and retained model counts.
#'
#' @return Invisibly returns the plotted data: a list of finite
#'   criterion vectors or a matrix of model counts.
#'
#' @export
plot.spider <- function(
    x,
    y = NULL,
    ...,
    type = c("criterion", "counts")
) {

  # Validate plot type
  type <- match.arg(type)

  # Establish model dimensions
  dimensions <- seq_along(x$group)

  # Collect user-supplied graphical arguments
  user_args <- list(...)

  # Require unique, named graphical arguments
  if (length(user_args) > 0L) {

    if (is.null(names(user_args)) ||
        anyNA(names(user_args)) ||
        any(!nzchar(names(user_args))) ||
        anyDuplicated(names(user_args))) {

      stop("Graphical arguments must have unique names.")
    }
  }

  # Internal helper for overriding default plot arguments
  merge_args <- function(defaults) {

    if (length(user_args) > 0L) {
      defaults[names(user_args)] <- user_args
    }

    defaults
  }

  # 1. Criterion distributions
  if (type == "criterion") {

    # Exclude failed model evaluations
    finite_scores <- lapply(
      x$criteria,
      function(scores) {
        scores[is.finite(scores)]
      }
    )

    # Establish default graphical arguments
    plot_args <- merge_args(list(
      names = dimensions,
      main = "Criterion Distribution by Dimension",
      xlab = "Model Dimension",
      ylab = "Criterion Value",
      col = "lightblue"
    ))

    # Handle searches without finite criterion values
    if (sum(lengths(finite_scores)) == 0L) {

      graphics::plot.new()

      graphics::title(
        main = plot_args$main
      )

      graphics::text(
        0.5, 0.5,
        "No finite criterion values available."
      )

    } else {

      # Construct the criterion plot
      do.call(
        graphics::boxplot,
        c(list(finite_scores), plot_args)
      )
    }

    return(invisible(finite_scores))
  }

  # 2. Evaluated and retained model counts

  # Reuse the summary method
  search_summary <- summary(x)

  # Construct a matrix of model counts
  model_counts <- rbind(
    Evaluated = search_summary$evaluated,
    Retained = search_summary$retained
  )

  colnames(model_counts) <- dimensions

  # Establish default graphical arguments
  plot_args <- merge_args(list(
    beside = TRUE,
    names.arg = dimensions,
    main = "Model Counts by Dimension",
    xlab = "Model Dimension",
    ylab = "Number of Models",
    col = c("steelblue", "lightblue"),
    ylim = c(0, max(model_counts) * 1.25),
    legend.text = TRUE,
    args.legend = list(
      x = "topright",
      bty = "n"
    )
  ))

  # Construct the model counts plot
  do.call(
    graphics::barplot,
    c(list(model_counts), plot_args)
  )

  invisible(model_counts)
}

#' Extract Evaluated SPIDER Models
#'
#' Converts a SPIDER search object into a tidy data frame
#' containing one row per evaluated model.
#'
#' @param object An object of class "spider".
#'
#' @return A data frame containing model dimension, predictor
#'   positions, predictor names, criterion value, selected
#'   status, and a canonical model key. Predictor positions
#'   are stored in a list-column.
#'
#' @examples
#' set.seed(123)
#' X <- matrix(rnorm(100), nrow = 20, ncol = 5)
#' y <- rnorm(20)
#'
#' result <- spider(y, X, p_max = 3, q = 0.5)
#' extract_models(result)
#'
#' @export
extract_models <- function(object) {

  # Validate the supplied object
  if (!inherits(object, "spider")) {
    stop("object must be of class 'spider'.")
  }

  # Construct a model table for each dimension
  model_tables <- lapply(
    seq_along(object$group),
    function(d) {

      # Extract the evaluated candidate models
      models <- object$group[[d]]

      n_models <- nrow(models)

      # Extract predictor positions for each model
      predictor_sets <- lapply(
        seq_len(n_models),
        function(i) {
          as.integer(models[i, , drop = FALSE])
        }
      )

      # Construct readable predictor names
      predictor_names <- vapply(
        predictor_sets,
        function(indices) {
          paste(
            object$meta$predictor_names[indices],
            collapse = ", "
          )
        },
        character(1)
      )

      # Construct canonical model keys
      model_keys <- vapply(
        predictor_sets,
        function(indices) {
          paste(indices, collapse = ",")
        },
        character(1)
      )

      # Identify retained model rows
      selected <- seq_len(n_models) %in%
        object$selected_group[[d]]

      # Construct the dimension-specific data frame
      data.frame(
        dimension = rep(d, n_models),
        predictor_set = I(predictor_sets),
        predictor_names = predictor_names,
        criterion = object$criteria[[d]],
        selected = selected,
        model_key = model_keys,
        stringsAsFactors = FALSE
      )
    }
  )

  # Combine dimension-specific model tables
  model_table <- do.call(rbind, model_tables)

  # Reset row names
  rownames(model_table) <- NULL

  return(model_table)
}

