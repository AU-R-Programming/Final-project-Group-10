#' Rank-Weighted SPIDER Model Search
#'
#' Extends baseline SPIDER by favoring candidates generated
#' from stronger retained parent models during capped sampling.
#'
#' @inheritParams spider
#' @param gamma Nonnegative numeric weighting exponent.
#'   Zero reproduces uniform sampling. Larger values favor
#'   candidates with better parent criterion ranks.
#'
#' @details
#' Each unique candidate receives the best criterion value
#' among its retained parents as a preliminary score.
#' Candidates are ranked using average ranks for ties.
#' Rank-based sampling is performed without replacement.
#' Extremely small relative weights are bounded below by
#' 1e-12 for numerical stability.
#'
#' @return An object of class "spider" containing the baseline
#'   components and model_weights, a list of sampling weights
#'   aligned with evaluated candidate rows. Weights refer to
#'   the complete candidate pool before sampling, so stored
#'   weights need not sum to one after sampling.
#'
#' @examples
#' dat <- simulate_spider_data()
#' result <- spider_weighted(
#'   dat$y, dat$X, p_max = 3, q = 0.8,
#'   m = 20, gamma = 1
#' )
#' summary(result)
#'
#' @export
spider_weighted <- function(
    y,
    X,
    p_max,
    q,
    m = NULL,
    family = "gaussian",
    eval_func = stats::AIC,
    seed = 123,
    quantile_type = 1,
    gamma = 1
) {

  # 1. Validate inputs

  # Validate response vector
  if (!is.numeric(y) || is.complex(y) || !is.null(dim(y))) {
    stop("y must be a numeric response vector.")
  }

  # Validate predictor matrix
  if (!is.matrix(X) || !is.numeric(X) || is.complex(X)) {
    stop("X must be a numeric predictor matrix.")
  }

  # Validate dimensions
  if (nrow(X) == 0 || ncol(X) == 0) {
    stop("X must contain observations and predictors.")
  }

  if (length(y) != nrow(X)) {
    stop("The length of y must equal the number of rows in X.")
  }

  # Reject missing and nonfinite observations
  if (any(!is.finite(y)) || any(!is.finite(X))) {
    stop("X and y must not contain missing or nonfinite values.")
  }

  # Identify the number of observations and predictors
  n <- nrow(X)
  p <- ncol(X)

  # Helper for validating scalar numeric arguments
  is_scalar_numeric <- function(x) {
    is.numeric(x) &&
      !is.complex(x) &&
      length(x) == 1 &&
      is.finite(x)
  }

  # Validate maximum model dimension
  if (!is_scalar_numeric(p_max) ||
      p_max != floor(p_max) ||
      p_max < 1 || p_max > p) {
    stop("p_max must be an integer between 1 and ncol(X).")
  }

  # Validate retention quantile
  if (!is_scalar_numeric(q) || q <= 0 || q > 1) {
    stop("q must be a numeric value in (0, 1].")
  }

  # Validate candidate cap
  if (is.null(m)) {
    m <- Inf
  } else if (!is_scalar_numeric(m) ||
             m != floor(m) || m < 1) {
    stop("m must be a positive integer or NULL.")
  }

  # Validate regression family
  if (!identical(family, "gaussian")) {
    stop("Only the gaussian family is currently supported.")
  }

  # Validate evaluation function
  if (!is.function(eval_func)) {
    stop("eval_func must be a function.")
  }

  # Validate random seed
  if (!is_scalar_numeric(seed) ||
      seed != floor(seed) ||
      seed < 0 || seed > .Machine$integer.max) {
    stop("seed must be a nonnegative integer within R's integer range.")
  }

  # Validate quantile type
  if (!is_scalar_numeric(quantile_type) ||
      quantile_type != floor(quantile_type) ||
      quantile_type < 1 || quantile_type > 9) {
    stop("quantile_type must be an integer between 1 and 9.")
  }

  # Assign names to unnamed predictors
  if (is.null(colnames(X))) {
    colnames(X) <- paste0("X", seq_len(p))
  }

  # Record the evaluation function supplied by the user
  criterion_label <- paste(
    deparse(substitute(eval_func)),
    collapse = " "
  )

  if (!is_scalar_numeric(gamma) || gamma < 0) {
    stop("gamma must be a finite nonnegative numeric scalar.")
  }

  # Execute the search with a temporary random seed
  withr::with_seed(seed, {

    # 2. Initialize data structures

    # Initialize candidate model matrices
    group <- lapply(seq_len(p_max), function(d) {
      matrix(integer(0), nrow = 0, ncol = d)
    })

    # Initialize aligned criterion vectors
    criteria <- rep(list(numeric(0)), p_max)

    # Initialize retained model row indices
    selected_group <- rep(list(integer(0)), p_max)

    # Initialize predictor screening pool
    id_screening <- integer(0)

    # Initialize dimension-specific retention thresholds
    thresholds <- rep(NA_real_, p_max)

    # Initialize search tracking variables
    completed_depth <- 0L
    stopping_reason <- NA_character_
    fit_warnings <- character(0)

    model_weights <- rep(list(numeric(0)), p_max)

    # 3. Evaluate singleton models

    # Store all singleton predictor subsets
    group[[1]] <- matrix(seq_len(p), ncol = 1)
    model_weights[[1]] <- rep(1 / p, p)

    # Preallocate singleton criterion values
    criteria[[1]] <- rep(NA_real_, p)

    # Fit and score every singleton model
    for (j in seq_len(p)) {

      model_result <- score_model(
        y = y,
        X = X,
        subset = group[[1]][j, ],
        eval_func = eval_func
      )

      # Store the criterion value
      criteria[[1]][j] <- model_result$criterion

      # Record any model evaluation failures
      if (length(model_result$warning) > 0) {
        fit_warnings <- c(
          fit_warnings,
          paste0(
            "Dimension 1, predictor ", j, ": ",
            model_result$warning
          )
        )
      }
    }

    # 4. Establish the screening pool

    # Identify finite singleton criterion values
    finite_scores <- is.finite(criteria[[1]])

    # Establish the screening pool
    if (any(finite_scores)) {

      # Calculate the empirical retention threshold
      thresholds[1] <- stats::quantile(
        criteria[[1]][finite_scores],
        probs = q,
        type = quantile_type,
        names = FALSE
      )

      # Identify retained singleton model rows
      selected_group[[1]] <- which(
        finite_scores &
          criteria[[1]] <= thresholds[1]
      )

      # Store screened predictor positions
      id_screening <- group[[1]][selected_group[[1]], 1]

    } else {

      # Stop further growth if every singleton evaluation failed
      stopping_reason <- "No finite singleton criterion values."
    }

    # Record completion of singleton evaluation
    completed_depth <- 1L

    # 5-6. Iteratively grow, evaluate, and retain models
    if (p_max >= 2L && is.na(stopping_reason)) {

      for (d in seq.int(2L, p_max)) {

        # Retrieve retained parents
        parents <- group[[d - 1L]][
          selected_group[[d - 1L]],
          ,
          drop = FALSE
        ]

        # Stop if no retained parents remain
        if (nrow(parents) == 0L) {
          stopping_reason <- "No retained parent models."
          break
        }

        # Generate canonical, unique candidate models
        candidates <- generate_candidates(
          parents,
          id_screening
        )

        # Stop if no eligible children remain
        if (nrow(candidates) == 0L) {
          stopping_reason <- "No eligible child models."
          break
        }

        # Apply the candidate cap
        # Obtain the criterion values of retained parents
        parent_scores <- criteria[[d - 1L]][
          selected_group[[d - 1L]]
        ]

        # Establish weights for the unique candidate pool
        weights <- rank_candidate_weights(
          candidates,
          parents,
          parent_scores,
          gamma
        )

        n_candidates <- nrow(candidates)

        # Apply the candidate cap
        if (n_candidates > m) {

          if (gamma == 0) {

            sampled_rows <- sample.int(
              n_candidates, m,
              replace = FALSE
            )

          } else {

            sampled_rows <- sample.int(
              n_candidates, m,
              replace = FALSE,
              prob = weights
            )
          }

        } else {

          sampled_rows <- seq_len(n_candidates)

          # No preferential sampling is required
          weights <- rep(1 / n_candidates, n_candidates)
        }

        # Preserve alignment between candidates and weights
        candidates <- candidates[
          sampled_rows, , drop = FALSE
        ]

        model_weights[[d]] <- weights[sampled_rows]

        # Store candidate models
        group[[d]] <- candidates

        # Preallocate criterion values
        criteria[[d]] <- rep(
          NA_real_,
          nrow(candidates)
        )

        # Fit and score every stored candidate
        for (i in seq_len(nrow(candidates))) {

          model_result <- score_model(
            y = y,
            X = X,
            subset = candidates[i, ],
            eval_func = eval_func
          )

          # Store the aligned criterion value
          criteria[[d]][i] <- model_result$criterion

          # Record model evaluation failures
          if (length(model_result$warning) > 0) {

            fit_warnings <- c(
              fit_warnings,
              paste0(
                "Dimension ", d,
                ", model ", i, ": ",
                model_result$warning
              )
            )
          }
        }

        # Record completion of candidate evaluation
        completed_depth <- d

        # Identify finite criterion values
        finite_scores <- is.finite(criteria[[d]])

        # Stop if every candidate evaluation failed
        if (!any(finite_scores)) {
          stopping_reason <- paste0(
            "No finite criterion values at dimension ", d, "."
          )
          break
        }

        # Calculate dimension-specific retention threshold
        thresholds[d] <- stats::quantile(
          criteria[[d]][finite_scores],
          probs = q,
          type = quantile_type,
          names = FALSE
        )

        # Retain models satisfying the threshold
        selected_group[[d]] <- which(
          finite_scores &
            criteria[[d]] <= thresholds[d]
        )

        # Stop if no models are retained
        if (length(selected_group[[d]]) == 0L) {
          stopping_reason <- "No models retained."
          break
        }
      }
    }

    # 7. Handle stopping conditions

    # Record successful completion if no early stop occurred
    if (is.na(stopping_reason)) {
      stopping_reason <- "Maximum model dimension reached."
    }

    # 8. Return the SPIDER object

    # Construct metadata
    meta <- list(
      n = n,
      p = p,
      p_max = p_max,
      q = q,
      m = m,
      family = family,
      criterion = criterion_label,
      quantile_type = quantile_type,
      seed = seed,
      rng_kind = RNGkind(),
      predictor_names = colnames(X),
      completed_depth = completed_depth,
      stopping_reason = stopping_reason,
      warnings = fit_warnings,
      r_version = R.version.string,
      package_version = if (isNamespace(environment(spider))) {
        as.character(getNamespaceVersion(environment(spider)))
      } else {
        NA_character_
      }
    )

    meta$variant <- "rank-weighted"
    meta$gamma <- gamma
    meta$weighting_rule <- "Best retained parent criterion rank"

    # Construct the final S3 object
    structure(
      list(
        group = group,
        criteria = criteria,
        selected_group = selected_group,
        id_screening = id_screening,
        thresholds = thresholds,
        model_weights = model_weights,
        meta = meta
      ),
      class = "spider"
    )

  })
}

# Internal helper for rank-based candidate weights
rank_candidate_weights <- function(
    candidates,
    parents,
    parent_scores,
    gamma
) {

  # Construct canonical keys for retained parents
  parent_keys <- apply(
    parents, 1,
    function(indices) {
      paste(indices, collapse = ",")
    }
  )

  # Identify the best retained parent of each candidate
  preliminary_scores <- vapply(
    seq_len(nrow(candidates)),
    function(i) {

      child <- candidates[i, ]

      possible_parents <- vapply(
        seq_along(child),
        function(j) {
          paste(child[-j], collapse = ",")
        },
        character(1)
      )

      matched <- match(
        possible_parents,
        parent_keys,
        nomatch = 0L
      )

      min(parent_scores[matched])
    },
    numeric(1)
  )

  # Rank candidates, treating ties equally
  candidate_ranks <- rank(
    preliminary_scores,
    ties.method = "average"
  )

  # Compute numerically bounded relative weights
  log_weights <- -gamma * (
    log(candidate_ranks) -
      min(log(candidate_ranks))
  )

  weights <- exp(
    pmax(log_weights, log(1e-12))
  )

  # Normalize across the complete candidate pool
  weights / sum(weights)
}
