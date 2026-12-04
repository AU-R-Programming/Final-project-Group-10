
#' SPIDER Model Search Algorithm
#'
#' Performs a dimension-by-dimension search for alternative sparse
#' Gaussian regression models using predictor screening, candidate
#' generation, and quantile-based model retention.
#'
#' @param y Numeric response vector.
#' @param X Numeric predictor matrix with observations in rows and
#'   predictors in columns.
#' @param p_max Maximum model dimension to evaluate.
#' @param q Retention quantile in the interval (0, 1].
#' @param m Maximum number of distinct candidates evaluated per
#'   dimension after singleton screening. NULL specifies no cap.
#' @param family Regression family. Currently only "gaussian"
#'   is supported.
#' @param eval_func Function applied to a fitted regression model
#'   to produce a numeric scalar criterion. Smaller values are better.
#'   Defaults to AIC.
#' @param seed Nonnegative integer seed for reproducible sampling.
#' @param quantile_type Integer specifying the quantile calculation
#'   method, from 1 to 9. Defaults to type 1.
#' @param gamma Nonnegative strength of rank weighting for the
#'   Rank-weighted SPIDER variant. The default, 0, gives baseline
#'   SPIDER with uniform candidate sampling. See the
#'   "Rank-weighted variant" section.
#'
#' @details
#' All singleton models are evaluated before establishing the
#' predictor screening pool. Retained models are subsequently
#' expanded using eligible screened predictors.
#'
#' Candidate subsets are sorted and deduplicated before applying
#' the candidate cap. Models are retained when their finite
#' criterion values are at or below the dimension-specific
#' quantile threshold. All ties at the threshold are retained.
#'
#' Missing and nonfinite input observations are not permitted.
#' Failed model evaluations receive an infinite criterion value
#' and are excluded from retention without removing their
#' corresponding candidate rows.
#'
#' Model fitting and evaluation warnings are recorded in the
#' returned metadata. Random sampling is conducted within a
#' temporary seed scope to preserve the user's external RNG state.
#'
#' @section Rank-weighted variant:
#' When `gamma > 0` and more than `m` candidates are available at a
#' dimension, the `m` candidates are drawn with unequal probabilities
#' instead of uniformly. A candidate's own criterion is unknown until
#' it is fitted, so each candidate is scored by its best parent: the
#' smallest criterion among the retained models of the previous
#' dimension that it extends by one predictor.
#'
#' The `K` available candidates are ranked by this score (rank 1 is
#' best; tied scores share their average rank). Ranks are rescaled to
#' `u = (rank - 1) / (K - 1)`, which lies between 0 and 1, and `m`
#' candidates are drawn without replacement with weights proportional
#' to `exp(-gamma * u)`. Draws are sequential, so each draw is
#' proportional to the weights of the candidates not yet drawn.
#'
#' `gamma = 0` gives equal weights. Increasing `gamma` moves sampling
#' toward the children of the best parents and approaches a greedy
#' search: the best-ranked candidate is at most `exp(gamma)` times as
#' likely as the worst to be drawn first (exactly `exp(gamma)` when
#' neither is tied). Because the weights use ranks
#' rather than raw criterion values, they do not depend on the scale
#' of the criterion.
#'
#' With `gamma = 0` the baseline sampler is used, so the results are
#' identical to baseline SPIDER for the same seed. Dimensions with at
#' most `m` available candidates are evaluated in full and are not
#' affected by `gamma`.
#'
#' @return An object of class "spider" containing:
#' \itemize{
#'   \item group: Candidate model matrices by dimension.
#'   \item criteria: Aligned criterion values by dimension.
#'   \item selected_group: Retained model row indices.
#'   \item id_screening: Screened predictor positions.
#'   \item thresholds: Dimension-specific retention thresholds.
#'   \item meta: Search settings, predictor names, completed depth,
#'     stopping reason, warnings, and reproducibility information.
#'     `meta$variant` records the sampling method ("baseline" or
#'     "rank-weighted"), `gamma`, the pre-fit score used for ranking,
#'     and the dimensions where rank-weighted sampling occurred.
#' }
#'
#' @examples
#' set.seed(123)
#' X <- matrix(rnorm(100), nrow = 20, ncol = 5)
#' y <- rnorm(20)
#'
#' result <- spider(y, X, p_max = 3, q = 0.5, m = 10)
#' result$group
#' result$criteria
#'
#' # Rank-weighted variant: m = 2 forces sampling at dimension 2
#' variant <- spider(y, X, p_max = 3, q = 0.5, m = 2, gamma = 2)
#' variant$meta$variant
#'
#' @export

spider <- function(
    y,
    X,
    p_max,
    q,
    m = NULL,
    family = "gaussian",
    eval_func = stats::AIC,
    seed = 123,
    quantile_type = 1,
    gamma = 0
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

  # Validate rank-weighting strength
  if (!is_scalar_numeric(gamma) || gamma < 0) {
    stop("gamma must be a single nonnegative finite number.")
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
  weighted_dimensions <- integer(0)

  # 3. Evaluate singleton models

  # Store all singleton predictor subsets
  group[[1]] <- matrix(seq_len(p), ncol = 1)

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

      # Apply the candidate cap. The variant replaces uniform
      # sampling only when sampling is needed and gamma > 0.
      if (gamma > 0 && nrow(candidates) > m) {

        # Score each candidate by its best retained parent
        prefit_scores <- candidate_parent_scores(
          candidates,
          parents,
          criteria[[d - 1L]][selected_group[[d - 1L]]]
        )

        candidates <- sample_candidates_ranked(
          candidates,
          m,
          prefit_scores,
          gamma
        )

        weighted_dimensions <- c(weighted_dimensions, as.integer(d))

      } else {

        candidates <- sample_candidates(candidates, m)
      }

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
    variant = list(
      method = if (gamma > 0) "rank-weighted" else "baseline",
      gamma = gamma,
      pre_fit_score = if (gamma > 0) {
        "minimum criterion among retained parents"
      } else {
        NA_character_
      },
      weighted_dimensions = weighted_dimensions
    ),
    r_version = R.version.string,
    package_version = if (isNamespace(environment(spider))) {
      as.character(getNamespaceVersion(environment(spider)))
    } else {
      NA_character_
    }
  )

  # Construct the final S3 object
  structure(
    list(
      group = group,
      criteria = criteria,
      selected_group = selected_group,
      id_screening = id_screening,
      thresholds = thresholds,
      meta = meta
    ),
    class = "spider"
  )

  })
}


# Internal function for fitting and scoring a candidate model
score_model <- function(y, X, subset, eval_func) {

  # Initialize warning storage
  model_warnings <- character(0)

  # Fit and evaluate the candidate model
  score <- tryCatch({

    withCallingHandlers({

      # Extract the selected predictors
      predictors <- X[, subset, drop = FALSE]

      # Establish valid predictor names
      predictor_names <- colnames(predictors)

      if (is.null(predictor_names)) {
        predictor_names <- paste0("X", subset)
      }

      # Prevent conflicts with the response variable
      colnames(predictors) <- make.names(
        c("y", predictor_names),
        unique = TRUE
      )[-1L]

      # Construct the regression dataset
      model_data <- data.frame(
        y = y,
        predictors
      )

      # Fit the Gaussian linear regression
      fit <- stats::lm(y ~ ., data = model_data)

      # Evaluate the fitted model
      criterion <- eval_func(fit)

      # Reject invalid criterion values
      if (!is.numeric(criterion) ||
          is.complex(criterion) ||
          length(criterion) != 1 ||
          !is.finite(criterion)) {
        stop("Model criterion must be a finite numeric scalar.")
      }

      as.numeric(criterion)

    }, warning = function(w) {

      # Record and suppress ordinary warnings
      model_warnings <<- c(
        model_warnings,
        conditionMessage(w)
      )

      invokeRestart("muffleWarning")
    })

  }, error = function(e) {

    # Record failed model evaluations
    model_warnings <<- c(
      model_warnings,
      conditionMessage(e)
    )

    Inf
  })

  return(list(
    criterion = score,
    warning = model_warnings
  ))
}

# Internal function for generating unique candidate models
generate_candidates <- function(parents, id_screening) {

  # Determine the dimension of the child models
  d <- ncol(parents) + 1L

  # Initialize an empty list of child models
  children <- list()

  # Iterate through retained parent models
  for (i in seq_len(nrow(parents))) {

    parent <- parents[i, , drop = FALSE]

    # Identify screened predictors not already in the parent
    addable <- setdiff(id_screening, parent)

    # Generate one child for each eligible predictor
    for (j in addable) {

      # Construct a canonical predictor subset
      child <- sort(c(parent, j))

      # Store the child model
      children[[length(children) + 1L]] <- child
    }
  }

  # Return an empty matrix if no children were generated
  if (length(children) == 0L) {
    return(matrix(integer(0), nrow = 0, ncol = d))
  }

  # Combine child models into a matrix
  candidates <- do.call(rbind, children)

  # Remove duplicate predictor subsets
  candidates <- unique(candidates)

  return(candidates)
}

# Internal function for applying the candidate cap
sample_candidates <- function(candidates, m) {

  # Determine the number of available candidates
  n_candidates <- nrow(candidates)

  # Sample only when the candidate cap is exceeded
  if (n_candidates > m) {

    sampled_rows <- sample.int(
      n = n_candidates,
      size = m,
      replace = FALSE
    )

    candidates <- candidates[
      sampled_rows,
      ,
      drop = FALSE
    ]
  }

  return(candidates)
}

# Internal function for the rank-weighted variant's pre-fit score.
# Each candidate receives the smallest criterion among the retained
# parents it extends, i.e. its subsets with one predictor removed.
candidate_parent_scores <- function(candidates, parents, parent_scores) {

  # Canonical keys of the retained parents
  parent_keys <- apply(parents, 1, paste, collapse = ",")

  apply(candidates, 1, function(child) {

    # Keys of every subset with one predictor removed
    subset_keys <- vapply(
      seq_along(child),
      function(k) paste(child[-k], collapse = ","),
      character(1)
    )

    # Every candidate was generated from at least one retained parent
    min(
      parent_scores[match(subset_keys, parent_keys)],
      na.rm = TRUE
    )
  })
}

# Internal function converting pre-fit scores into sampling
# probabilities. Smaller scores rank first and ties share their
# average rank. Ranks are rescaled to [0, 1] so that gamma has the
# same meaning whatever the number of candidates.
rank_weights <- function(scores, gamma) {

  n_scores <- length(scores)

  if (n_scores == 1L) {
    return(1)
  }

  ranks <- rank(scores, ties.method = "average")

  scaled_ranks <- (ranks - 1) / (n_scores - 1)

  # Shift so the best weight is 1, and keep every weight positive
  # so very large gamma values cannot underflow to zero
  weights <- pmax(
    exp(-gamma * (scaled_ranks - min(scaled_ranks))),
    .Machine$double.xmin
  )

  weights / sum(weights)
}

# Internal function applying the candidate cap with rank weights
sample_candidates_ranked <- function(candidates, m, scores, gamma) {

  n_candidates <- nrow(candidates)

  # Sample only when the candidate cap is exceeded
  if (n_candidates > m) {

    sampled_rows <- sample.int(
      n = n_candidates,
      size = m,
      replace = FALSE,
      prob = rank_weights(scores, gamma)
    )

    candidates <- candidates[
      sampled_rows,
      ,
      drop = FALSE
    ]
  }

  return(candidates)
}
