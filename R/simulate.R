
#' Simulate Data with Interchangeable Predictor Blocks
#'
#' Generates a regression data set in which blocks of strongly
#' correlated predictors share a latent signal, so several different
#' predictor subsets explain the response almost equally well. The
#' data are intended for studying SPIDER and the Rashomon effect.
#'
#' @param n Number of observations.
#' @param n_blocks Number of correlated predictor blocks.
#' @param block_size Number of predictors in each block (at least 2).
#' @param n_noise Number of independent noise predictors that are
#'   unrelated to the response.
#' @param rho Within-block correlation, strictly between 0 and 1.
#' @param beta Numeric vector of length `n_blocks` giving the effect
#'   of each latent signal on the response. `NULL` uses an effect of
#'   1 for every block.
#' @param sigma Standard deviation of the response error.
#' @param seed Nonnegative integer seed for reproducible simulation.
#'
#' @details
#' Each block `b` is driven by its own latent signal
#' `Z_b ~ N(0, 1)`. A predictor `j` in block `b` is generated as
#' `X_j = sqrt(rho) * Z_b + sqrt(1 - rho) * e_j` with independent
#' `e_j ~ N(0, 1)`. Every predictor therefore has unit variance,
#' members of the same block have correlation `rho`, and predictors
#' in different blocks are independent. Noise predictors are
#' independent `N(0, 1)` draws. The response is
#' `y = beta_1 * Z_1 + ... + beta_B * Z_B + sigma * epsilon` with
#' `epsilon ~ N(0, 1)`.
#'
#' The response depends on the latent signals, never on an
#' individual predictor. Every member of a block is therefore an
#' equally good stand-in for its signal, and the members of a block
#' are interchangeable: in the population, any model that takes one
#' predictor from each block is as good as any other such model.
#' With the defaults there are 3^3 = 27 such models.
#'
#' The defaults give 200 observations and 15 predictors (three
#' blocks of three plus six noise predictors).
#'
#' Simulation runs inside a temporary seed scope, so the caller's
#' random number generator state is unchanged.
#'
#' @return A list containing:
#' * `X`: numeric predictor matrix with `n` rows. Block predictors
#'   are named `B<block>_<member>` (for example `B2_3`) and noise
#'   predictors `N<index>`.
#' * `y`: numeric response vector of length `n`.
#' * `blocks`: named list (`B1`, `B2`, ...) of the column positions
#'   in `X` belonging to each block.
#' * `noise`: integer column positions of the noise predictors.
#' * `latent`: `n` by `n_blocks` matrix of the latent signals.
#' * `beta`: named latent effects used to generate `y`.
#' * `settings`: simulation settings, seed, and RNG kind.
#'
#' @examples
#' sim <- simulate_spider_data(seed = 1)
#' dim(sim$X)
#' sim$blocks
#'
#' fit <- spider(sim$y, sim$X, p_max = 3, q = 0.5, m = 20, seed = 1)
#' fit
#'
#' @export
simulate_spider_data <- function(
    n = 200,
    n_blocks = 3,
    block_size = 3,
    n_noise = 6,
    rho = 0.9,
    beta = NULL,
    sigma = 1,
    seed = 123
) {

  # 1. Validate inputs

  check_whole_number(n, "n", minimum = 2)
  check_whole_number(n_blocks, "n_blocks", minimum = 1)
  check_whole_number(block_size, "block_size", minimum = 2)
  check_whole_number(n_noise, "n_noise", minimum = 0)

  if (!is_single_finite(rho) || rho <= 0 || rho >= 1) {
    stop("rho must be a single number strictly between 0 and 1.")
  }

  if (is.null(beta)) {
    beta <- rep(1, n_blocks)
  }

  if (!is.numeric(beta) ||
      length(beta) != n_blocks ||
      any(!is.finite(beta))) {
    stop("beta must be a finite numeric vector with one value per block.")
  }

  if (!is_single_finite(sigma) || sigma <= 0) {
    stop("sigma must be a single positive number.")
  }

  if (!is_single_finite(seed) ||
      seed != floor(seed) ||
      seed < 0 || seed > .Machine$integer.max) {
    stop("seed must be a nonnegative integer within R's integer range.")
  }

  n <- as.integer(n)
  n_blocks <- as.integer(n_blocks)
  block_size <- as.integer(block_size)
  n_noise <- as.integer(n_noise)

  # 2. Lay out the predictor columns

  n_block_cols <- n_blocks * block_size

  # Column positions of each block, followed by the noise predictors
  blocks <- lapply(seq_len(n_blocks), function(b) {
    (b - 1L) * block_size + seq_len(block_size)
  })
  names(blocks) <- paste0("B", seq_len(n_blocks))

  noise <- n_block_cols + seq_len(n_noise)

  block_names <- paste0(
    "B", rep(seq_len(n_blocks), each = block_size),
    "_", rep(seq_len(block_size), times = n_blocks)
  )

  # paste0() recycles a zero-length argument, so guard n_noise = 0
  noise_names <- if (n_noise > 0L) {
    paste0("N", seq_len(n_noise))
  } else {
    character(0)
  }

  beta <- stats::setNames(as.numeric(beta), names(blocks))

  # 3. Simulate within a temporary seed scope

  withr::with_seed(seed, {

    # One latent signal per block
    latent <- matrix(
      stats::rnorm(n * n_blocks),
      nrow = n,
      ncol = n_blocks,
      dimnames = list(NULL, names(blocks))
    )

    # Block members: shared latent signal plus independent noise
    block_X <- sqrt(rho) *
      latent[, rep(seq_len(n_blocks), each = block_size), drop = FALSE] +
      sqrt(1 - rho) *
      matrix(stats::rnorm(n * n_block_cols), nrow = n)

    # Noise predictors unrelated to the response
    noise_X <- matrix(
      stats::rnorm(n * n_noise),
      nrow = n,
      ncol = n_noise
    )

    X <- cbind(block_X, noise_X)
    colnames(X) <- c(block_names, noise_names)

    # The response depends on the latent signals only
    y <- as.vector(latent %*% beta) + sigma * stats::rnorm(n)

    list(
      X = X,
      y = y,
      blocks = blocks,
      noise = noise,
      latent = latent,
      beta = beta,
      settings = list(
        n = n,
        n_blocks = n_blocks,
        block_size = block_size,
        n_noise = n_noise,
        rho = rho,
        sigma = sigma,
        seed = seed,
        rng_kind = RNGkind()
      )
    )
  })
}


# Internal helper: TRUE for a single finite (non-complex) number
is_single_finite <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x)
}

# Internal helper: stop unless x is a whole number >= minimum
check_whole_number <- function(x, name, minimum) {

  if (!is_single_finite(x) || x != floor(x) || x < minimum) {
    stop(
      name, " must be a whole number of at least ", minimum, ".",
      call. = FALSE
    )
  }

  invisible(x)
}
