
#' Simulate Correlated Predictor Data for SPIDER
#'
#' Generates Gaussian regression data containing three blocks
#' of strongly correlated predictors and independent noise
#' predictors. The response is driven by the latent signals
#' underlying the correlated predictor blocks.
#'
#' @param n Integer number of observations. Must be at least 200.
#'   Defaults to 250.
#' @param seed Nonnegative integer seed for reproducible
#'   data generation.
#'
#' @return A list containing:
#' \itemize{
#'   \item X: Numeric predictor matrix with 15 columns.
#'   \item y: Numeric response vector.
#'   \item signal_blocks: Named list of predictor positions
#'     belonging to each latent signal block.
#'   \item noise_indices: Positions of independent noise predictors.
#' }
#'
#' @examples
#' dat <- simulate_spider_data()
#' dim(dat$X)
#' dat$signal_blocks
#'
#' @export
simulate_spider_data <- function(n = 250, seed = 2026) {

  # 1. Validate inputs
  if (!is.numeric(n) ||
      is.complex(n) ||
      length(n) != 1L ||
      !is.finite(n) ||
      n != floor(n) ||
      n < 200) {

    stop("n must be an integer of at least 200.")
  }

  if (!is.numeric(seed) ||
      is.complex(seed) ||
      length(seed) != 1L ||
      !is.finite(seed) ||
      seed != floor(seed) ||
      seed < 0 ||
      seed > .Machine$integer.max) {

    stop("seed must be a valid nonnegative integer.")
  }

  # 2. Generate data within a temporary seed scope
  withr::with_seed(seed, {

    # Establish simulation parameters
    rho <- 0.98
    block_size <- 4L
    n_blocks <- 3L
    n_noise <- 3L

    # 3. Generate independent latent signals
    latent_signals <- matrix(
      stats::rnorm(n * n_blocks),
      nrow = n,
      ncol = n_blocks
    )

    # 4. Generate correlated predictor blocks
    blocks <- lapply(
      seq_len(n_blocks),
      function(b) {

        independent_error <- matrix(
          stats::rnorm(n * block_size),
          nrow = n,
          ncol = block_size
        )

        sqrt(rho) * latent_signals[, b] +
          sqrt(1 - rho) * independent_error
      }
    )

    # Combine correlated predictor blocks
    signal_predictors <- do.call(cbind, blocks)

    # 5. Generate independent noise predictors
    noise_predictors <- matrix(
      stats::rnorm(n * n_noise),
      nrow = n,
      ncol = n_noise
    )

    # Combine all observed predictors
    X <- cbind(
      signal_predictors,
      noise_predictors
    )

    colnames(X) <- paste0(
      "X",
      seq_len(ncol(X))
    )

    # 6. Generate the Gaussian response
    y <- 1.5 * latent_signals[, 1] -
      1.5 * latent_signals[, 2] +
      1.5 * latent_signals[, 3] +
      stats::rnorm(n, sd = 1.5)

    # 7. Record the true signal structure
    signal_blocks <- list(
      Block_1 = 1:4,
      Block_2 = 5:8,
      Block_3 = 9:12
    )

    noise_indices <- 13:15

    # 8. Return the simulated dataset
    list(
      X = X,
      y = y,
      signal_blocks = signal_blocks,
      noise_indices = noise_indices
    )
  })
}
