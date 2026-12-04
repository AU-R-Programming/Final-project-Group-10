
#' Rashomon Set of a SPIDER Search
#'
#' Returns every evaluated model whose criterion is within `delta`
#' of the best (smallest) criterion found by the search.
#'
#' @param object An object of class "spider".
#' @param delta Nonnegative tolerance in criterion units. With the
#'   default AIC criterion this is a Delta AIC; the default of 2 keeps
#'   models with Delta AIC <= 2. `Inf` returns every model with a
#'   finite criterion.
#'
#' @details
#' The Rashomon set is drawn from all evaluated models of every
#' dimension, not only from the retained models: a model that was
#' fitted but not retained at its dimension can still be within
#' `delta` of the best model. The minimum is taken over all finite
#' criterion values, and models whose evaluation failed (nonfinite
#' criterion) are never included.
#'
#' @return A data frame with the columns of [extract_models()] for
#'   the models in the set, plus `delta`, each model's criterion minus
#'   the minimum. Rows are sorted by criterion, so the best model comes
#'   first with `delta = 0`. The data frame has zero rows when no
#'   evaluation succeeded.
#'
#' @seealso [jaccard_distance()] for comparing the models in the set.
#'
#' @examples
#' sim <- simulate_spider_data(seed = 1)
#' fit <- spider(sim$y, sim$X, p_max = 4, q = 0.5, seed = 1)
#'
#' rs <- rashomon_set(fit, delta = 4)
#' rs[, c("dimension", "predictor_names", "criterion", "delta")]
#'
#' # Pairwise differences between the models in the set
#' round(jaccard_distance(rs), 2)
#'
#' @export
rashomon_set <- function(object, delta = 2) {

  # Validate the supplied object and tolerance
  if (!inherits(object, "spider")) {
    stop("object must be of class 'spider'.")
  }

  if (!is.numeric(delta) ||
      length(delta) != 1L ||
      is.na(delta) ||
      delta < 0) {
    stop("delta must be a single nonnegative number.")
  }

  # One row per evaluated model
  models <- extract_models(object)

  finite <- is.finite(models$criterion)

  # Keep finite models within delta of the best criterion
  if (any(finite)) {
    best <- min(models$criterion[finite])
    keep <- finite & models$criterion <= best + delta
  } else {
    best <- NA_real_
    keep <- rep(FALSE, nrow(models))
  }

  rashomon <- models[keep, , drop = FALSE]

  rashomon$delta <- rashomon$criterion - best

  # Best model first; ties ordered by dimension
  rashomon <- rashomon[
    order(rashomon$criterion, rashomon$dimension),
    ,
    drop = FALSE
  ]

  rownames(rashomon) <- NULL

  rashomon
}


#' Jaccard Distance Between Models
#'
#' Measures how different the predictor sets of models are. The
#' Jaccard distance between sets `A` and `B` is
#' `1 - |A intersect B| / |A union B|`: 0 for identical sets and 1 for
#' sets with no predictor in common.
#'
#' @param x A predictor set (a vector of predictor positions or
#'   names). When `y` is `NULL`, `x` may instead be a list of
#'   predictor sets, or a data frame with a `predictor_set` column
#'   such as the output of [rashomon_set()] or [extract_models()].
#' @param y A second predictor set, or `NULL`.
#'
#' @details
#' Predictor order and repeated entries are ignored. Two empty sets
#' have distance 0. Both sets of a pair must use the same type:
#' positions or names.
#'
#' @return If `y` is supplied, a single distance. Otherwise a
#'   symmetric matrix of pairwise distances with zeros on the
#'   diagonal. Rows and columns are named by the list names or, for a
#'   data frame, by its `model_key` column.
#'
#' @seealso [rashomon_set()]
#'
#' @examples
#' jaccard_distance(c(1, 2, 3), c(2, 3, 4))
#' jaccard_distance(c("B1_1", "B2_1"), c("B1_2", "B2_1"))
#'
#' models <- list(m1 = c(1, 4, 7), m2 = c(2, 4, 7), m3 = c(3, 5, 8))
#' jaccard_distance(models)
#'
#' @export
jaccard_distance <- function(x, y = NULL) {

  # Distance for a single pair of models
  if (!is.null(y)) {
    return(jaccard_pair(x, y))
  }

  # Collect the predictor sets
  if (is.data.frame(x)) {

    if (!"predictor_set" %in% names(x)) {
      stop("A data frame x must have a predictor_set column.")
    }

    sets <- unclass(x$predictor_set)
    names(sets) <- x$model_key

  } else if (is.list(x)) {

    sets <- x

  } else {

    stop(
      "Supply two predictor sets, a list of predictor sets, ",
      "or a data frame with a predictor_set column."
    )
  }

  lapply(sets, check_predictor_set)

  # All nonempty sets must use positions, or all must use names
  nonempty <- lengths(sets) > 0L
  if (length(unique(vapply(sets[nonempty], is.character, logical(1)))) > 1L) {
    stop("Both predictor sets must use positions or both must use names.")
  }

  sets <- lapply(sets, unique)
  universe <- unique(unlist(sets, use.names = FALSE))

  # Incidence matrix: one row per model, one column per predictor
  incidence <- matrix(
    0,
    nrow = length(sets),
    ncol = length(universe)
  )
  incidence[cbind(
    rep(seq_along(sets), lengths(sets)),
    match(unlist(sets, use.names = FALSE), universe)
  )] <- 1

  # Intersections from the cross product; unions from the set sizes
  intersections <- tcrossprod(incidence)
  sizes <- lengths(sets)
  unions <- outer(sizes, sizes, "+") - intersections

  distances <- matrix(
    ifelse(unions == 0, 0, 1 - intersections / unions),
    nrow = length(sets),
    ncol = length(sets),
    dimnames = list(names(sets), names(sets))
  )

  distances
}


# Internal helper: Jaccard distance for one pair of predictor sets
jaccard_pair <- function(a, b) {

  check_predictor_set(a)
  check_predictor_set(b)

  if (length(a) > 0L && length(b) > 0L &&
      is.character(a) != is.character(b)) {
    stop("Both predictor sets must use positions or both must use names.")
  }

  union_size <- length(union(a, b))

  if (union_size == 0L) {
    return(0)
  }

  1 - length(intersect(a, b)) / union_size
}

# Internal helper: stop unless x is a valid predictor set
check_predictor_set <- function(x) {

  if (!(is.numeric(x) || is.character(x)) || !is.null(dim(x))) {
    stop("Each predictor set must be a vector of predictor positions or names.")
  }

  if (anyNA(x)) {
    stop("Predictor sets must not contain missing values.")
  }

  invisible(x)
}
