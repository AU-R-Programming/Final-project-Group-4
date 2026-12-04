# Internal: turn a model description into a list of integer predictor sets.
# Accepts a data frame with a `key` column (from extract_models() or
# rashomon_set()) or a list of integer vectors.
as_model_sets <- function(models) {
  if (is.data.frame(models)) {
    if (!"key" %in% names(models)) {
      stop("A data frame of models must have a `key` column (see extract_models()).",
           call. = FALSE)
    }
    sets <- lapply(strsplit(as.character(models$key), "-", fixed = TRUE), as.integer)
    names(sets) <- models$key
    return(sets)
  }
  if (is.list(models) && all(vapply(models, is.numeric, logical(1)))) {
    sets <- lapply(models, function(s) sort(unique(as.integer(s))))
    if (is.null(names(sets))) {
      names(sets) <- vapply(sets, paste, character(1), collapse = "-")
    }
    return(sets)
  }
  stop("`models` must be a data frame with a `key` column or a list of integer vectors.",
       call. = FALSE)
}

#' AIC-based Rashomon set
#'
#' Applies a global criterion tolerance to every model evaluated by
#' [spider()]: a model is kept when its criterion is within `delta` of the
#' best criterion found at any dimension,
#' \deqn{C(S) - C_{\min} \le \Delta.}
#' This is a post-processing filter on the evaluated models. It is separate
#' from the quantile retention used inside the search.
#'
#' @param x A `spider` object.
#' @param delta Non-negative tolerance on the criterion scale. With AIC,
#'   `delta = 2` is a common choice.
#' @return A data frame with the columns of [extract_models()] plus
#'   `delta_criterion` (distance from the best model), sorted from best to
#'   worst.
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 6), 100, 6)
#' y <- X[, 1] - X[, 2] + rnorm(100)
#' fit <- spider(y, X, p_max = 4, q = 0.6, m = 20)
#' rashomon_set(fit, delta = 2)
#' @export
rashomon_set <- function(x, delta = 2) {
  if (!inherits(x, "spider")) stop("`x` must be a spider object.", call. = FALSE)
  if (!is.numeric(delta) || length(delta) != 1 || is.na(delta) || delta < 0) {
    stop("`delta` must be a single non-negative number.", call. = FALSE)
  }
  mods <- extract_models(x)
  mods <- mods[is.finite(mods$criterion), , drop = FALSE]
  if (!nrow(mods)) stop("No finite criterion values in `x`.", call. = FALSE)
  mods$delta_criterion <- mods$criterion - min(mods$criterion)
  out <- mods[mods$delta_criterion <= delta + 1e-10, , drop = FALSE]
  out <- out[order(out$criterion), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Pairwise Jaccard distances between models
#'
#' The Jaccard distance between predictor sets \eqn{A} and \eqn{B} is
#' \eqn{1 - |A \cap B| / |A \cup B|}: 0 for identical sets and 1 for sets
#' with no predictors in common.
#'
#' @param models A data frame with a `key` column (such as the output of
#'   [extract_models()] or [rashomon_set()]) or a list of integer vectors.
#' @return A symmetric numeric matrix of Jaccard distances with model keys
#'   as row and column names.
#' @examples
#' jaccard_matrix(list(c(1, 2), c(1, 3), c(4, 5)))
#' @export
jaccard_matrix <- function(models) {
  sets <- as_model_sets(models)
  k <- length(sets)
  D <- matrix(0, k, k, dimnames = list(names(sets), names(sets)))
  if (k > 1) {
    for (i in seq_len(k - 1)) {
      for (j in (i + 1):k) {
        a <- sets[[i]]; b <- sets[[j]]
        d <- 1 - length(intersect(a, b)) / length(union(a, b))
        D[i, j] <- D[j, i] <- d
      }
    }
  }
  D
}

#' Mean pairwise Jaccard diversity
#'
#' Average Jaccard distance over all distinct pairs of models. Larger values
#' mean the collection contains more structurally different models.
#'
#' @inheritParams jaccard_matrix
#' @return A single number in \eqn{[0, 1]}, or `NA` if fewer than two models.
#' @examples
#' jaccard_diversity(list(c(1, 2), c(1, 3), c(4, 5)))
#' @export
jaccard_diversity <- function(models) {
  D <- jaccard_matrix(models)
  if (nrow(D) < 2) return(NA_real_)
  mean(D[upper.tri(D)])
}

#' Predictor inclusion frequency
#'
#' Counts how often each predictor appears in a collection of models.
#'
#' @inheritParams jaccard_matrix
#' @param x Optional `spider` object, used to label predictors by name.
#' @return A data frame with `position`, `predictor`, `count`, and
#'   `proportion` (count divided by the number of models), sorted by count.
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 6), 100, 6)
#' y <- X[, 1] - X[, 2] + rnorm(100)
#' fit <- spider(y, X, p_max = 4, q = 0.6, m = 20)
#' predictor_frequency(rashomon_set(fit, delta = 4), fit)
#' @export
predictor_frequency <- function(models, x = NULL) {
  sets <- as_model_sets(models)
  pos <- unlist(sets, use.names = FALSE)
  if (!length(pos)) stop("`models` contains no predictors.", call. = FALSE)
  tab <- table(pos)
  position <- as.integer(names(tab))
  nm <- if (inherits(x, "spider")) x$meta$predictor_names[position] else paste0("x", position)
  out <- data.frame(position = position,
                    predictor = nm,
                    count = as.integer(tab),
                    proportion = as.numeric(tab) / length(sets))
  out <- out[order(-out$count, out$position), , drop = FALSE]
  rownames(out) <- NULL
  out
}
