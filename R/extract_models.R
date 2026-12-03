#' Extract all evaluated models as a tidy table
#'
#' Returns one row for every model SPIDER evaluated, across all completed
#' dimensions, with its predictor set, criterion value, retention status,
#' and a canonical model key.
#'
#' @param x A `spider` object returned by [spider()].
#' @return A data frame with one row per evaluated model and columns
#'   `dimension`, `predictors`, `criterion`, `selected`, and `key`.
#'   `key` is the sorted predictor positions joined by `"-"` (for example
#'   `"1-3-5"`), so the same subset always has the same key.
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 6), 100, 6)
#' y <- X[, 1] - X[, 2] + rnorm(100)
#' fit <- spider(y, X, p_max = 3, q = 0.5, m = 10)
#' head(extract_models(fit))
#' @export
extract_models <- function(x) {
  if (!inherits(x, "spider")) stop("`x` must be a spider object.", call. = FALSE)

  nm <- x$meta$predictor_names
  pieces <- lapply(seq_len(x$meta$completed_depth), function(d) {
    G <- x$group[[d]]

    # Canonical key: sorted positions joined by "-", e.g. "1-3-5"
    key <- apply(G, 1, function(row) paste(row, collapse = "-"))

    # Readable predictor names, e.g. "x1, x3, x5"
    predictors <- apply(G, 1, function(row) paste(nm[row], collapse = ", "))

    # TRUE for rows retained at this dimension
    selected <- seq_len(nrow(G)) %in% x$selected_group[[d]]

    data.frame(dimension = d,
               predictors = predictors,
               criterion = x$criteria[[d]],
               selected = selected,
               key = key)
  })
  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  out
}
