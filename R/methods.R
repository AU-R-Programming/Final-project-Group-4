#' Print a spider object
#'
#' Shows the search settings, the number of models evaluated and retained
#' at each completed dimension, and why the search stopped.
#'
#' @param x A `spider` object.
#' @param ... Ignored.
#' @return `x`, invisibly.
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 6), 100, 6)
#' y <- X[, 1] - X[, 2] + rnorm(100)
#' fit <- spider(y, X, p_max = 3, q = 0.5, m = 10)
#' fit
#' @export
print.spider <- function(x, ...) {
  m <- x$meta
  depth <- m$completed_depth
  cat("SPIDER model search\n")
  cat(sprintf("  n = %d, p = %d, family = %s, criterion = %s\n",
              m$n, m$p, m$family, m$criterion))
  cat(sprintf("  p_max = %d, q = %g, m = %s, seed = %s\n",
              m$p_max, m$q,
              if (is.null(m$m)) "NULL (no cap)" else m$m,
              if (is.null(m$seed)) "NULL" else m$seed))
  cat(sprintf("  Screened predictors (%d): %s\n",
              length(x$id_screening),
              paste(m$predictor_names[x$id_screening], collapse = ", ")))
  cat("\n")
  tab <- data.frame(
    dimension = seq_len(depth),
    evaluated = vapply(x$group[seq_len(depth)], nrow, integer(1)),
    retained  = lengths(x$selected_group[seq_len(depth)]),
    threshold = round(x$thresholds[seq_len(depth)], 3)
  )
  print(tab, row.names = FALSE)
  cat(sprintf("\n  Completed depth: %d  |  Stop reason: %s\n",
              depth, m$stop_reason))
  if (length(m$warnings)) cat("  Warnings:", m$warnings, sep = "\n    ")
  invisible(x)
}

#' Summarize a spider object
#'
#' Computes, for each completed dimension, the number of models available,
#' evaluated, and retained, the best and median criterion, and the best
#' model's predictors. Also reports the overall best model.
#'
#' @param object A `spider` object.
#' @param ... Ignored.
#' @return An object of class `summary.spider`: a list with `by_dimension`
#'   (a data frame), `best` (a one-row data frame from [extract_models()]),
#'   `n_evaluated`, `n_retained`, and `stop_reason`.
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 6), 100, 6)
#' y <- X[, 1] - X[, 2] + rnorm(100)
#' fit <- spider(y, X, p_max = 3, q = 0.5, m = 10)
#' summary(fit)
#' @export
summary.spider <- function(object, ...) {
  mods <- extract_models(object)
  dims <- seq_len(object$meta$completed_depth)

  by_dim <- do.call(rbind, lapply(dims, function(d) {
    md <- mods[mods$dimension == d, ]
    ok <- is.finite(md$criterion)
    best_row <- if (any(ok)) md[ok, ][which.min(md$criterion[ok]), ] else NULL
    data.frame(
      dimension = d,
      available = object$meta$n_available[d],
      evaluated = nrow(md),
      retained  = sum(md$selected),
      failed    = sum(!ok),
      best      = if (any(ok)) min(md$criterion[ok]) else NA_real_,
      median    = if (any(ok)) stats::median(md$criterion[ok]) else NA_real_,
      best_model = if (is.null(best_row)) NA_character_ else best_row$predictors
    )
  }))

  ok_all <- is.finite(mods$criterion)
  best <- mods[ok_all, ][which.min(mods$criterion[ok_all]), ]
  rownames(best) <- NULL

  structure(
    list(by_dimension = by_dim,
         best = best,
         n_evaluated = nrow(mods),
         n_retained = sum(mods$selected),
         criterion = object$meta$criterion,
         stop_reason = object$meta$stop_reason),
    class = "summary.spider"
  )
}

#' @rdname summary.spider
#' @param x A `summary.spider` object.
#' @export
print.summary.spider <- function(x, ...) {
  cat("SPIDER search summary\n\n")
  tab <- x$by_dimension
  tab$best <- round(tab$best, 3)
  tab$median <- round(tab$median, 3)
  print(tab, row.names = FALSE)
  cat(sprintf("\nTotal evaluated: %d  |  Total retained: %d\n",
              x$n_evaluated, x$n_retained))
  cat(sprintf("Best overall (%s = %.3f): %s  [dimension %d]\n",
              x$criterion, x$best$criterion, x$best$predictors,
              x$best$dimension))
  cat(sprintf("Stop reason: %s\n", x$stop_reason))
  invisible(x)
}

#' Plot a spider object
#'
#' `type = "criterion"` draws the criterion of every evaluated model against
#' its dimension, with retained models filled and the retention threshold
#' marked at each dimension. `type = "counts"` draws the number of evaluated
#' and retained models per dimension.
#'
#' @param x A `spider` object.
#' @param type Either `"criterion"` (default) or `"counts"`.
#' @param ... Further graphical arguments passed to [graphics::plot()].
#' @return `x`, invisibly.
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 6), 100, 6)
#' y <- X[, 1] - X[, 2] + rnorm(100)
#' fit <- spider(y, X, p_max = 3, q = 0.5, m = 10)
#' plot(fit)
#' plot(fit, type = "counts")
#' @export
plot.spider <- function(x, type = c("criterion", "counts"), ...) {
  type <- match.arg(type)
  mods <- extract_models(x)
  dims <- seq_len(x$meta$completed_depth)

  if (type == "criterion") {
    ok <- is.finite(mods$criterion)
    if (!any(ok)) stop("No finite criterion values to plot.", call. = FALSE)
    # Deterministic horizontal spread (no RNG use, so plotting never
    # changes the user's random-number state)
    dd <- mods$dimension[ok]
    pos <- stats::ave(dd, dd, FUN = seq_along)
    cnt <- stats::ave(dd, dd, FUN = length)
    jitter_x <- dd + 0.24 * (pos / (cnt + 1) - 0.5)
    graphics::plot(jitter_x, mods$criterion[ok],
                   pch = ifelse(mods$selected[ok], 19, 1),
                   col = ifelse(mods$selected[ok], "steelblue", "grey55"),
                   xaxt = "n", xlab = "Model dimension",
                   ylab = x$meta$criterion,
                   main = "Criterion by model dimension", ...)
    graphics::axis(1, at = dims)
    graphics::segments(dims - 0.3, x$thresholds[dims],
                       dims + 0.3, x$thresholds[dims],
                       col = "firebrick", lwd = 2)
    graphics::legend("topright", bty = "n",
                     legend = c("retained", "not retained", "threshold"),
                     pch = c(19, 1, NA), lty = c(NA, NA, 1), lwd = c(NA, NA, 2),
                     col = c("steelblue", "grey55", "firebrick"))
  } else {
    counts <- rbind(
      evaluated = vapply(dims, function(d) sum(mods$dimension == d), integer(1)),
      retained  = vapply(dims, function(d) sum(mods$selected[mods$dimension == d]), integer(1))
    )
    colnames(counts) <- dims
    graphics::barplot(counts, beside = TRUE,
                      col = c("grey70", "steelblue"),
                      xlab = "Model dimension", ylab = "Number of models",
                      main = "Models evaluated and retained", ...)
    graphics::legend("topright", bty = "n", fill = c("grey70", "steelblue"),
                     legend = c("evaluated", "retained"))
  }
  invisible(x)
}
