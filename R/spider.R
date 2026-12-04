#' SPIDER model search
#'
#' Builds a dimension-by-dimension collection of sparse regression models.
#' Every singleton model is scored, the best fraction `q` of predictors forms
#' the screening pool, and retained parent models are grown one screened
#' predictor at a time. Candidate subsets are sorted and deduplicated before
#' at most `m` of them are sampled, fitted, and scored. Models at or below the
#' empirical `q`-quantile of the criterion at each dimension are retained.
#'
#' @param y Numeric response vector with one value per row of `X`.
#' @param X Numeric matrix (or all-numeric data frame) of predictors.
#'   Predictors are identified by column position.
#' @param p_max Largest model dimension to search, `1 <= p_max <= ncol(X)`.
#' @param q Retention fraction in `(0, 1]`, used through an empirical quantile.
#' @param m Maximum number of distinct candidates evaluated at each dimension
#'   `d >= 2`. `NULL` means no cap (all distinct candidates are evaluated).
#' @param family Model family. Only `"gaussian"` is implemented.
#' @param eval_func Function applied to a fitted model returning a single
#'   score; smaller is better. Defaults to [stats::AIC()].
#' @param seed Integer seed for candidate sampling, or `NULL` to use the
#'   current RNG state. The caller's RNG state is restored on exit.
#' @param quantile_type Integer 1-9 passed to [stats::quantile()]. The default
#'   `1` (inverse empirical CDF) always returns an observed score.
#'
#' @return An object of class `"spider"`: a list with `group`, `criteria`,
#'   `selected_group`, `id_screening`, `thresholds`, and `meta`.
#'
#' @details
#' **Ties:** every model with score `<=` the threshold is retained, so more
#' than a fraction `q` may be kept.
#' **Failed fits:** a candidate whose fit errors, is rank-deficient (for
#' example two exactly collinear columns), or whose score is nonfinite
#' keeps its row in `group` with criterion `NA`; it is excluded from the
#' quantile and never retained. A warning reports how many fits failed.
#' **Missing or infinite values:** not allowed; remove or impute them first.
#' **Stopping:** the search ends at `p_max`, or earlier when no eligible
#' child models exist or no model is retained. Entries of `group`,
#' `criteria`, and `selected_group` beyond `meta$completed_depth` are `NULL`.
#'
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 6), 100, 6)
#' y <- X[, 1] - X[, 2] + rnorm(100)
#' fit <- spider(y, X, p_max = 3, q = 0.5, m = 10)
#' fit$group[[2]]
#' @importFrom stats AIC lm quantile
#' @export
spider <- function(y,
                   X,
                   p_max,
                   q,
                   m = NULL,
                   family = "gaussian",
                   eval_func = AIC,
                   seed = 123,
                   quantile_type = 1) {
  criterion_label <- deparse1(substitute(eval_func))
  call <- match.call()

  v <- validate_spider_inputs(y, X, p_max, q, m, family, eval_func,
                              seed, quantile_type)
  y <- v$y
  X <- v$X
  p <- ncol(X)
  p_max <- as.integer(p_max)
  cap <- if (is.null(m)) Inf else as.integer(m)

  # Keep user-facing names, but fit with safe internal names
  # (avoids unnamed columns, non-syntactic names, and a column called "y").
  predictor_names <- colnames(X)
  if (is.null(predictor_names)) predictor_names <- paste0("x", seq_len(p))
  colnames(X) <- paste0("v", seq_len(p))

  # Reproducible sampling without permanently changing the caller's RNG.
  if (!is.null(seed)) {
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
    on.exit({
      if (had_seed) assign(".Random.seed", old_seed, envir = globalenv())
      else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
        rm(".Random.seed", envir = globalenv())
    }, add = TRUE)
    set.seed(seed)
  }

  group <- criteria <- selected_group <- vector("list", p_max)
  thresholds <- rep(NA_real_, p_max)
  n_failed <- integer(p_max)
  n_available <- integer(p_max)
  warn <- character(0)

  # ---- Dimension 1: screening -------------------------------------------
  group[[1]] <- matrix(seq_len(p), ncol = 1)
  criteria[[1]] <- score_rows(group[[1]], y, X, family, eval_func)
  n_available[1] <- p
  n_failed[1] <- sum(is.na(criteria[[1]]))
  r <- retain_quantile(criteria[[1]], q, quantile_type)
  thresholds[1] <- r$threshold
  selected_group[[1]] <- r$idx
  id_screening <- group[[1]][selected_group[[1]], 1]
  depth <- 1L
  stop_reason <- "reached p_max"

  if (!length(id_screening)) {
    stop_reason <- "no retained models"
  }

  # ---- Dimensions 2..p_max ------------------------------------------------
  if (p_max >= 2 && length(id_screening)) {
    for (d in 2:p_max) {
      parents <- group[[d - 1]][selected_group[[d - 1]], , drop = FALSE]
      kids <- grow_children(parents, id_screening)   # sorted + deduplicated
      n_available[d] <- nrow(kids)

      if (nrow(kids) == 0) {
        stop_reason <- "no eligible children"
        break
      }
      if (nrow(kids) > cap) {
        keep <- sort(sample.int(nrow(kids), cap))
        kids <- kids[keep, , drop = FALSE]
      }

      group[[d]] <- kids
      criteria[[d]] <- score_rows(kids, y, X, family, eval_func)
      n_failed[d] <- sum(is.na(criteria[[d]]))
      r <- retain_quantile(criteria[[d]], q, quantile_type)
      thresholds[d] <- r$threshold
      selected_group[[d]] <- r$idx
      depth <- as.integer(d)

      if (!length(r$idx)) {
        stop_reason <- "no retained models"
        break
      }
    }
  }

  if (any(n_failed > 0)) {
    warn <- c(warn, sprintf("%d candidate fit(s) failed, were rank-deficient, or gave a nonfinite score; stored with criterion NA.",
                            sum(n_failed)))
    warning(warn, call. = FALSE)
  }

  structure(
    list(
      group = group,
      criteria = criteria,
      selected_group = selected_group,
      id_screening = id_screening,
      thresholds = thresholds,
      meta = list(
        call = call,
        n = length(y),
        p = p,
        predictor_names = predictor_names,
        p_max = p_max,
        q = q,
        m = m,
        family = family,
        criterion = criterion_label,
        quantile_type = quantile_type,
        seed = seed,
        seed_rule = "set.seed(seed) once at start; sample.int() only when available candidates > m; caller RNG restored",
        tie_rule = "all models with criterion <= threshold are retained",
        failure_policy = "failed, rank-deficient, or nonfinite fits stored with NA criterion, excluded from quantile, never retained",
        completed_depth = depth,
        stop_reason = stop_reason,
        n_available = n_available,
        n_failed = n_failed,
        warnings = warn,
        r_version = R.version.string
      )
    ),
    class = "spider"
  )
}

# ---- Internal helpers -----------------------------------------------------

validate_spider_inputs <- function(y, X, p_max, q, m, family, eval_func,
                                   seed, quantile_type) {
  is_whole <- function(x) {
    is.numeric(x) && length(x) == 1 && !is.na(x) && is.finite(x) && x == round(x)
  }

  if (is.data.frame(X)) {
    if (!all(vapply(X, is.numeric, logical(1)))) {
      stop("`X` must contain only numeric columns; convert factors to dummy variables first.", call. = FALSE)
    }
    X <- as.matrix(X)
  }
  if (!is.matrix(X) || !is.numeric(X)) {
    stop("`X` must be a numeric matrix or an all-numeric data frame.", call. = FALSE)
  }
  if (ncol(X) < 1) stop("`X` must have at least one column.", call. = FALSE)
  if (!is.numeric(y) || !is.null(dim(y)) && NCOL(y) != 1) {
    stop("`y` must be a numeric vector.", call. = FALSE)
  }
  y <- as.vector(y)
  if (length(y) != nrow(X)) {
    stop(sprintf("`y` has length %d but `X` has %d rows.", length(y), nrow(X)), call. = FALSE)
  }
  if (any(!is.finite(y)) || any(!is.finite(X))) {
    stop("`y` and `X` must not contain missing or infinite values; remove or impute them first.", call. = FALSE)
  }
  if (!is_whole(p_max) || p_max < 1 || p_max > ncol(X)) {
    stop(sprintf("`p_max` must be a whole number between 1 and ncol(X) = %d.", ncol(X)), call. = FALSE)
  }
  if (!is.numeric(q) || length(q) != 1 || is.na(q) || q <= 0 || q > 1) {
    stop("`q` must be a single number in (0, 1].", call. = FALSE)
  }
  if (!is.null(m) && (!is_whole(m) || m < 1)) {
    stop("`m` must be NULL or a positive whole number.", call. = FALSE)
  }
  if (!is.character(family) || length(family) != 1) {
    stop("`family` must be a single string.", call. = FALSE)
  }
  if (family != "gaussian") {
    stop("Only family = \"gaussian\" is implemented.", call. = FALSE)
  }
  if (!is.function(eval_func)) {
    stop("`eval_func` must be a function that takes a fitted model.", call. = FALSE)
  }
  if (!is.null(seed) && !is_whole(seed)) {
    stop("`seed` must be NULL or a single whole number.", call. = FALSE)
  }
  if (!is_whole(quantile_type) || !quantile_type %in% 1:9) {
    stop("`quantile_type` must be an integer from 1 to 9.", call. = FALSE)
  }
  list(y = y, X = X)
}

# Fit one subset and return a finite score or NA.
score_subset <- function(S, y, X, family, eval_func) {
  dat <- data.frame(y = y, X[, S, drop = FALSE])
  fit <- tryCatch(stats::lm(y ~ ., data = dat), error = function(e) NULL)
  if (is.null(fit) || anyNA(stats::coef(fit))) return(NA_real_)
  val <- tryCatch(eval_func(fit), error = function(e) NA_real_)
  if (!is.numeric(val) || length(val) != 1 || !is.finite(val)) return(NA_real_)
  as.numeric(val)
}

# Score every row of a subset matrix; result is aligned with the rows.
score_rows <- function(G, y, X, family, eval_func) {
  vapply(seq_len(nrow(G)),
         function(i) score_subset(G[i, ], y, X, family, eval_func),
         numeric(1))
}

# Add each screened predictor not already in a parent; sort and dedupe.
grow_children <- function(parents, screen) {
  d <- ncol(parents) + 1L
  kids <- lapply(seq_len(nrow(parents)), function(i) {
    S <- parents[i, ]
    add <- setdiff(screen, S)
    if (!length(add)) return(NULL)
    matrix(vapply(add, function(j) sort(c(S, j)), integer(d)),
           ncol = d, byrow = TRUE)
  })
  kids <- do.call(rbind, kids)
  if (is.null(kids)) return(matrix(integer(0), nrow = 0, ncol = d))
  storage.mode(kids) <- "integer"
  unique(kids)
}

# Empirical q-quantile retention over finite scores; ties are all retained.
retain_quantile <- function(scores, q, type) {
  ok <- is.finite(scores)
  if (!any(ok)) return(list(threshold = NA_real_, idx = integer(0)))
  th <- stats::quantile(scores[ok], probs = q, type = type, names = FALSE)
  list(threshold = th, idx = which(ok & scores <= th))
}
