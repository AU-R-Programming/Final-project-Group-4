# check every invariant from the SPIDER specification (Section 6)
expect_spider_invariants <- function(obj) {
  expect_s3_class(obj, "spider")
  depth <- obj$meta$completed_depth
  for (d in seq_len(depth)) {
    G  <- obj$group[[d]]
    cr <- obj$criteria[[d]]
    s  <- obj$selected_group[[d]]

    # 1. exactly d columns
    expect_equal(ncol(G), d)
    # 2. one criterion per row
    expect_length(cr, nrow(G))
    # 3. every row strictly increasing
    if (d > 1) expect_true(all(apply(G, 1, function(r) all(diff(r) > 0))))
    # 4. no duplicate rows
    expect_equal(anyDuplicated(G), 0)
    # 5. selected indices are valid rows
    expect_true(all(s >= 1 & s <= nrow(G)))
    # 6. selected scores at or below the threshold
    expect_true(all(cr[s] <= obj$thresholds[d] + 1e-8))
    # 7. every model has a retained parent (drop one predictor)
    if (d > 1) {
      P <- obj$group[[d - 1]][obj$selected_group[[d - 1]], , drop = FALSE]
      parent_keys <- apply(P, 1, paste, collapse = "-")
      has_parent <- apply(G, 1, function(r) {
        any(vapply(seq_along(r),
                   function(k) paste(r[-k], collapse = "-") %in% parent_keys,
                   logical(1)))
      })
      expect_true(all(has_parent))
    }
  }
}

make_data <- function(n = 200, p = 12, seed = 1) {
  set.seed(seed)
  X <- matrix(stats::rnorm(n * p), n, p)
  y <- X[, 1] - X[, 2] + X[, 5] + stats::rnorm(n)
  list(X = X, y = y)
}

test_that("returned object satisfies all invariants", {
  dat <- make_data()
  fit <- spider(dat$y, dat$X, p_max = 5, q = 0.5, m = 20)
  expect_spider_invariants(fit)
  expect_named(fit, c("group", "criteria", "selected_group",
                      "id_screening", "thresholds", "meta"))
})

test_that("identical seeds reproduce identical results", {
  dat <- make_data(p = 24)
  a <- spider(dat$y, dat$X, p_max = 4, q = 0.5, m = 15, seed = 7)
  b <- spider(dat$y, dat$X, p_max = 4, q = 0.5, m = 15, seed = 7)
  expect_identical(a$group, b$group)
  expect_identical(a$criteria, b$criteria)
})

test_that("different seeds only change dimensions that were sampled", {
  dat <- make_data(p = 24)
  a <- spider(dat$y, dat$X, p_max = 4, q = 0.5, m = 15, seed = 1)
  b <- spider(dat$y, dat$X, p_max = 4, q = 0.5, m = 15, seed = 2)
  # dimension 1 never samples
  expect_identical(a$group[[1]], b$group[[1]])
  # dimension 2 had more than m candidates, so sampling occurred
  expect_gt(a$meta$n_available[2], 15)
  expect_false(identical(a$group[[2]], b$group[[2]]))
})

test_that("caller's RNG state is not changed", {
  dat <- make_data()
  set.seed(42); r1 <- stats::runif(1)
  set.seed(42); invisible(spider(dat$y, dat$X, p_max = 3, q = 0.5, m = 5))
  r2 <- stats::runif(1)
  expect_identical(r1, r2)
})

test_that("m larger than available candidates evaluates all of them", {
  dat <- make_data(p = 6)
  fit <- spider(dat$y, dat$X, p_max = 3, q = 0.5, m = 1000)
  expect_equal(nrow(fit$group[[2]]), fit$meta$n_available[2])
})

test_that("a single retained singleton stops cleanly without dropping dims", {
  dat <- make_data(p = 10)
  fit <- spider(dat$y, dat$X, p_max = 3, q = 0.1, m = 10)
  expect_equal(length(fit$id_screening), 1)
  expect_equal(fit$meta$stop_reason, "no eligible children")
  expect_true(is.matrix(fit$group[[1]]))
  expect_spider_invariants(fit)
})

test_that("unnamed data-frame columns work", {
  dat <- make_data(p = 6)
  df <- as.data.frame(dat$X)
  names(df) <- NULL
  fit <- spider(dat$y, df, p_max = 3, q = 0.5)
  expect_spider_invariants(fit)
})

test_that("ties at the threshold are all retained", {
  set.seed(3)
  X <- matrix(stats::rnorm(100 * 4), 100, 4)
  X <- cbind(X, X[, 1])              # columns 1 and 5 are identical
  y <- X[, 1] + stats::rnorm(100)
  fit <- spider(y, X, p_max = 1, q = 0.2)
  # q = 0.2 of 5 is 1 model, but the tie means both copies are kept
  expect_setequal(fit$id_screening, c(1L, 5L))
})

test_that("failed or nonfinite scores are stored as NA and never retained", {
  dat <- make_data(p = 6)
  bad <- function(fit) if (length(stats::coef(fit)) == 3) NaN else stats::AIC(fit)
  expect_warning(
    fit <- spider(dat$y, dat$X, p_max = 3, q = 0.5, eval_func = bad),
    "failed"
  )
  expect_true(all(is.na(fit$criteria[[2]])))
  expect_length(fit$selected_group[[2]], 0)
  expect_equal(fit$meta$stop_reason, "no retained models")
  expect_length(fit$meta$warnings, 1)
  expect_spider_invariants(fit)
})

test_that("invalid inputs give informative errors", {
  dat <- make_data(p = 6)
  expect_error(spider(dat$y, dat$X, p_max = 7, q = 0.5), "p_max")
  expect_error(spider(dat$y, dat$X, p_max = 0, q = 0.5), "p_max")
  expect_error(spider(dat$y, dat$X, p_max = 3, q = 0), "q")
  expect_error(spider(dat$y, dat$X, p_max = 3, q = 1.5), "q")
  expect_error(spider(dat$y, dat$X, p_max = 3, q = 0.5, m = 0), "m")
  expect_error(spider(dat$y[-1], dat$X, p_max = 3, q = 0.5), "rows")
  Xna <- dat$X; Xna[1, 1] <- NA
  expect_error(spider(dat$y, Xna, p_max = 3, q = 0.5), "missing")
  yinf <- dat$y; yinf[3] <- Inf
  expect_error(spider(yinf, dat$X, p_max = 3, q = 0.5), "infinite")
  Xinf <- dat$X; Xinf[2, 2] <- -Inf
  expect_error(spider(dat$y, Xinf, p_max = 3, q = 0.5), "infinite")
  expect_error(spider(dat$y, dat$X, p_max = 3, q = 0.5, family = "binomial"),
               "gaussian")
})


test_that("rank-deficient candidates are treated as failed", {
  set.seed(1)
  X <- matrix(stats::rnorm(60 * 3), 60, 3)
  X <- cbind(X, X[, 1])                 # column 4 duplicates column 1
  y <- X[, 1] + stats::rnorm(60)
  expect_warning(fit <- spider(y, X, p_max = 2, q = 1, seed = 1), "rank-deficient")
  g2 <- fit$group[[2]]
  bad <- which(g2[, 1] == 1 & g2[, 2] == 4)
  expect_true(is.na(fit$criteria[[2]][bad]))
  expect_false(bad %in% fit$selected_group[[2]])
  expect_length(fit$criteria[[2]], nrow(g2))   # alignment intact
  expect_spider_invariants(fit)
})

test_that("a one-column matrix y is accepted and cleaned", {
  set.seed(2)
  X <- matrix(stats::rnorm(50 * 4), 50, 4)
  y <- matrix(X[, 1] + stats::rnorm(50), ncol = 1)
  fit <- spider(y, X, p_max = 2, q = 0.5)
  expect_spider_invariants(fit)
  expect_equal(fit$meta$n, 50)
})
