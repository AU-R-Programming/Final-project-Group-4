# CV-SPIDER: the variant uses k-fold cross-validated RMSE as the
# criterion, passed through eval_func. These tests check that it runs,
# keeps the object valid, and leaves the baseline unchanged.

make_cv_score <- function(folds) {
  function(model) {
    Xm <- stats::model.matrix(model)
    yv <- stats::model.response(stats::model.frame(model))
    pred <- numeric(length(yv))
    for (k in unique(folds)) {
      val <- folds == k
      f <- stats::lm.fit(Xm[!val, , drop = FALSE], yv[!val])
      if (anyNA(f$coefficients)) return(NA_real_)
      pred[val] <- drop(Xm[val, , drop = FALSE] %*% f$coefficients)
    }
    sqrt(mean((yv - pred)^2))
  }
}

make_variant_data <- function() {
  set.seed(10)
  X <- matrix(stats::rnorm(150 * 8), 150, 8)
  y <- X[, 1] - X[, 2] + stats::rnorm(150)
  set.seed(11)
  folds <- sample(rep(1:5, length.out = 150))
  list(X = X, y = y, folds = folds)
}

test_that("CV-SPIDER runs and returns a valid spider object", {
  dat <- make_variant_data()
  cv_score <- make_cv_score(dat$folds)
  fit <- spider(dat$y, dat$X, p_max = 3, q = 0.5, m = 10,
                eval_func = cv_score, seed = 1)
  expect_s3_class(fit, "spider")
  for (d in seq_len(fit$meta$completed_depth)) {
    expect_equal(ncol(fit$group[[d]]), d)
    expect_length(fit$criteria[[d]], nrow(fit$group[[d]]))
    expect_true(all(fit$criteria[[d]][fit$selected_group[[d]]] <=
                      fit$thresholds[d] + 1e-8))
  }
  expect_equal(fit$meta$criterion, "cv_score")
})

test_that("CV-SPIDER scores are cross-validated RMSE values", {
  dat <- make_variant_data()
  cv_score <- make_cv_score(dat$folds)
  fit <- spider(dat$y, dat$X, p_max = 2, q = 0.5,
                eval_func = cv_score, seed = 1)
  # score for {x1} computed by hand must match the stored criterion
  manual <- cv_score(stats::lm(y ~ x1, data = data.frame(y = dat$y, x1 = dat$X[, 1])))
  expect_equal(fit$criteria[[1]][1], manual)
  # CV RMSE is on the scale of y, far below the AIC scale
  expect_true(all(fit$criteria[[1]] > 0 & fit$criteria[[1]] < 10))
  # the true signal predictors are screened in
  expect_true(all(c(1L, 2L) %in% fit$id_screening))
})

test_that("the baseline (default AIC) is unchanged by the variant", {
  dat <- make_variant_data()
  base <- spider(dat$y, dat$X, p_max = 3, q = 0.5, m = 10, seed = 1)
  aic  <- spider(dat$y, dat$X, p_max = 3, q = 0.5, m = 10,
                 eval_func = stats::AIC, seed = 1)
  expect_identical(base$group, aic$group)
  expect_identical(base$criteria, aic$criteria)
})

test_that("CV-SPIDER and AIC-SPIDER evaluate the same number of models (equal budget)", {
  dat <- make_variant_data()
  cv_score <- make_cv_score(dat$folds)
  a <- spider(dat$y, dat$X, p_max = 3, q = 0.5, m = 5, seed = 1)
  b <- spider(dat$y, dat$X, p_max = 3, q = 0.5, m = 5,
              eval_func = cv_score, seed = 1)
  expect_equal(sum(lengths(a$criteria)), sum(lengths(b$criteria)))
})
