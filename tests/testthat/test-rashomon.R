make_fit <- function() {
  set.seed(1)
  X <- matrix(stats::rnorm(200 * 10), 200, 10)
  y <- X[, 1] - X[, 2] + X[, 5] + stats::rnorm(200)
  spider(y, X, p_max = 5, q = 0.5, m = 20)
}

test_that("rashomon_set keeps exactly the models within delta of the best", {
  fit <- make_fit()
  mods <- extract_models(fit)
  best <- min(mods$criterion, na.rm = TRUE)
  rs <- rashomon_set(fit, delta = 2)
  expect_true(all(rs$criterion - best <= 2 + 1e-8))
  expect_equal(nrow(rs), sum(mods$criterion - best <= 2 + 1e-8, na.rm = TRUE))
  expect_equal(rs$delta_criterion[1], 0)
  expect_false(is.unsorted(rs$criterion))
})

test_that("rashomon_set grows with delta and validates input", {
  fit <- make_fit()
  expect_lte(nrow(rashomon_set(fit, 0)), nrow(rashomon_set(fit, 10)))
  expect_equal(nrow(rashomon_set(fit, Inf)), nrow(extract_models(fit)))
  expect_error(rashomon_set(fit, -1), "delta")
  expect_error(rashomon_set(list(), 2), "spider object")
})

test_that("jaccard_matrix matches hand calculations", {
  D <- jaccard_matrix(list(c(1, 2), c(1, 3), c(4, 5), c(2, 1)))
  expect_equal(D[1, 2], 1 - 1 / 3)   # {1,2} vs {1,3}: share 1 of 3
  expect_equal(D[1, 3], 1)           # no overlap
  expect_equal(D[1, 4], 0)           # same set, different order
  expect_true(isSymmetric(D))
  expect_equal(unname(diag(D)), rep(0, 4))
})

test_that("jaccard_matrix accepts extract_models() output", {
  fit <- make_fit()
  rs <- rashomon_set(fit, delta = 10)
  D <- jaccard_matrix(rs)
  expect_equal(dim(D), c(nrow(rs), nrow(rs)))
  expect_equal(rownames(D), rs$key)
  expect_error(jaccard_matrix(data.frame(a = 1)), "key")
})

test_that("jaccard_diversity averages distinct pairs", {
  expect_equal(jaccard_diversity(list(c(1, 2), c(1, 3), c(4, 5))),
               mean(c(2 / 3, 1, 1)))
  expect_true(is.na(jaccard_diversity(list(c(1, 2)))))
})

test_that("predictor_frequency counts inclusion correctly", {
  pf <- predictor_frequency(list(c(1, 2), c(1, 3), c(1, 2, 4)))
  expect_equal(pf$position[1], 1L)
  expect_equal(pf$count[pf$position == 1], 3L)
  expect_equal(pf$count[pf$position == 2], 2L)
  expect_equal(pf$proportion[pf$position == 4], 1 / 3)
  fit <- make_fit()
  pf2 <- predictor_frequency(rashomon_set(fit, 4), fit)
  expect_true(all(pf2$predictor %in% fit$meta$predictor_names))
})
