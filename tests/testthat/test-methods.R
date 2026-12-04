make_fit <- function() {
  set.seed(1)
  X <- matrix(stats::rnorm(200 * 10), 200, 10)
  y <- X[, 1] - X[, 2] + X[, 5] + stats::rnorm(200)
  spider(y, X, p_max = 4, q = 0.5, m = 15)
}

test_that("extract_models has one row per evaluated model and aligns", {
  fit <- make_fit()
  mods <- extract_models(fit)
  expect_named(mods, c("dimension", "predictors", "criterion", "selected", "key"))
  d <- fit$meta$completed_depth
  expect_equal(nrow(mods), sum(vapply(fit$group[seq_len(d)], nrow, integer(1))))
  expect_equal(sum(mods$selected), sum(lengths(fit$selected_group[seq_len(d)])))
  expect_equal(mods$criterion[mods$dimension == 2], fit$criteria[[2]])
  # keys are unique within each dimension
  expect_false(any(duplicated(paste(mods$dimension, mods$key))))
  # key has d - 1 dashes at dimension d
  dashes <- lengths(regmatches(mods$key, gregexpr("-", mods$key)))
  expect_equal(dashes, mods$dimension - 1L)
})

test_that("extract_models rejects non-spider input", {
  expect_error(extract_models(list()), "spider object")
})

test_that("print and summary run and return the right objects", {
  fit <- make_fit()
  expect_output(out <- print(fit), "SPIDER model search")
  expect_identical(out, fit)
  s <- summary(fit)
  expect_s3_class(s, "summary.spider")
  expect_equal(nrow(s$by_dimension), fit$meta$completed_depth)
  expect_equal(s$best$criterion, min(unlist(fit$criteria), na.rm = TRUE))
  expect_output(print(s), "Best overall")
})

test_that("plot methods draw without error", {
  fit <- make_fit()
  pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_invisible(plot(fit))
  expect_invisible(plot(fit, type = "counts"))
  expect_error(plot(fit, type = "nope"))
})
