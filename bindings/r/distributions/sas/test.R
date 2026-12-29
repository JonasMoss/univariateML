test_that("SAS distinguishes spikes, finite suprema and conditional fits", {
  x <- c(-3, -1, 0, .25, 1, 2, 6)
  for (held in list(list(), list(epsilon = 1), list(mu = .25), list(mu = -1, epsilon = 0))) {
    e <- tryCatch(do.call(mlsas, c(list(x = x), held)), error = identity)
    expect_s3_class(e, "univariateML_nomle")
    expect_match(conditionMessage(e), "unbounded")
  }
  expect_error(mlsas(rep(2, 3), mu = -1, sigma = 2), "unbounded")
  expect_error(mlsas(rep(2, 3), mu = -1, delta = 1), "not attained")
  expect_error(mlsas(x, sigma = 0), "sigma")
  expect_error(mlsas(x, delta = -1), "delta")
  expect_error(mlsas(x, mu = 0, sigma = 1, iterlim = 1), "converge|iterlim")
  f <- mlsas(x, mu = 0, sigma = 1)
  expect_true(attr(f, "certified"))
  expect_true(attr(f, "unique"))
  expect_identical(attr(f, "fixed"), c("mu", "sigma"))
  expect_equal(attr(logLik(f), "df"), 2)
  expect_equal(as.numeric(logLik(f)), sum(dml(x, f, log = TRUE)), tolerance = 1e-12)
  mirrored <- mlsas(10 - 8*x, mu = 10, sigma = 8)
  expect_equal(mirrored[["epsilon"]], -f[["epsilon"]], tolerance = 1e-11)
  expect_equal(mirrored[["delta"]], f[["delta"]], tolerance = 1e-11)
})

test_that("SAS reports fitted limits for diverging and vanishing scale", {
  for (e in list(NULL, 0)) {
    f <- tryCatch(mlsas(c(-1, 1), mu = 0, epsilon = e), univariateML_limit = identity)
    expect_true(f$certified)
    expect_identical(f$model, "unavailable:asinh-normal")
    expect_equal(f$estimates, c(location = 0, scale = 1.0121811951102258), tolerance = 1e-12)
    expect_equal(f$limit_loglik, -2.3507911012643774, tolerance = 1e-12)
  }
  for (s in c(-1, 1)) {
    f <- tryCatch(mlsas(s*c(1, 1.1, 1.2), mu = 0, delta = 1), univariateML_limit = identity)
    expect_true(f$certified)
    expect_identical(f$model, if (s > 0) "unavailable:translated-exp-asinh-normal" else "unavailable:reflected-exp-asinh-normal")
    expect_equal(f$estimates, c(mu = 0, log_median = .09116220971091267, log_scale = 1), tolerance = 1e-12)
    expect_equal(f$limit_loglik, -3.0344818668049953, tolerance = 1e-12)
  }
  expect_error(mlsas(c(1, 2), mu = 0), class = "univariateML_limit")
  expect_error(mlsas(rep(2, 3), mu = 0, epsilon = 0), class = "univariateML_limit")
  expect_error(mlsas(c(-1, 1), mu = 0, iterlim = 1), "iterlim")
  x <- c(-3, -1, 0, .25, 1, 2, 6)
  expect_true(attr(mlsas(x, mu = 0, epsilon = 0, delta = .4), "certified"))
  expect_true(attr(mlsas(x, epsilon = 0, delta = 1.2), "certified"))
})

test_that("SAS recovers normal fits and preserves deep log tails", {
  x <- c(-3, -1, 0, .25, 1, 2, 6)
  f <- mlsas(x, epsilon = 0, delta = 1)
  g <- mlnorm(x)
  expect_true(attr(f, "certified"))
  expect_equal(f[["mu"]], g[["mean"]])
  expect_equal(f[["sigma"]], g[["sd"]])
  expect_equal(dml(x, f, log = TRUE), dml(x, g, log = TRUE))
  p <- getFromNamespace("psas", "univariateML")
  q <- getFromNamespace("qsas", "univariateML")
  for (lower in c(TRUE, FALSE)) {
    lp <- c(-.01, -2, -40, -800, -10000)
    y <- q(lp, -1, 2, .6, .7, lower.tail = lower, log.p = TRUE)
    expect_equal(p(y, -1, 2, .6, .7, lower.tail = lower, log.p = TRUE), lp, tolerance = 1e-11)
    expect_equal(p(-y, 1, 2, -.6, .7, lower.tail = !lower, log.p = TRUE), lp, tolerance = 1e-11)
  }
})
