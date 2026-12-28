test_that("VG separates the unrestricted spike from conditional estimates", {
  x <- c(-3, -1, 1, 3)
  for (holds in list(list(), list(alpha = 2, beta = 0), list(lambda = .5),
                     list(lambda = .25, mu = 1), list(mu = -3))) {
    e <- tryCatch(do.call(mlvg, c(list(x = x), holds)), error = identity)
    expect_s3_class(e, "univariateML_nomle")
    expect_match(conditionMessage(e), "unbounded")
  }
  expect_error(mlvg(rep(2, 3), mu = -1), "unbounded")
  expect_error(mlvg(x, lambda = 0), "lambda")
  expect_error(mlvg(x, lambda = 1, alpha = 2, beta = -2), "alpha")
  f <- mlvg(x, lambda = 2, alpha = 2, mu = 0)
  expect_true(attr(f, "certified"))
  expect_equal(f[["beta"]], 0, tolerance = 1e-12)
  expect_identical(attr(f, "fixed"), c("lambda", "alpha", "mu"))
  expect_equal(attr(logLik(f), "df"), 1)
  expect_equal(as.numeric(logLik(f)), sum(dml(x, f, log = TRUE)), tolerance = 1e-12)
})

test_that("VG reproduces Laplace fits and the asymmetric quantile interval", {
  x <- c(-3, -1, 1, 3)
  f <- mlvg(x, lambda = 1, beta = 0)
  g <- mllaplace(x)
  expect_equal(f[["mu"]], g[["mu"]])
  expect_equal(f[["alpha"]], 1 / g[["sigma"]])
  expect_false(attr(f, "unique"))
  expect_equal(dml(x, f, log = TRUE), dml(x, g, log = TRUE), tolerance = 1e-12)
  a <- mlvg(x, lambda = 1, alpha = 2, beta = 1)
  expect_false(attr(a, "unique"))
  expect_equal(a[["mu"]], -2)
})

test_that("VG density, gamma difference probabilities and log quantiles agree", {
  d <- getFromNamespace("dvg", "univariateML")
  p <- getFromNamespace("pvg", "univariateML")
  q <- getFromNamespace("qvg", "univariateML")
  for (l in c(.25, .5, .75, 2)) {
    expect_equal(p(1, l, 2, .6, 1), pbeta(.35, l, l), tolerance = 1e-12)
    expect_identical(is.infinite(d(1, l, 2, .6, 1)), l <= .5)
    y <- c(-3, -.5, 2, 6)
    expected <- l*log(1.82)-lgamma(l)+log(2/pi)/2+.6*y+
      (l-.5)*log(abs(y)/2)+log(besselK(2*abs(y), l-.5))
    expect_equal(d(y, l, 2, .6, 0, log = TRUE), expected, tolerance = 1e-11)
    for (lower in c(FALSE, TRUE)) {
      lp <- c(-.01, -2, -40, -800, -10000)
      x <- q(lp, l, 2, .6, 0, lower.tail = lower, log.p = TRUE)
      expect_equal(p(x, l, 2, .6, 0, lower.tail = lower, log.p = TRUE), lp, tolerance = 1e-11)
    }
  }
})
