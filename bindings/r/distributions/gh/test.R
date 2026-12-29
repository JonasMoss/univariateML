test_that("GH detects the unrestricted density spike and tied observations", {
  x <- c(-1, 0, 0, 0, 1)
  for (holds in list(list(), list(alpha = 2), list(beta = -.5), list(alpha = 2, beta = .5),
                     list(lambda = 0), list(lambda = .5), list(lambda = -.7, mu = 0))) {
    stop <- tryCatch(do.call(mlgh, c(list(x = x), holds)), error = identity)
    expect_s3_class(stop, "univariateML_nomle")
    expect_match(conditionMessage(stop), "unbounded")
  }
  expect_error(mlgh(c(1, 2), alpha = 1, beta = 1), "alpha")
  expect_error(mlgh(x, delta = 0), "delta")
  expect_error(mlgh(x, lambda = 2, alpha = 1, delta = 1, mu = 2, iterlim = 1), "converge")
})

test_that("GH tilt-only fits are certified and retain the actual holds", {
  x <- c(-2, -1, 0, 1, 2)
  f <- mlgh(x, lambda = 2, alpha = 2, delta = 1, mu = 0)
  expect_true(attr(f, "certified"))
  expect_true(attr(f, "unique"))
  expect_equal(f[["beta"]], 0, tolerance = 1e-12)
  expect_identical(attr(f, "fixed"), c("lambda", "alpha", "delta", "mu"))
  expect_equal(attr(logLik(f), "df"), 1)
  expect_equal(as.numeric(logLik(f)), sum(dml(x, f, log = TRUE)), tolerance = 1e-12)
  e <- tryCatch(mlgh(c(-1, 1), lambda = 1, mu = 0), univariateML_limit = identity)
  expect_true(e$certified)
  expect_identical(e$model, "norm")
  expect_equal(unname(e$estimates), c(0, 1))
})

test_that("GH separates an unresolved interior tilt from a proper limit", {
  for (s in c(-1, 1)) {
    e <- tryCatch(mlgh(rep(s*90, 3), lambda = -1.01, alpha = 2, delta = 1, mu = 0),
                  error = identity)
    expect_s3_class(e, "univariateML_numerical")
    expect_match(conditionMessage(e), "interior")
    f <- mlgh(rep(s*1.9999998, 3), lambda = -1.5, alpha = 2, delta = 1, mu = 0)
    expect_true(attr(f, "certified"))
    expect_identical(f[["beta"]], s*(2-11*.Machine$double.eps))
  }
})

test_that("GH avoids overflow in the log-variance mode", {
  d <- getFromNamespace("dgh", "univariateML")
  p <- getFromNamespace("pgh", "univariateML")
  a <- 1.189927540977816e82
  b <- -1.1899275409778158e82
  x <- -7.070762680948423e89
  ref <- -2.90405341369196146e127
  expect_equal(d(x, -a, a, b, a, -a, log = TRUE)/ref, 1, tolerance = 1e-11)
  expect_equal(p(x, -a, a, b, a, -a, lower.tail = FALSE, log.p = TRUE)/ref, 1, tolerance = 1e-11)
})

test_that("GH resolves quantiles far inside the initial scale", {
  q <- getFromNamespace("qgh", "univariateML")
  z <- 3.5889952566836855e-73
  p <- c(.546096186597905, .49148656793811457)
  ref <- c(-2.26875961590729614e-60, 9.00727407954652413e-71)
  expect_equal(q(p, z, 2*z, z, z, -z, lower.tail = FALSE)/ref, c(1, 1), tolerance = 1e-10)
})

test_that("GH distinguishes drift spikes and the two proper limiting laws", {
  expect_error(mlgh(c(-3, -1, 1, 3), lambda = .75), "unbounded")
  expect_error(mlgh(c(0, 0, 1, 2, 3), lambda = -.6), "unbounded")
  expect_error(mlgh(rep(1, 3), lambda = 2, delta = 1, mu = 0), "unbounded")
  y <- 0:2
  r <- sqrt(1 + y^2)
  density <- exp(2*y)*2*(2/r)^2.5*besselK(2*r, 2.5)/(4*sqrt(2*pi))
  for (sign in c(-1, 1)) {
    e <- tryCatch(mlgh(sign*y, lambda = -2, alpha = 2, delta = 1, mu = 0),
                  univariateML_limit = identity)
    expect_true(e$certified)
    expect_identical(e$model, "unavailable:gh-skew-t")
    expect_equal(e$estimates, c(lambda = -2, beta = sign*2, delta = 1, mu = 0))
    expect_equal(e$limit_loglik, sum(log(density)), tolerance = 1e-12)
  }
  e <- tryCatch(mlgh(rep(1, 3), lambda = 2, alpha = 2, mu = 1),
                univariateML_limit = identity)
  expect_true(e$certified)
  expect_identical(e$model, "vg")
  expect_equal(e$estimates, c(lambda = 2, alpha = 2, beta = 0, mu = 1))
  expect_equal(e$limit_loglik, -3*log(2), tolerance = 1e-12)
  f <- mlgh(-2:2, lambda = 2, alpha = 2, beta = 0, delta = 1)
  expect_true(attr(f, "certified"))
  expect_true(attr(f, "unique"))
})

test_that("GH uses the independent Bessel density and inverts deep log tails", {
  d <- getFromNamespace("dgh", "univariateML")
  p <- getFromNamespace("pgh", "univariateML")
  q <- getFromNamespace("qgh", "univariateML")
  x <- c(-8, -2, 0, 1, 5)
  lambda <- .25
  gamma <- sqrt(4 - .5^2)
  r <- sqrt(1 + x^2)
  expected <- gamma^lambda / (sqrt(2*pi)*besselK(gamma, lambda)) *
    exp(.5*x)*(r/2)^(lambda-.5)*besselK(2*r, lambda-.5)
  expect_equal(d(x, lambda, 2, .5, 1, 0), expected, tolerance = 1e-11)
  expect_equal(p(x, lambda, 2, .5, 1, 0),
               p(-x, lambda, 2, -.5, 1, 0, lower.tail = FALSE), tolerance = 1e-11)
  for (lower in c(FALSE, TRUE)) {
    target <- c(-.01, -1, -40, -800, -10000)
    values <- q(target, lambda, 2, .5, 1, 0, lower.tail = lower, log.p = TRUE)
    expect_equal(p(values, lambda, 2, .5, 1, 0, lower.tail = lower, log.p = TRUE),
                 target, tolerance = 1e-11)
  }
  expect_gt(q(-log(2), 0, 1, 0, 1, 0, log.p = TRUE), 0)
})

test_that("GH index one respects each classical hyperbolic hold pattern", {
  x <- c(-3, -1, 0, .25, 1, 2, 6)
  pars <- list(alpha = 2, beta = .5, delta = 1, mu = 0)
  for (mask in 0:15) {
    args <- c(list(x = x), pars[as.logical(intToBits(mask)[1:4])])
    direct <- tryCatch(do.call(mlhyperbolic, args), univariateML_limit = identity)
    gh <- tryCatch(do.call(mlgh, c(list(lambda = 1), args)), univariateML_limit = identity)
    expect_identical(class(gh), class(direct))
    if (inherits(direct, "univariateML_limit")) {
      expect_identical(gh$model, direct$model)
      expect_identical(gh$estimates, direct$estimates)
      expect_identical(gh$limit_loglik, direct$limit_loglik)
      expect_identical(gh$certified, direct$certified)
    } else {
      expect_identical(as.numeric(gh)[-1], as.numeric(direct))
      expect_equal(as.numeric(logLik(gh)), as.numeric(logLik(direct)), tolerance = 1e-12)
      expect_identical(attr(gh, "certified"), attr(direct, "certified"))
      expect_identical(attr(gh, "unique"), attr(direct, "unique"))
    }
  }
})

test_that("GH reproduces the classical hyperbolic and NIG laws", {
  x <- c(-8, -2, 0, 1, 5)
  for (index in c(1, -.5)) {
    fn <- if (index == 1) mlhyperbolic else mlnig
    gh <- mlgh(x, lambda = index, alpha = 2, beta = .5, delta = 1, mu = 0)
    special <- fn(x, alpha = 2, beta = .5, delta = 1, mu = 0)
    expect_equal(dml(x, gh, log = TRUE), dml(x, special, log = TRUE), tolerance = 1e-12)
    expect_equal(pml(x, gh), pml(x, special), tolerance = 1e-12)
    expect_equal(as.numeric(logLik(gh)), as.numeric(logLik(special)), tolerance = 1e-12)
  }
})
