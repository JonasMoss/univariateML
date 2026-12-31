test_that("GIG uses the Bessel normalizer and can invert log tails below underflow", {
  d <- getFromNamespace("dgig", "univariateML")
  p <- getFromNamespace("pgig", "univariateML")
  q <- getFromNamespace("qgig", "univariateML")
  x <- c(.1, .5, 1, 2, 4)
  k <- 1.25
  density <- (3/2)^(k/2) * x^(k-1) * exp(-1/x-1.5*x) / (2*besselK(sqrt(6), k))
  expect_equal(d(x, k, 2, 3), density, tolerance = 1e-12)
  expect_equal(p(x, k, 2, 3), p(1/x, -k, 3, 2, lower.tail = FALSE), tolerance = 1e-12)
  for (lower in c(FALSE, TRUE)) {
    target <- c(-.01, -1, -40, -800, -10000)
    values <- q(target, k, 2, 3, lower.tail = lower, log.p = TRUE)
    expect_equal(p(values, k, 2, 3, lower.tail = lower, log.p = TRUE), target,
                 tolerance = 1e-11)
  }
  expect_identical(p(2, 0, 4e100, 1e100), .5)
  z <- 9.260541887984375e-61
  prob <- 1.6427283930225955e-7
  ref <- 5.912480851658113e-62
  expect_equal(q(prob, -z, z, z)/ref, 1, tolerance = 1e-11)
  expect_equal(q(prob, z, z, z, lower.tail = FALSE)*ref, 1, tolerance = 1e-11)
})

test_that("GIG reports the actual holds, likelihood and degrees of freedom", {
  x <- c(.2, .5, 1, 1.25, 3, 5)
  values <- list(lambda = .5, chi = 1, psi = 1)
  for (mask in 0:7) {
    held <- names(values)[as.logical(bitwAnd(mask, 2^(0:2)))]
    f <- do.call(mlgig, c(list(x = x), values[held]))
    expect_setequal(attr(f, "fixed"), held)
    for (name in held) expect_identical(f[[name]], values[[name]])
    expect_equal(attr(logLik(f), "df"), 3 - length(held))
    expect_equal(as.numeric(logLik(f)), sum(dml(x, f, log = TRUE)), tolerance = 1e-12)
    if (mask < 7) {
      expect_true(attr(f, "certified"))
      expect_true(attr(f, "unique"))
    }
  }
  fit <- mlgig(x)
  expect_equal(as.numeric(mlgig(1/x)), c(-fit[[1]], fit[[3]], fit[[2]]), tolerance = 1e-10)
  ig <- mlinvgauss(x)
  f <- mlgig(x, lambda = -.5)
  expect_equal(as.numeric(f), c(-.5, ig[["shape"]], ig[["shape"]]/ig[["mean"]]^2),
               tolerance = 1e-10)
})

test_that("GIG reports the correct limiting coefficients and likelihood", {
  x <- c(1, 3, 3, 3)
  a <- tryCatch(mlgig(x), univariateML_limit = identity)
  b <- tryCatch(mlgig(1/x), univariateML_limit = identity)
  expect_true(a$certified)
  expect_true(b$certified)
  expect_identical(a$model, "gamma")
  expect_identical(b$model, "invgamma")
  g <- mlgamma(x)
  expect_equal(unname(a$estimates), as.numeric(g), tolerance = 1e-10)
  expect_equal(unname(b$estimates), c(g[[1]], 1/g[[2]]), tolerance = 1e-10)
  expect_equal(a$limit_loglik, as.numeric(logLik(g)), tolerance = 1e-12)
  expect_equal(b$limit_loglik, a$limit_loglik + 2*sum(log(x)), tolerance = 1e-12)
  expect_error(mlgig(rep(1, 3), lambda = 2, psi = 2), class = "univariateML_limit")
  expect_error(mlgig(rep(1, 3), lambda = -2, chi = 2), class = "univariateML_limit")
})

test_that("GIG distinguishes concentration, invalid inputs and solver failures", {
  expect_error(mlgig(c(0, 1)), "support")
  expect_error(mlgig(1:3, chi = 0), "chi")
  expect_error(mlgig(1:3, psi = -1), "psi")
  expect_error(mlgig(1:3, lambda = Inf), "finite scalar")
  expect_error(mlgig(1:3, iterlim = 1), "converge")
  expect_error(mlgig(rep(2, 3)), class = "univariateML_nomle")
  expect_error(mlgig(rep(2, 3), chi = 2), class = "univariateML_nomle")
  expect_s3_class(mlgig(rep(2, 3), chi = 2, psi = 1), "univariateML")
})
