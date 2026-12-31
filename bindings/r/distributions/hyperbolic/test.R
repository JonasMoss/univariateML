test_that("hyperbolic probability functions use the classical normalization", {
  d <- getFromNamespace("dhyperbolic", "univariateML")
  p <- getFromNamespace("phyperbolic", "univariateML")
  x <- c(-4, -.5, 0, 1, 4)
  g <- sqrt(2^2 - .5^2)
  density <- g / (4 * 1.3 * besselK(1.3 * g, 1)) *
    exp(.5 * x - 2 * sqrt(1.3^2 + x^2))
  expect_equal(d(x + .25, 2, .5, 1.3, .25), density, tolerance = 1e-12)
  expect_equal(p(x + .25, 2, .5, 1.3, .25),
               p(.25 - x, 2, -.5, 1.3, .25, lower.tail = FALSE),
               tolerance = 1e-12)
})

test_that("hyperbolic tail inversion preserves log probabilities below underflow", {
  p <- getFromNamespace("phyperbolic", "univariateML")
  q <- getFromNamespace("qhyperbolic", "univariateML")
  target <- c(-1, -40, -800, -1000)
  for (lower in c(FALSE, TRUE)) {
    x <- q(target, 2, 1.95, .3, -.1, lower.tail = lower, log.p = TRUE)
    expect_true(all(is.finite(x)))
    expect_equal(p(x, 2, 1.95, .3, -.1, lower.tail = lower, log.p = TRUE),
                 target, tolerance = 1e-11)
  }
})

test_that("hyperbolic fits retain holds and distinguish local and certified fits", {
  x <- c(-3, -1, 0, .25, 1, 2, 6)
  local <- mlhyperbolic(x, delta = 1)
  expect_identical(attr(local, "fixed"), "delta")
  expect_identical(attr(local, "unique"), NA)
  expect_false(attr(local, "certified"))
  expect_equal(as.numeric(local), c(.6393902381733, .1511039567916, 1, -.1798762793737),
               tolerance = 1e-10)
  direct <- mlhyperbolic(x, delta = 1, mu = 0)
  expect_true(attr(direct, "certified"))
  expect_true(attr(direct, "unique"))
  expect_identical(attr(direct, "fixed"), c("delta", "mu"))
  expect_error(mlhyperbolic(x, alpha = 1, beta = 1), "abs")
  expect_error(mlhyperbolic(rep(2, 4)), class = "univariateML_nomle")
})

test_that("hyperbolic limits respect the supplied location", {
  normal <- tryCatch(mlhyperbolic(c(-1, 1), mu = 0), univariateML_limit = identity)
  expect_true(normal$certified)
  expect_identical(normal$model, "norm")
  expect_equal(unname(normal$estimates), c(0, 1))
  x <- c(0, 0, 0, 1, 3)
  endpoint <- tryCatch(mlhyperbolic(x), univariateML_limit = identity)
  expect_true(endpoint$certified)
  expect_identical(endpoint$model, "unavailable:translated-exponential")
  side <- tryCatch(mlhyperbolic(x, mu = -.1), univariateML_limit = identity)
  expect_false(side$certified)
  expect_identical(side$model, "unavailable:translated-gig-one")
  expect_identical(side$estimates[["mu"]], -.1)
  expect_equal(side$limit_loglik, -4.467197973592, tolerance = 1e-10)
})
