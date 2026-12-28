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
