test_that("Sichel counts agree with the Bessel formula and PIG subfamily", {
  d <- getFromNamespace("dsichel", "univariateML")
  y <- 0:12
  lambda <- 1.25
  p <- (.5)^(lambda / 2) * (.75)^(y / 2) * besselK(sqrt(12), lambda + y) /
    (factorial(y) * besselK(sqrt(6), lambda))
  expect_equal(d(y, lambda, 3, 2), p, tolerance = 1e-12)
  x <- c(0, 0, 0, 1, 1, 2, 3, 3, 5, 9, 14)
  held <- mlsichel(x, lambda = -.5)
  expect_identical(attr(held, "fixed"), "lambda")
  expect_equal(held[["chi"]], mlpig(x)[["shape"]], tolerance = 1e-10)
  expect_equal(held[["chi"]]/held[["psi"]], mean(x)^2, tolerance = 1e-10)
  expect_false(attr(held, "certified"))
  expect_identical(attr(held, "unique"), NA)
  expect_equal(as.numeric(logLik(held)), sum(dml(x, held, log = TRUE)), tolerance = 1e-12)
  free <- mlsichel(x)
  z <- sqrt(free[["chi"]] * free[["psi"]])
  index <- free[["lambda"]]
  marginal <- sqrt(free[["chi"]] / free[["psi"]]) *
    besselK(z, index + 1) / besselK(z, index)
  expect_equal(marginal, mean(x), tolerance = 1e-10)
})

test_that("Sichel limits carry the compatible model and its coefficients", {
  a <- tryCatch(mlsichel(c(1, 1, 2)), univariateML_limit = identity)
  expect_true(a$certified)
  expect_identical(a$model, "pois")
  expect_equal(unname(a$estimates), 4/3)
  b <- tryCatch(mlsichel(c(0, 0, 0), lambda = 2, psi = 2),
                univariateML_limit = identity)
  expect_true(b$certified)
  expect_identical(b$model, "nbinom")
  expect_equal(unname(b$estimates), c(2, .5))
  expect_equal(b$limit_loglik, -6 * log(2))
  expect_error(mlsichel(0:3, chi = 0), "chi")
  expect_error(mlsichel(c(0, 1, 9), iterlim = 1), "iterlim")
})
