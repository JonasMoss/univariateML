test_that("the signed squared normal reports the pole for every relevant hold pattern", {
  x <- c(-2, -.5, .25, 1)
  for (held in list(list(), list(sigma = 1), list(mu = .25), list(mu = .25, sigma = 2))) {
    e <- tryCatch(do.call(mlssqnorm, c(list(x), held)), error = identity)
    expect_s3_class(e, "univariateML_nomle")
    expect_identical(e$reason, "unbounded")
  }
  expect_error(mlssqnorm(1, sigma = 0), "sigma")
  expect_error(mlssqnorm(1, mu = Inf), "mu")
  expect_error(mlssqnorm(c(NA_real_, 1)))
  expect_false(univariateML_metadata$mlssqnorm$select_default)
  fits <- model_select(x, c("ssqnorm", "norm"))
  expect_match(attr(fits, "skipped")[["mlssqnorm"]], "unbounded")
})

test_that("the held location gives a unique conditional scale", {
  x <- c(-2, -.5, .25, 1)
  fit <- mlssqnorm(x, mu = 0)
  expect_identical(attr(fit, "fixed"), "mu")
  expect_true(attr(fit, "certified"))
  expect_true(attr(fit, "unique"))
  expect_equal(fit[["sigma"]], mean(abs(x)))
  expect_equal(as.numeric(logLik(fit)), sum(dml(x,fit,log=TRUE)))
  expect_equal(mlssqnorm(rep(2, 3), mu = 1)[["sigma"]], 1)
  fixed <- mlssqnorm(x, mu = 0, sigma = 2)
  expect_equal(attr(logLik(fixed),"df"), 0)
  expect_equal(as.numeric(logLik(fixed)), sum(dml(x,fixed,log=TRUE)))
})

test_that("a signed square has a pole at its median and normal tail probabilities", {
  f <- mlssqnorm(mu = 2, sigma = 3)
  expect_equal(dml(2, f), Inf)
  expect_equal(dml(2, f, log = TRUE), Inf)
  expect_equal(pml(2, f), .5)
  expect_equal(qml(.5, f), 2)
  z <- c(-6, -1, 0, .1, 4)
  expect_equal(pml(2 + 3*z*abs(z), f), pnorm(z), tolerance = 1e-12)
  for (lower in c(TRUE, FALSE)) {
    lp <- c(-.2,-2,-100,-10000)
    q <- qml(lp, f, lower.tail=lower, log.p=TRUE)
    expect_equal(pml(q, f, lower.tail=lower, log.p=TRUE), lp, tolerance=1e-12)
  }
})
