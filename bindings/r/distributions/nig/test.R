test_that("NIG evaluates both tails and rejects the joint-domain boundary", {
  p <- getFromNamespace("pnig", "univariateML")
  q <- getFromNamespace("qnig", "univariateML")
  x <- c(.25, 1, 500)
  lp <- p(x, 2, .5, 1, 0, lower.tail=FALSE, log.p=TRUE)
  expect_lt(lp[3L], -745)
  expect_equal(q(lp, 2, .5, 1, 0, lower.tail=FALSE, log.p=TRUE), x,
               tolerance=1e-10)
  expect_warning(bad <- p(0, 1, c(-1, 1), 1, 0), "NaNs produced")
  expect_true(all(is.nan(bad)))
})

test_that("NIG inverse accepts an accurate probability near zero", {
  p <- getFromNamespace("pnig", "univariateML")
  q <- getFromNamespace("qnig", "univariateML")
  lp <- -0.460132761607853
  x <- q(lp, 2, .5, 1, 0, lower.tail=FALSE, log.p=TRUE)
  expect_true(is.finite(x))
  expect_true(abs(p(x, 2, .5, 1, 0, lower.tail=FALSE, log.p=TRUE) - lp) <= 1e-12 * abs(lp))
})

test_that("NIG limit payload uses observation-scale parameters in both orientations", {
  x <- c(-1, -.9, -.2, .1, .3, .7, 1.9)
  for (sign in c(1, -1)) {
    y <- 11 + 4*sign*x
    e <- tryCatch(mlnig(y), univariateML_limit = identity)
    expect_s3_class(e, "univariateML_limit")
    model <- if (sign == 1) "translated" else "reflected"
    expect_identical(e$model, paste0("unavailable:", model, "-inverse-gaussian"))
    expect_false(e$certified)
    expect_named(e$estimates, c("threshold", "mean_distance", "shape"))
    expect_identical(e$candidates$model, e$model)
    z <- sign*(y-e$estimates[["threshold"]])
    expect_true(all(z > 0))
    mean <- e$estimates[["mean_distance"]]
    shape <- e$estimates[["shape"]]
    expected <- sum((log(shape)-log(2*pi)-3*log(z))/2 -
                      shape*(z-mean)^2/(2*z*mean^2))
    expect_equal(e$limit_loglik, expected, tolerance=1e-10)
  }
})

test_that("NIG preserves supplied coefficients and reports proved stops", {
  x <- c(-4, -1, -.5, -.2, 0, .2, .5, 1, 4)
  f <- mlnig(x, alpha=2, beta=0, delta=1, mu=0)
  expect_identical(as.numeric(f), c(2, 0, 1, 0))
  expect_identical(attr(f, "fixed"), c("alpha", "beta", "delta", "mu"))
  expect_error(mlnig(x, alpha=1, beta=1), "abs")
  expect_error(mlnig(c(0, 0, 1, 2, 3)), class="univariateML_nomle")
  e <- tryCatch(mlnig(c(-2, -2, 2, 2), mu=0), univariateML_limit=identity)
  expect_true(e$certified)
  expect_identical(e$model, "norm")
})
