test_that("PGW natural upper tails retain accuracy after extreme rescaling", {
  p <- getFromNamespace("ppgw", "univariateML")
  # Independent 1000-digit references in the PGW job's check-ranges.json.
  points <- list(
    c(x=3e-300, scale=1e-300, shape=1.0, exponent=4.7256055559161645, upper=2.6801379583380074e-304),
    c(x=6.551080335043532e-308, scale=1.0, shape=1.0, exponent=9.999999999999807e+307, upper=2.680137958338261e-304),
    c(x=9.999999999999998e+199, scale=1e+200, shape=3e+18, exponent=1.8188645488006158e+222, upper=2.6801379583375254e-304),
    c(x=3e+300, scale=1e+300, shape=5.963050297740191, exponent=1.0, upper=9.859676543765704e-305)
  )
  for (point in points) {
    got <- p(point[["x"]], point[["scale"]], point[["shape"]], point[["exponent"]], lower.tail=FALSE)
    expect_true(is.finite(got) && abs(got/point[["upper"]]-1)<=1e-10,
                info=paste(point,collapse=", "))
  }
})

test_that("PGW inverse failures and exact centers survive the R shell", {
  q <- getFromNamespace("qpgw", "univariateML")
  expect_warning(bad <- q(-3.000000004,1e-308,1e-12,2,lower.tail=FALSE,log.p=TRUE),
                 "NaNs produced")
  expect_true(is.nan(bad))
  expect_identical(q(-1,2,1e-308,1,lower.tail=FALSE,log.p=TRUE),2)
  cmin <- .Machine$double.xmin*.Machine$double.eps
  got <- q(-744.8065848419628,1,1e-4,cmin,log.p=TRUE)
  expect_lt(abs(got/1.0000000013261663-1),1e-9)
})

test_that("PGW reports the exact held subset, likelihood and dimensions", {
  x <- c(1, 2, 4, 4, 4, 8)
  values <- list(scale = 2, shape = 1.5, exponent = 2.5)
  for (mask in 0:7) {
    held <- names(values)[as.logical(bitwAnd(mask, 2^(0:2)))]
    f <- do.call(mlpgw, c(list(x = x), values[held]))
    expect_setequal(attr(f, "fixed"), held)
    for (name in held) expect_identical(f[[name]], values[[name]])
    expect_equal(attr(logLik(f), "df"), 3 - length(held))
    expect_equal(as.numeric(logLik(f)), sum(dml(x, f, log = TRUE)), tolerance = 1e-12)
    if (mask < 7) {
      expect_true(attr(f, "certified"))
      expect_true(attr(f, "unique"))
    }
  }
  expect_equal(as.numeric(mlpgw(x)), c(3.73245537946567, 1.94452451532915,
                                       .829314314683401), tolerance = 1e-10)
})

test_that("PGW exponent one reduces to Weibull in fitting and prediction", {
  x <- c(.4, .7, 1.2, 1.3, 2.4, 2.8, 4, 6)
  fit <- mlpgw(x, exponent = 1)
  w <- mlweibull(x)
  expect_equal(unname(fit[c("shape", "scale")]), unname(w[c("shape", "scale")]))
  expect_equal(dml(x, fit, log = TRUE), dml(x, w, log = TRUE), tolerance = 1e-12)
  expect_equal(pml(x, fit), pml(x, w), tolerance = 1e-12)
  frozen <- mlpgw(scale = 2, shape = 1.5, exponent = 2.5)
  p <- c(.01, .2, .5, .9, .99)
  expect_equal(pml(qml(p, frozen), frozen), p, tolerance = 1e-12)
  set.seed(130)
  expect_true(all(rml(25, frozen) > 0))
})

test_that("PGW reports both limiting laws and the exact endpoint penalty", {
  x <- c(1, 1, 2, 4)
  t <- tryCatch(mlpgw(x), error = identity)
  h <- tryCatch(mlpgw(x, scale = 1), error = identity)
  for (e in list(t, h)) {
    expect_s3_class(e, "univariateML_limit")
    expect_identical(e$model, "unavailable:threshold-weibull")
    expect_true(e$certified)
    expect_equal(e$estimates[["threshold"]], 1)
    expect_equal(e$estimates[["shape"]], .932199045391163, tolerance = 1e-11)
  }
  expect_equal(t$estimates[["endpoint_log_factor"]], 0)
  expect_equal(h$estimates[["endpoint_log_factor"]], -log(2))
  expect_equal(h$limit_loglik, t$limit_loglik - 2*log(2), tolerance = 1e-12)
  g <- tryCatch(mlpgw(1:5), error = identity)
  expect_s3_class(g, "univariateML_limit")
  expect_identical(g$model, "unavailable:power-gompertz")
  expect_true(g$certified)
  expect_equal(g$estimates, c(scale = 4.34252469874256, shape = 1.81623400630141),
               tolerance = 1e-10)
  expect_equal(g$limit_loglik, -8.48721647083337, tolerance = 1e-12)
})

test_that("PGW checks domain, controls and hold-dependent concentration", {
  expect_error(mlpgw(c(0, 1, 2)), "positive")
  expect_error(mlpgw(1:3, scale = 0), "scale")
  expect_error(mlpgw(1:3, shape = c(1, 2)), "shape")
  expect_error(mlpgw(1:3, exponent = Inf), "exponent")
  expect_error(mlpgw(1:3, tol = 0), "tol")
  expect_error(mlpgw(1:3, iterlim = 0), "iterlim")
  expect_error(mlpgw(rep(2, 4)), class = "univariateML_nomle")
  expect_error(mlpgw(rep(2, 4), scale = 3), "unbounded")
  expect_error(mlpgw(rep(2, 4), scale = 1), class = "univariateML_limit")
  expect_error(mlpgw(rep(2, 4), shape = 2), class = "univariateML_limit")
  expect_s3_class(mlpgw(rep(2, 4), scale = 3, exponent = 2), "univariateML")
})
