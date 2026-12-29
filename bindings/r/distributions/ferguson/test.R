test_that("Ferguson compares smooth fits, narrow peaks and endpoints", {
  expect_false(univariateML_metadata$mlferguson$select_default)
  f <- mlferguson(0)
  expect_equal(f[["theta"]], .13405536609014, tolerance = 1e-10)
  expect_false(attr(f, "certified"))
  expect_true(is.na(attr(f, "unique")))
  expect_equal(mlferguson(c(-1,1))[["theta"]], 1)
  x <- c(-.1, .999, .999, .4)
  g <- mlferguson(x)
  expect_true(attr(g, "certified"))
  expect_equal(g[["theta"]], .999)
  expect_equal(as.numeric(logLik(g)), sum(dml(x,g,log=TRUE)))
  expect_true(is.finite(as.numeric(logLik(g))))
  expect_error(mlferguson(0, iterlim=1), "budget")
  expect_error(mlferguson(-1.1))
  expect_error(mlferguson(.2, theta=2), "theta")
})

test_that("a unique Ferguson maximum still warns about inconsistent inference", {
  x <- c(-.1, .999, .999, .4)
  fit <- mlferguson(x)
  expect_true(attr(fit, "unique"))
  set.seed(131)
  expected <- bootstrapml(fit, reps = 10)
  set.seed(131)
  expect_warning(actual <- confint(fit, parm = "theta", reps = 10),
                 "inconsistent.*theta.*converges to one", class = "univariateML_irregular")
  expect_identical(actual, expected)
  expect_silent(bootstrapml(fit, map = function(x) 1 - x[1], reducer = mean, reps = 2))
  expect_silent(confint(mlferguson(x, theta = .999), reps = 2))
  expect_error(confint(mlferguson(0), reps = 2), class = "univariateML_unsupported")
})

test_that("Ferguson's component endpoints and spike probabilities are correct", {
  x <- seq(-1,1,length.out=11)
  expect_equal(dml(x, mlferguson(theta=0)), 1-abs(x))
  expect_equal(dml(x, mlferguson(theta=1)), rep(.5,length(x)))
  for (theta in c(0,.1,.25,.5,.999,1-.Machine$double.eps/2,1)) {
    f <- mlferguson(theta=theta)
    expect_equal(pml(theta,f), (1+theta^2)/2, tolerance=1e-13)
    expect_equal(qml((1+theta^2)/2,f), theta, tolerance=1e-12)
    if (theta>.9) {
      expect_identical(qml((1+theta^2)/2, f)[[1]], theta)
      expect_equal(qml(.5, f), (1-theta)/theta, tolerance=1e-13)
    }
  }
})
