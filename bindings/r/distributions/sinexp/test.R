test_that("sinexp distinguishes a finite supremum from an infinite maximizing set", {
  for (x in list(c(.25, .3, 1.7), c(0, 1e-320), c(900, 901), c(1, 1+.Machine$double.eps))) {
    e <- tryCatch(mlsinexp(x), error = identity)
    expect_s3_class(e, "univariateML_nomle")
    expect_identical(e$reason, "unattained")
    expect_equal(e$loglik_upper, length(x)*log(2)-sum(x), tolerance = 1e-13)
  }
  for (v in c(0, .25, log(2), 1, 900)) {
    f <- mlsinexp(rep(v, 3))
    expect_true(attr(f, "certified"))
    expect_false(attr(f, "unique"))
    piece <- attr(f, "maximizer_set")$pieces[[1L]]
    expect_identical(piece$kind, "progression")
    expect_equal(piece$first, f[["freq"]])
    expect_equal(as.numeric(logLik(f)), 3*(log(2)-v), tolerance = 1e-12)
    for (k in 0:2) {
      g <- mlsinexp(v, freq = piece$first+k*piece$spacing)
      expect_equal(as.numeric(logLik(g)), log(2)-v, tolerance = 1e-12)
    }
    expect_error(confint(f), "unique")
  }
  expect_error(mlsinexp(1, freq = -1), "freq")
  expect_error(mlsinexp(-1))
  expect_equal(mlsinexp(0)[["freq"]], .5)
})

test_that("counterexamples are opt-in and explicit failed fits retain a reason", {
  expect_false(univariateML_metadata$mlsinexp$select_default)
  fit <- model_select(c(.2,.7,1), c("sinexp", "exp"))
  expect_match(attr(fit, "skipped")[["mlsinexp"]], "not attained")
  explicit <- model_select(c(-.2, .9), c("ferguson", "norm"), return = "all")
  expect_setequal(explicit$ml, c("ferguson", "norm"))
  expect_equal(qml(-800, mlsinexp(freq=3), log.p=TRUE), 0)
  expect_gt(qml(-800, mlsinexp(freq=1.5), log.p=TRUE), 0)
  f <- mlsinexp(freq = 0)
  x <- c(0, .25, 3, 100)
  expect_equal(dml(x, f), dexp(x))
  expect_equal(pml(x, f), pexp(x))
  for (freq in c(.5, 1.5, 3)) {
    f <- mlsinexp(freq = freq)
    lp <- c(-.2,-2,-15,-1000)
    y <- qml(lp, f, lower.tail = FALSE, log.p = TRUE)
    expect_equal(pml(y, f, lower.tail = FALSE, log.p = TRUE), lp, tolerance = 1e-11)
  }
})
