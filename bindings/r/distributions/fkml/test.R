test_that("FKML has the logistic diagonal and reflects by swapping shapes", {
  p <- c(.001, .25, .5, .75, .999)
  expect_equal(qfkml(p, 0, 1, 0, 0), qlogis(p), tolerance=1e-12)
  x <- qfkml(p, 1, 2, -.5, .5)
  expect_equal(pfkml(x, 1, 2, -.5, .5), p, tolerance=1e-12)
  expect_equal(qfkml(p, -1, 2, .5, -.5, lower.tail=FALSE), -x, tolerance=1e-12)
  expect_equal(dfkml(x, 1, 2, -.5, .5), dfkml(-x, -1, 2, .5, -.5))
  expect_equal(pfkml(-1000, 0, 1, 0, .5, log.p=TRUE), -1000)
})

test_that("FKML respects contact density and uses the R uniform stream", {
  expect_equal(dfkml(c(-2, -1, 1, 2), 0, 1, 1, 1), c(0,.5,.5,0))
  expect_equal(dfkml(c(-2, 1), 0, 1, .5, 1), c(0,.5))
  set.seed(114)
  x <- rfkml(10, 0, 1, -.5, .5)
  set.seed(114)
  expect_identical(x, qfkml(runif(10), 0, 1, -.5, .5))
})
