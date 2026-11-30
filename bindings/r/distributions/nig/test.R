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
