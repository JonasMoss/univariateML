test_that("Zipf-Mandelbrot fits the shift profile and the conditional exponent", {
  x <- c(1, 1, 1, 1, 1, 2, 2, 2, 3, 4, 5, 6, 7)
  f <- mlzipfmand(x, N = 7)
  expect_false(attr(f, "certified"))
  expect_true(is.na(attr(f, "unique")))
  expect_equal(attr(f, "fixed"), "N")
  k <- 1:7
  v <- f[["v"]]
  p <- (k + v)^(-f[["s"]])
  p <- p / sum(p)
  expect_equal(sum(log(k + v) * p), mean(log(x + v)), tolerance = 1e-10)
  expect_equal(sum(p / (k + v)), mean(1 / (x + v)), tolerance = 1e-10)
  expect_equal(as.numeric(logLik(f)), sum(log(p[x])), tolerance = 1e-11)
  expect_equal(as.numeric(logLik(f)), sum(dml(x, f, log = TRUE)), tolerance = 1e-11)
  g <- mlzipfmand(x, N = NULL, v = v)
  expect_equal(g[["N"]], max(x))
  expect_true(attr(g, "certified"))
  expect_equal(g[["s"]], f[["s"]], tolerance = 1e-9)
  expect_equal(mlzipfmand(x, N = 7, s = f[["s"]])[["v"]], v, tolerance = 1e-9)
  expect_error(mlzipfmand(x), "requires")
  expect_error(mlzipfmand(x, N = 4))
  expect_error(mlzipfmand(x, N = 7, v = -1))
  expect_error(mlzipfmand(x, N = 7, iterlim = 1), "iterlim")
})

test_that("Zipf-Mandelbrot handles flat likelihoods and point masses", {
  flat <- mlzipfmand(1:4, N = 4)
  expect_false(attr(flat, "unique"))
  expect_equal(flat[["s"]], 0)
  expect_false(is.null(attr(flat, "maximizer_set")))
  expect_false(attr(mlzipfmand(c(1, 1), N = NULL), "unique"))
  expect_error(mlzipfmand(c(1, 1), N = 4), "point mass")
  pair <- mlzipfmand(c(1, 1, 2), N = 2)
  expect_false(attr(pair, "unique"))
  expect_true(attr(pair, "certified"))
  curve <- attr(pair, "maximizer_set")$pieces[[1]]
  expect_identical(curve$form, "two_rank_odds")
  expect_identical(curve$level, list(numerator = "2", denominator = "1"))
  expect_equal(dml(1:2, pair), c(2/3, 1/3))
  expect_equal(dml(1:2, mlzipfmand(c(2, 2, 1), N = NULL)), c(1/3, 2/3))
  expect_equal(mlzipfmand(c(1, 1, 2), N = 2, s = 1)[["v"]], 0, tolerance = 1e-14)
})

test_that("Zipf-Mandelbrot agrees with direct rank weights in both tails", {
  for (s in c(-2, 0, 1.5)) {
    k <- 1:500
    p <- (k - 0.9)^(-s)
    p <- p / sum(p)
    expect_equal(dzipfmand(k, 500, s, -0.9), p, tolerance = 1e-12)
    expect_equal(pzipfmand(k, 500, s, -0.9), cumsum(p), tolerance = 1e-12)
    expect_equal(pzipfmand(k, 500, s, -0.9, FALSE),
                 c(rev(cumsum(rev(p[-1]))), 0), tolerance = 1e-12)
    expect_equal(qzipfmand(c(0, 1), 500, s, -0.9), c(1, 500))
  }
  y <- rzipfmand(50, 32, 1.8, 1.5)
  expect_true(all(y %in% 1:32))
})
