draw <- function(id, values, n, seed = 1) {
  set.seed(seed)
  do.call(ml_distributions[[id]]$r, c(n, values))
}
cases <- list(
  list(id = "gamma", values = list(shape = 2, scale = 1)),
  list(id = "gamma", values = list(shape = 3, scale = 1), hold = list(shape = 3)),
  list(id = "weibull", values = list(shape = 2, scale = 1)),
  list(id = "snorm", values = list(mean = 0, sd = 1, xi = 1.5)),
  list(id = "pois", values = list(lambda = 3)),
  list(id = "binom", values = list(size = 10, prob = 0.3), hold = list(size = 10))
)
fit_case <- function(case, n) {
  x <- draw(case$id, case$values, n)
  do.call(paste0("ml", case$id), c(list(x), case$hold))
}

test_that("infinitesimal influence reproduces the sandwich and sums to zero", {
  for (case in cases) {
    fit <- fit_case(case, 200)
    change <- dfbeta(fit)
    v <- vcov(fit)
    label <- paste(case$id, names(case$hold))
    expect_identical(dim(change), c(200L, ncol(v)), info = label)
    expect_identical(colnames(change), colnames(v), info = label)
    expect_equal(as.vector(crossprod(change)), as.vector(v), tolerance = 1e-10, info = label)
    expect_true(all(abs(colSums(change)) <= 1e-8 * colSums(abs(change))), info = label)
  }
})

test_that("infinitesimal and exact influence agree to second order", {
  skip_unless_tier("dev")
  for (case in cases) {
    error <- vapply(c(100, 400), function(n) {
      fit <- fit_case(case, n)
      exact <- suppressWarnings(dfbeta(fit, type = "exact"))
      max(apply(abs(dfbeta(fit) - exact), 2, max) / apply(abs(exact), 2, max))
    }, numeric(1))
    expect_lt(error[1], 0.25, label = paste(case$id, "error at 100"))
    expect_lt(error[2], 0.6 * error[1], label = paste(case$id, "error at 400"))
  }
})

test_that("exact influence matches closed forms with the sign of dfbeta.lm", {
  x <- c(0.3, 1.1, 2, 2, 4.7, 0.3)
  without <- vapply(seq_along(x), function(i) mean(x[-i]), 1)
  expect_equal(unname(dfbeta(mlexp(x), "exact")), cbind(1 / mean(x) - 1 / without), tolerance = 1e-12)
  expect_equal(unname(dfbeta(mlpois(round(x)), "exact")),
               cbind(mean(round(x)) - vapply(seq_along(x), function(i) mean(round(x)[-i]), 1)), tolerance = 1e-12)
  # The mean of a normal sample is the intercept of a linear model.
  expect_equal(unname(dfbeta(mlnorm(x), "exact")[, "mean"]),
               unname(stats::dfbeta(stats::lm(x ~ 1))[, 1]), tolerance = 1e-12)
  # With a held mean the variance is an average of squares.
  v <- x^2
  expect_equal(unname(dfbeta(mlnorm(x, mean = 0), "exact")),
               cbind(sqrt(mean(v)) - vapply(seq_along(v), function(i) sqrt(mean(v[-i])), 1)), tolerance = 1e-10)
})

test_that("exact influence keeps the observations and modification of the fit", {
  y <- c(2, 0, 1, 3, 0, 5, 1, 2)
  fit <- mlpois(c(y, NA), na.rm = TRUE, zero = "inflated")
  expect_error(dfbeta(fit), "Influence for modified or censored fits is not implemented")
  change <- suppressWarnings(dfbeta(fit, "exact"))
  expect_identical(dimnames(change), list(NULL, c("lambda", "pi")))
  expect_identical(nrow(change), length(y))
  last <- mlpois(y[-6], zero = "inflated")
  expect_equal(change[6, ], coef(fit) - coef(last), tolerance = 1e-10)
  z <- c(-1, 0.2, 0.5, 1.4, -0.3, 0.9)
  fit <- mlnorm(z, truncate = c(-2, 2), sd = 1)
  expect_equal(dfbeta(fit, "exact")[2, "mean"],
               (coef(fit) - coef(mlnorm(z[-2], truncate = c(-2, 2), sd = 1)))["mean"], tolerance = 1e-8)
})

test_that("influence stops where vcov does, and exact refits cover more", {
  x <- c(0.2, 0.5, 0.9, 1.4, 2)
  for (fit in list(mlunif(x), mllaplace(x))) {
    expect_error(vcov(fit), "Covariance unavailable")
    expect_error(dfbeta(fit), "Influence unavailable")
  }
  expect_equal(unname(dfbeta(mlunif(x), "exact")),
               cbind(c(-0.3, 0, 0, 0, 0), c(0, 0, 0, 0, 0.6)), tolerance = 1e-12)
  # Four observations leave a whole interval of medians.
  expect_warning(change <- dfbeta(mllaplace(x), "exact"), "5 are not known to have a unique maximizer")
  expect_equal(change[5, "mu"], c(mu = 0.9 - 0.7))
  expect_error(dfbeta(mllaplace(x[-1]), "exact"), class = "univariateML_unsupported")
  expect_error(dfbeta(mlnorm(mean = 0, sd = 1)), "observations")
  expect_error(dfbeta(mlnorm(mean = 0, sd = 1), "exact"), "observations")
  held <- mlnorm(x, mean = 1, sd = 1)
  expect_identical(dim(dfbeta(held)), c(5L, 0L))
  expect_identical(dim(dfbeta(held, "exact")), c(5L, 0L))
})

test_that("a sample without an estimate names the observation and keeps the class", {
  fit <- mlnorm(c(1, 1, 1, 4))
  err <- tryCatch(dfbeta(fit, "exact"), error = identity)
  expect_s3_class(err, "univariateML_nomle")
  expect_identical(err$reason, "unbounded")
  expect_match(conditionMessage(err), "Without observation 4: ", fixed = TRUE)
})
