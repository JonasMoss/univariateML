test_that("st evaluates the symmetric Student-t member", {
  x <- c(-2, 0, 1, 4)
  model <- mlst(xi=0, omega=1, alpha=0, nu=4)
  expect_equal(dml(x, model), dt(x, 4), tolerance=1e-10)
})
test_that("st diagnoses scale collapse", {
  expect_error(mlst(c(0,0,0,1,2)), "unbounded")
})

test_that("st flags a fit on the df restriction", {
  x <- c(-1000, -10, -1, 0, 1, 10, 1000)
  expect_warning(f <- mlst(x, alpha = 0), class = "univariateML_restricted")
  expect_identical(attr(f, "restricted"), c(nu = "lower"))
})

test_that("st conditional skew certificates preserve endpoint factors and stops", {
  f <- mlst(c(-3,-1,-.2,.1,.8,2,4),xi=0,omega=1,nu=4)
  expect_equal(unname(coef(f)["alpha"]),.16456272666935215,tolerance=1e-8)
  expect_equal(as.numeric(logLik(f)),-16.43971347475502,tolerance=1e-11)
  flat <- mlst(c(2,2,2),xi=2,omega=1,nu=.5)
  expect_s3_class(flat,"univariateML")
  expect_true(attr(flat,"certified"))
  expect_false(attr(flat,"unique"))
  expect_equal(as.numeric(logLik(flat)),3*dt(0,.5,log=TRUE))
  face <- tryCatch(mlst(c(0,1,2),xi=0,omega=1,nu=4),univariateML_nomle=identity)
  expect_s3_class(face,"univariateML_nomle")
  expect_equal(fit_payload(face)$limit_loglik,sum(log(2)+dt(c(0,1,2),4,log=TRUE))-log(2),tolerance=1e-12)
  expect_error(mlst(c(-1e-12,-1,.1,1,4),xi=0,omega=1,nu=4,iterlim=1),class="univariateML_budget")
})

test_that("st location certificates expose ties and budget witnesses", {
  expect_error(mlst(c(-2,2),omega=1,alpha=0,nu=1),class="univariateML_unresolved")
  expect_error(mlst(c(-3,-1,-.2,.1,.8,2,4),omega=1,alpha=2,nu=4,iterlim=1),class="univariateML_budget")
  x <- c(-3,-1,-.2,.1,.8,2,4)
  f <- mlst(x,omega=1,alpha=2,nu=4)
  g <- mlst(-x,omega=1,alpha=-2,nu=4)
  expect_equal(unname(coef(f)["xi"]),-unname(coef(g)["xi"]),tolerance=1e-9)
  expect_equal(as.numeric(logLik(f)),as.numeric(logLik(g)),tolerance=1e-11)
})

test_that("st one-sign alpha-scale certificate profiles the reachable half-t face", {
  for (sign in c(-1,1)) {
    x <- 2+sign*c(0,1,2,4)
    face <- tryCatch(mlst(x,xi=2,nu=4),univariateML_nomle=identity)
    expect_s3_class(face,"univariateML_nomle")
    expect_equal(unname(face$estimates["mu"]),2)
    scale <- unname(face$estimates["sigma"])
    expect_equal(face$limit_loglik,sum(log(2)+dt((x-2)/scale,4,log=TRUE)-log(scale))-log(2),tolerance=1e-11)
  }
  for (a in list(0,NULL)) {
    collapse <- tryCatch(mlst(c(0,1),xi=0,alpha=a,nu=1),univariateML_nomle=identity)
    expect_s3_class(collapse,"univariateML_nomle")
    expected <- -2*log(pi)+if(is.null(a)) log(2) else 0
    expect_lte(collapse$loglik_lower,expected)
    expect_gte(collapse$loglik_upper,expected)
  }
})

test_that("st constant-data location-skew fit preserves both limiting witnesses", {
  f <- tryCatch(mlst(c(2,2,2),omega=1,nu=4),error=identity)
  expect_s3_class(f,"univariateML_limit")
  expect_true(f$certified)
  expect_setequal(fit_payload(f)$candidates$model,c("ht","unavailable:reflected-half-t"))
  bound <- 3*(log(2)+dt(0,4,log=TRUE))
  expect_lte(fit_payload(f)$loglik_lower,bound)
  expect_gte(fit_payload(f)$loglik_upper,bound)
})

test_that("st symmetric all-nuisance reduction transports the normal face", {
  f <- tryCatch(mlst(c(-2,-1,0,1,2),alpha=0),univariateML_limit=identity)
  expect_s3_class(f,"univariateML_limit")
  expect_identical(f$model,"sn")
  expect_equal(unname(f$estimates["alpha"]),0)
})

test_that("st refuses unresolved thin-tail score arithmetic", {
  expect_error(mlst(c(-1000,-10,0,1,2),omega=1,alpha=1e30,nu=1e20),
               class="univariateML_numerical")
})

test_that("st constant-data free-nu corner keeps both half-normal faces", {
  f <- tryCatch(mlst(c(2,2,2),omega=1),error=identity)
  expect_s3_class(f,"univariateML_limit")
  expect_true(f$certified)
  expect_setequal(fit_payload(f)$candidates$model,c("hnorm","unavailable:reflected-half-normal"))
  bound <- 3*(log(2)+dnorm(0,log=TRUE))
  expect_lte(fit_payload(f)$loglik_lower,bound)
  expect_gte(fit_payload(f)$loglik_upper,bound)
})

test_that("st large skew preserves a small CDF at ordinary degrees of freedom", {
  fit <- mlst(c(0, 1), xi = 0, omega = 1, alpha = 1e12, nu = 5)
  reference <- 8.412994158666847e-13
  expect_lt(abs(pml(1e-12, fit) / reference - 1), 1e-10)
  expect_lt(abs(qml(reference, fit) / 1e-12 - 1), 1e-9)
})

test_that("st normal face retains its tiny angular ray", {
  p <- getFromNamespace("pst_", "univariateML")(
    c(-2e-16, 2e-16), 0, 1, 1e8, .Machine$double.xmax, TRUE, FALSE)
  reference <- c(3.183098782049451e-9, 3.1830989416263634e-9)
  expect_lt(max(abs(p / reference - 1)), 1e-10)
})

test_that("st endpoint exponent sign survives a rounded product", {
  e <- tryCatch(mlst(c(0,0,1,2,3),xi=0,nu=2/3),univariateML_nomle=identity)
  expect_s3_class(e,"univariateML_nomle")
  expect_identical(e$reason,"unbounded")
})

test_that("st with alpha held at zero returns the Student-t fit on wide samples (#121)", {
  x <- c(-1e6, -1.2, -.4, .1, .3, .9, 1.7, 1000)
  f <- suppressWarnings(mlst(x, alpha = 0), classes = "univariateML_restricted")
  g <- suppressWarnings(mllst(x), classes = "univariateML_restricted")
  expect_equal(unname(coef(f)[c("xi", "omega", "nu")]), unname(coef(g)[c("mu", "sigma", "df")]), tolerance = 1e-10)
  expect_identical(attr(f, "certified"), attr(g, "certified"))
})

test_that("a remote observation can certify the Cauchy endpoint for both t fits (#121)", {
  x <- c(0, 1, 2, 3, 1e9)
  expect_warning(f <- mlst(x, alpha = 0), class = "univariateML_restricted")
  expect_warning(g <- mllst(x), class = "univariateML_restricted")
  expect_identical(attr(f, "restricted"), c(nu = "lower"))
  expect_identical(attr(g, "restricted"), c(df = "lower"))
  for (fit in list(f, g)) {
    expect_true(attr(fit, "certified"))
    expect_true(attr(fit, "unique"))
    expect_equal(as.numeric(logLik(fit)), -49.91912091954641, tolerance = 1e-10)
  }
  expect_equal(unname(coef(f)[c("xi", "omega", "nu")]),
               c(1.5000000014045315, 1.2127486219559792, 1), tolerance = 1e-10)
})

test_that("the Cauchy witness survives an unresolved Student shape comparison (#121)", {
  x <- c(0:199, 1e12)
  for (fit in list(function() mllst(x), function() mlst(x, alpha = 0))) {
    e <- tryCatch(fit(), univariateML_unresolved = identity)
    expect_s3_class(e, "univariateML_unresolved")
    expect_match(conditionMessage(e), "larger degrees of freedom")
    expect_true("lst" %in% fit_payload(e)$candidates$model)
    expect_true(is.finite(fit_payload(e)$loglik_lower))
    expect_identical(fit_payload(e)$loglik_upper, Inf)
  }
})
