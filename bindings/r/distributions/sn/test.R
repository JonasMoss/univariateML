sn_oracle <- function(x, held = list()) {
  nll <- function(t) {
    p <- c(xi = t[1], omega = exp(t[2]), alpha = t[3])
    p[names(held)] <- unlist(held)
    -sum(dsn(x = x, xi = p[1], omega = p[2], alpha = p[3], log = TRUE))
  }
  free <- setdiff(1:3, match(names(held), c('xi', 'omega', 'alpha')))
  best <- Inf
  for (a in c(-20, -5, -1, 0, 1, 5, 20)) {
    start <- c(mean(x) - sign(a)*sd(x)*0.8, log(sd(x)*1.5), a)
    f <- function(v) { t <- start; t[free] <- v; nll(t) }
    result <- optim(start[free], f, method = if (length(free)==1L) 'BFGS' else 'Nelder-Mead',
                    control = list(maxit = 3000, reltol = 1e-12))
    result <- optim(result$par, f, method = 'BFGS',
                    control = list(maxit = 1000, reltol = 1e-12))
    best <- min(best, result$value)
  }
  -best
}

test_that('sn density and CDF integrate and reflect, including half-normal regimes', {
  for (a in c(-100, -5, -1, 0, 1, 5, 100)) {
    expect_equal(integrate(function(x) dsn(x = x, xi = 0, omega = 1, alpha = a), -Inf, Inf)$value, 1, tolerance=1e-8)
    for (q in c(-3,-0.1,0,0.1,3)) {
      ref <- integrate(function(x) dsn(x = x, xi = 0, omega = 1, alpha = a), -Inf, q, rel.tol=1e-10)$value
      expect_equal(psn(q = q, xi = 0, omega = 1, alpha = a), ref, tolerance=1e-9)
      expect_equal(psn(q, 0, 1, a), psn(-q, 0, 1, -a, lower.tail=FALSE), tolerance=1e-12)

    }
  }
  expect_equal(dsn(x = c(-1, 1), xi = 0, omega = 1, alpha = 1e+100), c(0,2*dnorm(1)))
  expect_equal(psn(q = 1, xi = 0, omega = 1, alpha = 1e+100), 2*pnorm(1)-1)
  expect_equal(psn(q = 0, xi = 0, omega = 1, alpha = 1e+100, log.p = TRUE), -log(pi)-log(1e100), tolerance=1e-10)
  expect_equal(dsn(x = 1, xi = 0, omega = 1, alpha = 0, log = TRUE), dnorm(1,log=TRUE))
  expect_equal(dsn(x = 1e+308, xi = -1e+308, omega = 1e+308, alpha = 0, log = TRUE),dnorm(2,log=TRUE)-log(1e308))
  expect_equal(dsn(x = 1e+308, xi = -1e+308, omega = 1, alpha = 0),0)
  expect_true(is.finite(psn(q = 1e-100, xi = 0, omega = 1, alpha = 1e+100, log.p = TRUE)))
  expect_equal(psn(q = 10, xi = 0, omega = 1, alpha = 0, log.p = TRUE),pnorm(10,log.p=TRUE),tolerance=1e-12)
  expect_lt(psn(q = 10, xi = 0, omega = 1, alpha = 0, log.p = TRUE),0)
  expect_lt(psn(q = 0, xi = 0, omega = 1, alpha = 1e+100, lower.tail = FALSE, log.p = TRUE),0)
  expect_equal(psn(qsn(p = -200, xi = 0, omega = 1, alpha = 1e+100, log.p = TRUE),xi=0,omega=1,alpha=1e100,log.p=TRUE),-200,tolerance=1e-8)
})

test_that('sn inverse inequalities and logarithmic extreme tails', {
  for (a in c(-1e8,-10,0,10,1e8)) for (lower in c(TRUE,FALSE)) {
    lp <- c(-1000,-100,-20,-2,-0.01)
    q <- qsn(p = lp, xi = 0, omega = 1, alpha = a, lower.tail = lower, log.p = TRUE)
    expect_equal(psn(q = q, xi = 0, omega = 1, alpha = a, lower.tail = lower, log.p = TRUE),lp,tolerance=1e-8)
    before <- psn(q = q - 1e-07, xi = 0, omega = 1, alpha = a, lower.tail = lower, log.p = TRUE)
    after <- psn(q = q + 1e-07, xi = 0, omega = 1, alpha = a, lower.tail = lower, log.p = TRUE)
    expect_true(all(if(lower) before<=lp else before>=lp))
    expect_true(all(if(lower) after>=lp else after<=lp))
  }
  expect_equal(qsn(p = c(0, 1), xi = 0, omega = 1, alpha = 0), c(-Inf,Inf))
  expect_equal(qsn(p = c(0, 1), xi = 0, omega = 1, alpha = 0, lower.tail = FALSE), c(Inf,-Inf))
})

test_that('sn vectorisation, invalid input, NA and seeded RNG follow stats', {
  expect_equal(dsn(x = c(0, 1, 2), xi = c(0, 1), omega = 1, alpha = 0), c(dsn(x = 0, xi = 0, omega = 1, alpha = 0),dsn(x = 1, xi = 1, omega = 1, alpha = 0),dsn(x = 2, xi = 0, omega = 1, alpha = 0)))
  expect_identical(dsn(x = numeric(), xi = 0, omega = 1, alpha = 0), numeric())
  expect_warning(draws <- rsn(n = 3, xi = 0, omega = numeric(), alpha = 0), "NAs produced")
  expect_identical(draws, rep(NA_real_, 3))
  expect_true(is.na(psn(q = NA_real_, xi = 0, omega = 1, alpha = 0)))
  expect_true(is.nan(dsn(x = NaN, xi = 0, omega = 1, alpha = 0)))
  expect_warning(expect_true(is.nan(dsn(x = 0, xi = 0, omega = -1, alpha = 0))), 'NaNs')
  expect_warning(expect_true(is.nan(qsn(p = 2, xi = 0, omega = 1, alpha = 0))), 'NaNs')
  expect_warning(expect_true(is.nan(rsn(n = 1, xi = 0, omega = 1, alpha = Inf))), 'NaNs')
  set.seed(81); a <- rsn(n = 100, xi = 2, omega = 3, alpha = 5)
  set.seed(81); expect_identical(rsn(n = 100, xi = 2, omega = 3, alpha = 5),a)
  set.seed(81); u <- rnorm(200); ref <- 2+3*(5*abs(u[seq(1,200,2)])+u[seq(2,200,2)])/sqrt(26)
  expect_equal(a,ref,tolerance=1e-14)
})

test_that('sn all fixed subsets agree with slow multistart exact-density oracle', {
  skip_unless_tier("full")
  set.seed(219); x <- rsn(n = 100, xi = 0, omega = 1, alpha = 3)
  for (mask in 0:7) {
    held <- list(xi=0,omega=1,alpha=3)[as.logical(intToBits(mask)[1:3])]
    fit <- do.call(mlsn,c(list(x=x),held))
    expect_equal(unname(attr(fit,'logLik')),sum(dsn(x = x, xi = fit[1], omega = fit[2], alpha = fit[3], log = TRUE)),tolerance=1e-8)
    expect_equal(sort(attr(fit,'fixed')),sort(names(held)))
    expect_equal(attr(logLik(fit),'df'),3-length(held))
    if (mask<7) expect_gte(unname(attr(fit,'logLik')),sn_oracle(x,held)-2e-5)
    for (nm in names(held)) expect_equal(unname(fit[nm]),held[[nm]],tolerance=1e-9)
  }
})

test_that('sn symmetry is stationary but does not trap the global search', {
  set.seed(219); x <- rsn(n = 100, xi = 0, omega = 1, alpha = 3)
  normal <- mlsn(x,alpha=0)
  expect_equal(sum((x-normal[1])/normal[2]),0,tolerance=1e-9)
  f <- mlsn(x)
  expect_gt(abs(f[3]),1)
  expect_gt(attr(f,'logLik'),attr(normal,'logLik')+1)
  prof <- vapply(c(-0.001,0.001),function(a) attr(mlsn(x,alpha=a),'logLik'),0.0)
  expect_lt(abs(diff(prof)/0.002),1e-4)
})

test_that('sn detects both exact half-normal faces and respects fixed location', {
  x <- c(0,0.1,0.2,0.4,3)
  expect_error(mlsn(x),'use `mlhnorm`')
  expect_error(mlsn(-x),'on `-x`')
  expect_gte(as.numeric(logLik(mlhnorm(x, mu = NULL))),sn_oracle(x)-1e-5)
  expect_gte(as.numeric(logLik(mlhnorm(x, mu = NULL))),sn_oracle(-x)-1e-5)
  expect_error(mlsn(x,xi=-1),'use `mlhnorm`')
  expect_error(mlsn(x,xi=0),'use `mlhnorm`')
  expect_s3_class(mlsn(rep(1,5),xi=1,omega=2),"univariateML")
  fixed <- mlsn(rep(1,5),xi=0,omega=2,alpha=3)
  expect_equal(attr(fixed,'logLik'),5*dsn(x = 1, xi = 0, omega = 2, alpha = 3, log = TRUE))
  expect_error(mlsn(x,omega=2),'use `mlhnorm`')
  f <- mlsn(x,xi=0.2)
  expect_true(all(is.finite(f)))
  f <- mlsn(x,xi=0,omega=2,alpha=1)
  expect_equal(attr(f,'logLik'),sum(dsn(x = x, xi = 0, omega = 2, alpha = 1, log = TRUE)))
  expect_error(mlsn(rep(1,5)),'distinct')
  expect_error(mlsn(x,omega=0),'positive')
})

test_that('sn package density routes through fitted object operations', {
  set.seed(219); x <- rsn(n = 100, xi = 0, omega = 1, alpha = 3); f <- mlsn(x)



  set.seed(6); a <- rml(10,f); set.seed(6); expect_equal(a,rsn(n = 10, xi = f[1], omega = f[2], alpha = f[3]))
  held <- mlsn(x,alpha=0)
  set.seed(10); b <- bootstrapml(held,reps=3,reducer=identity)
  expect_equal(dim(b),c(3L,3L))
  expect_equal(unname(b['alpha',]),rep(0,3))
  expect_s3_class(model_select(x,models='sn',alpha=0),'univariateML')
  path <- tempfile(fileext='.pdf'); grDevices::pdf(path)
  for (kind in c('d','p','q')) expect_silent(plot(f,kind=kind))
  grDevices::dev.off(); expect_gt(file.info(path)$size,0)
  unlink(path)
})

test_that("sn: P3 unfinished optimizer stops", {
  g <- jsonlite::fromJSON(file.path(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"), "sn", "golden.json"))
  x <- g$data
  expect_error(mlsn(x, iterlim=1, tol=1e-10),
               "[Ff]ail|converge|unresolved|exhausted|score check")
})

test_that("sn: P3 unfinished fixed-shape inner fit stops", {
  expect_error(mlsn(c(-2,-.3,.1,.8,4),alpha=2,iterlim=1), "did not converge")
})

test_that('sn free-shape fit dominates fixed-shape fits on seeded samples', {
  set.seed(20261102)
  for (a in c(-20,-3,-0.001,0,0.001,3,20)) {
    x <- rsn(100,0,1,a)
    f <- tryCatch(mlsn(x), error = identity)
    if (inherits(f,'error')) {
      expect_match(conditionMessage(f),'mlhnorm')
      next
    }
    for (fixed in c(-10,-3,0,3,10)) {
      g <- mlsn(x,alpha=fixed)
      expect_gte(as.numeric(logLik(f)),as.numeric(logLik(g))-2e-6)
    }
  }
})

test_that('sn quantitative acceptance and the flat shape line are public', {
  for (w in list(NULL, 1.7)) {
    f <- mlsn(c(-2,-1,0,1,2), xi=0, omega=w)
    expect_lt(abs(f[['alpha']]), 1e-9)
    expect_equal(unname(f[['omega']]), if (is.null(w)) sqrt(2) else w, tolerance=1e-10)
  }
  e <- tryCatch(mlsn(rep(3,5), xi=3, omega=2), error=identity)
  expect_s3_class(e,"univariateML")
  expect_false(attr(e,"unique"))
  alpha <- attr(e,"maximizer_set")$pieces[[1]]$axes[[3]]
  expect_identical(c(alpha$lower,alpha$upper),c(-Inf,Inf))
  w <- attr(e,"maximizers")
  expect_equal(nrow(w),2L)
  expect_equal(w$loglik_lower,rep(as.numeric(logLik(e)),2L))
  expect_equal(w$loglik_upper,w$loglik_lower)
  e <- tryCatch(mlsn(c(-2,-.3,.1,.8,4), alpha=2, iterlim=1), error=identity)
  expect_s3_class(e, 'univariateML_numerical')
  f <- mlsn(c(-2,-.3,.1,.8,4), alpha=2, tol=10)
  g <- mlsn(c(-2,-.3,.1,.8,4), alpha=2, tol=1e-12)
  expect_equal(as.numeric(f), as.numeric(g), tolerance=1e-6)
})

test_that('sn finite normalization overflow is a numerical stop', {
  expect_error(mlsn(c(-1e308,1e308), alpha=0), class='univariateML_numerical')
})

test_that('sn rounded residuals cannot fabricate held-endpoint factors', {
  expect_error(mlsn(c(1,2,1e308), xi=0), class='univariateML_numerical')
})

test_that('sn checks likelihood after restoring large held shapes', {
  x <- c(1,2,3)
  f <- tryCatch(mlsn(x, xi=1+1e-15, omega=1.3, alpha=1e16), error=identity)
  if (inherits(f, 'error')) {
    expect_s3_class(f, 'univariateML_numerical')
    expect_equal(nrow(f$candidates), 1L)
    expect_equal(f$candidates$loglik_lower,
                 sum(dsn(x, 1+1e-15, 1.3, 1e16, log=TRUE)), tolerance=1e-12)
  } else {
    expect_lt(abs(as.numeric(logLik(f))-sum(dsn(x, 1+1e-15, 1.3, 1e16, log=TRUE))), 3e-9)
  }
})

test_that("sn exposes both exact reflected finite maximizers", {
  x <- c(-1, rep(0, 5), 1)
  f <- mlsn(x)
  expect_true(attr(f, "certified"))
  expect_false(attr(f, "unique"))
  expect_length(attr(f, "maximizer_set")$pieces, 1L)
  w <- attr(f, "maximizers")
  expect_equal(nrow(w), 2L)
  expect_equal(w$xi[1], -w$xi[2])
  expect_equal(w$omega[1], w$omega[2])
  expect_equal(w$alpha[1], -w$alpha[2])
  expect_gt(abs(w$alpha[1]), 0)
  for (i in 1:2) {
    ll <- sum(dsn(x, w$xi[i], w$omega[i], w$alpha[i], log = TRUE))
    expect_equal(ll, as.numeric(logLik(f)), tolerance = 1e-12)
  }
  x[2] <- .Machine$double.eps
  near <- mlsn(x)
  expect_true(attr(near, "unique"))
  expect_null(attr(near, "maximizer_set"))
})
