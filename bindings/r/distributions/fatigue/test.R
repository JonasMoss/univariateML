test_that("mlfatigue agrees with its reference density", {
  set.seed(313)
  x <- ml_simulate("mlfatigue", 200)
  fit <- mlfatigue(x, mu = 0)
  density <- getFromNamespace("dfatigue", "univariateML")
  oracle <- optim(log(c(2, 1)), function(p) {
    -sum(dfatigue(x = x, alpha = exp(p[1]), beta = exp(p[2]), mu = 0, log = TRUE))
  }, method = "BFGS", control = list(reltol = 1e-12, maxit = 1000))
  expect_equal(unname(coef(fit)[1:2]), exp(oracle$par), tolerance = 1e-4)
  expect_equal(unname(coef(fit)[["mu"]]), 0)
  expect_equal(attr(fit, "logLik"), sum(do.call(density, c(list(x = x, log = TRUE), as.list(coef(fit))))), tolerance = 1e-7)
})

test_that("the three-parameter likelihood with free mu is unbounded (why mu is fixed)", {
  # beta = eps, alpha^2 = s / eps, mu just below min(x): logL grows like -2 log(eps).
  set.seed(1)
  x <- rfatigue(n = 50, alpha = 0.5, beta = 2, mu = 1)
  s <- mean(x - min(x))
  path <- sapply(10^-(4:7), function(eps) {
    sum(log(dfatigue(x = x, alpha = sqrt(s/eps), beta = eps, mu = min(x) - 10 * eps^2/s)))
  })
  expect_true(all(diff(path) > 0))
  expect_equal(diff(path), rep(2 * log(10), 3), tolerance = 0.01)
})

test_that("fatigue handles ties and extreme scales without invalid estimates", {
  expect_error(mlfatigue(rep(1,5), mu = 0),"does not exist")
  # TASK-214.39: this near-constant sample was a numerical stop; it now returns its rounded maximizer
  # (alpha = sqrt(2) eps, beta = 1 + 2 eps).
  near <- mlfatigue(1+(0:4)*.Machine$double.eps, mu = 0)
  expect_equal(unname(near["alpha"]),sqrt(2)*.Machine$double.eps,tolerance=1e-10)
  expect_equal(unname(near["beta"]),1+2*.Machine$double.eps,tolerance=1e-10)
  x <- c(.4,.8,1,2,4); base <- mlfatigue(x, mu = 0)
  for(s in c(1e-300,1e300)) {
    g <- mlfatigue(x*s, mu = 0)
    expect_equal(attr(g,"logLik")+length(x)*log(s),attr(base,"logLik"),tolerance=1e-6)
  }
})


test_that("fatigue holds a translated threshold and checks shifted support", {
  x <- c(.4,.8,1,2,4)
  base <- mlfatigue(x, mu=0)
  translated <- mlfatigue(x-5, mu=-5)
  expect_identical(unname(translated["mu"]), -5)
  expect_equal(as.numeric(translated[1:2]), as.numeric(base[1:2]))
  expect_equal(attr(translated,"logLik"),attr(base,"logLik"))
  expect_identical(attr(translated,"fixed"),"mu")
  expect_equal(sum(dml(x-5,translated,log=TRUE)),attr(base,"logLik"))
  expect_error(mlfatigue(x, mu=NULL),"unbounded at the sample minimum",class="univariateML_nomle")
  expect_error(mlfatigue(x, mu=min(x)),"strictly above")
  expect_error(mlfatigue(x, mu=Inf),"finite")
})

test_that("fatigue coefficient holds match independent multistart density oracles", {
  skip_unless_tier("full")
  set.seed(8103)
  samples <- list(rfatigue(n = 20, alpha = 0.7, beta = 2, mu = 0),rfatigue(n = 100, alpha = 3, beta = 2, mu = 0),
    c(.2,.2,1,3),.4,rep(2,4),exp(rnorm(20)),rgamma(100,.5))
  for(x in samples) for(args in list(list(alpha=.7),list(alpha=3),list(beta=1.3),list(alpha=.7,beta=1.3))) {
    if(length(unique(x))==1 && identical(args,list(alpha=3))) {
      expect_s3_class(do.call(mlfatigue,c(list(x=x-5,mu=-5),args)),"univariateML")
      next
    }
    f <- do.call(mlfatigue,c(list(x=x-5,mu=-5),args))
    expect_setequal(attr(f,"fixed"),c(names(args),"mu"))
    for(nm in names(args))expect_identical(unname(f[nm]),args[[nm]])
    free <- setdiff(c("alpha","beta"),names(args))
    objective <- function(p) {
      pars <- c(args,as.list(setNames(exp(p),free)))
      -sum(do.call(dfatigue,c(list(x=x,mu=0,log=TRUE),pars)))
    }
    best <- if(!length(free)) objective(numeric()) else min(vapply(c(.03,.3,1,3,30),function(s)
      nlminb(log(s),objective,lower=-20,upper=20,control=list(iter.max=1000,rel.tol=1e-12))$objective,numeric(1)))
    expect_equal(attr(f,"logLik"),-best,tolerance=1e-8)
    expect_equal(sum(dml(x-5,f,log=TRUE)),attr(f,"logLik"),tolerance=1e-10)
  }
  expect_error(mlfatigue(rep(2,4),mu=0,beta=2),"does not exist")
  expect_s3_class(mlfatigue(rep(2,4),mu=0,alpha=3,beta=2),"univariateML")
  for(nm in c("alpha","beta"))for(bad in c(0,-1,Inf,NaN))
    expect_error(do.call(mlfatigue,c(list(x=1:3,mu=0),setNames(list(bad),nm))),"positive finite")
  err <- expect_error(mlfatigue(1:3,mu=NULL,alpha=1,beta=1),class="univariateML_unsupported")
  expect_identical(err$reason,"unsupported")
  expect_error(mlfatigue(c(.1,1,5),mu=0,alpha=1,iterlim=1),"did not converge")
})

test_that("fatigue: P3 unfinished optimizer stops", {
  g <- jsonlite::fromJSON(file.path(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"), "fatigue", "golden.json"))
  x <- g$data
  expect_error(mlfatigue(x, iterlim=1, tol=1e-10, mu=0),
               "[Ff]ail|converge|unresolved|exhausted|score check")
})


test_that("fatigue certificate exposes both reciprocal maxima", {
  e <- tryCatch(mlfatigue(1,mu=0,alpha=3),error=identity)
  expect_s3_class(e,"univariateML")
  expect_false(attr(e,"unique"))
  expect_equal(nrow(attr(e,"maximizers")),2L)
  expect_length(attr(e,"maximizer_set")$pieces[[1]]$points,2L)
  expect_null(attr(e,"candidates"))
  expect_error(mlfatigue(1:3,mu=0,alpha=1,iterlim=1),class="univariateML_numerical")
})

test_that("rounded fatigue threshold shifts stop numerically rather than claiming nonexistence", {
  expect_error(mlfatigue(c(1,2),mu=-1e300),class="univariateML_numerical")
  expect_error(mlfatigue(1,mu=.1,beta=.9),class="univariateML_numerical")
  expect_error(mlfatigue(1,mu=0,beta=1),class="univariateML_nomle")
})

test_that("fatigue refuses inaccurate subnormal coefficient reconstruction", {
  expect_error(mlfatigue(c(1,3,4)*1e-320,mu=0),class="univariateML_numerical")
})

test_that("the proved constant-sample reciprocal set is certified", {
  fit <- mlfatigue(rep(2, 3), alpha = 3, mu = 0)
  expect_identical(attr(fit, "certified"), TRUE)
  expect_identical(attr(fit, "unique"), FALSE)
})
