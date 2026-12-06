test_that("location-scale t agrees with independent density likelihood optimization", {
  skip_unless_tier("full")
  for (df in c(1.5, 3, 10)) for (n in c(200, 1000)) {
    set.seed(100 + n + df * 10)
    x <- rlst(n = n, mu = 2, sigma = 1.3, df = df)
    fit <- suppressWarnings(mllst(x, tol = 1e-7, iterlim = 500), classes = "univariateML_restricted")
    objective <- function(p) {
      sigma <- exp(p[2]); nu <- 1 + exp(p[3])
      if (!all(is.finite(c(p[1],sigma,nu))) || sigma <= 0) return(1e100)
      -sum(dlst(x = x, mu = p[1], sigma = sigma, df = nu, log = TRUE))
    }
    candidates <- lapply(c(1.1, 2, 5, 20, 100), function(d)
      optim(c(median(x), log(IQR(x)), log(d - 1)), objective,
            method = "BFGS", control = list(maxit = 2000, reltol = 1e-12)))
    oracle <- candidates[[which.min(vapply(candidates, `[[`, 0.0, "value"))]]
    expect_equal(attr(fit, "logLik"), -oracle$value, tolerance = 1e-8)
    expect_equal(as.numeric(fit), c(oracle$par[1], exp(oracle$par[2]),
                                  1 + exp(oracle$par[3])), tolerance = 2e-3)
    expect_equal(names(fit), c("mu", "sigma", "df"))
    expect_equal(attr(fit, "logLik"), sum(dlst(x = x, mu = fit[1], sigma = fit[2], df = fit[3], log = TRUE)), tolerance = 1e-10)

  }
})

test_that("Cauchy is attained and normal escapes name mlnorm", {
  set.seed(1)
  x <- rcauchy(200, location = 2, scale = 1.3)
  fit <- suppressWarnings(mllst(x), classes = "univariateML_restricted")
  expect_equal(unname(fit[3]), 1)
  expect_equal(as.numeric(fit[1:2]), as.numeric(mlcauchy(x)), tolerance = 1e-3)
  expect_error(suppressWarnings(mllst(qnorm(((1:200) - 0.5) / 200)), classes = "univariateML_restricted"), "Use `mlnorm`", fixed = TRUE)
  set.seed(1)
  expect_error(suppressWarnings(mllst(rnorm(200)), classes = "univariateML_restricted"), "Use `mlnorm`", fixed = TRUE)
})

test_that("collapse configurations are rejected and allowed ties fit", {
  for (x in list(c(1,2),c(0,0,1,2)))
    expect_error(mllst(x),"Use `mlnorm`",fixed=TRUE)
  for (x in list(rep(1,5),c(0,0,0,1,2)))
    expect_error(mllst(x),"unbounded.*collapse")
  expect_error(suppressWarnings(mllst(c(1:5, NA)), classes = "univariateML_restricted"))
  expect_s3_class(suppressWarnings(mllst(c(0, 0, 1, 2, 10)), classes = "univariateML_restricted"), "univariateML")
})

test_that("std two-cluster escape has a location-scale fit", {
  x <- c(seq(-1e-4, 1e-4, length = 30), seq(0.9999, 1.0001, length = 10))
  expect_error(mlstd(x), "Use `mllst`", fixed = TRUE)
  fit <- suppressWarnings(mllst(x), classes = "univariateML_restricted")
  expect_true(is.finite(attr(fit, "logLik")))
  # Free df prefers Cauchy here: the std face at df=2 is not the lst MLE.
  expect_equal(unname(fit[3]), 1)
  t2 <- optim(c(0, log(1e-4)), function(p) -sum(dlst(x = x, mu = p[1], sigma = exp(p[2]), df = 2, log = TRUE)),
    method = "BFGS", control = list(maxit = 2000, reltol = 1e-12))
  expect_gt(attr(fit, "logLik"), -t2$value + 70)
})

test_that("fixed df agrees with oracle and Cauchy, with correct metadata", {
  skip_unless_tier("full")
  x <- c(-5,-2,-1,0,0,1,2,9)
  for (df in c(1, 2.5, 10)) {
    fit <- suppressWarnings(mllst(x, df = df, tol = 1e-8, iterlim = 5000), classes = "univariateML_restricted")
    objective <- function(p) -sum(dlst(x = x, mu = p[1], sigma = exp(p[2]), df = df, log = TRUE))
    oracle <- optim(c(0,0), objective, method = "BFGS",
                    control = list(reltol = 1e-13, maxit = 3000))
    expect_equal(attr(fit, "logLik"), -oracle$value, tolerance = 1e-9)
    expect_equal(as.numeric(fit[1:2]), c(oracle$par[1],exp(oracle$par[2])), tolerance = 1e-4)
    expect_identical(attr(fit, "fixed"), "df")
    expect_equal(attr(logLik(fit), "df"), 2)
    expect_identical(unname(fit[3]), df)
    if (df == 1) expect_equal(as.numeric(fit[1:2]), as.numeric(mlcauchy(x)), tolerance = 1e-3)
  }
  for (df in c(-1,0,Inf,NaN)) expect_error(suppressWarnings(mllst(x, df = df), classes = "univariateML_restricted"), "positive")
  expect_error(suppressWarnings(mllst(c(0,0,0,1), df = 2), classes = "univariateML_restricted"), "unbounded")
  expect_error(suppressWarnings(mllst(c(0,0,0,1), df = 3), classes = "univariateML_restricted"), "equality")
  expect_s3_class(suppressWarnings(mllst(c(0,0,0,1), df = 4, iterlim = 5000), classes = "univariateML_restricted"), "univariateML")
  expect_s3_class(suppressWarnings(mllst(qnorm((1:100-.5)/100), df = 4), classes = "univariateML_restricted"), "univariateML")
})

test_that("held huge degrees of freedom retain the normal log density", {
  x <- c(-2, -1, 0, 1, 3)
  f <- suppressWarnings(mllst(x, df = 1e300), classes = "univariateML_restricted")
  expect_equal(attr(f, "logLik"), sum(dt((x-f[["mu"]])/f[["sigma"]], df=1e300, log=TRUE)-log(f[["sigma"]])), tolerance=1e-10)
  expect_equal(attr(f, "logLik"), attr(mlnorm(x), "logLik"), tolerance=1e-8)
})

test_that("held Cauchy degrees of freedom allow balanced two-point maxima", {
  f <- suppressWarnings(mllst(c(1,1,2,2),df=1), classes = "univariateML_restricted")
  g <- mlcauchy(c(1,1,2,2))
  expect_equal(f[["mu"]],g[["location"]])
  expect_equal(f[["sigma"]],g[["scale"]])
  expect_equal(attr(f,"logLik"),attr(g,"logLik"))
})


test_that("lst new holds agree with independent multistart likelihoods", {
  skip_unless_tier("full")
  set.seed(8100+4336)
  held_values <- c(mu=0.2,sigma=1.3,df=3)
  samples <- list(rlogis(20),rlogis(100),c(-2,-1,0,0,1,3),c(-1,2),
                  qnorm((1:20-.5)/20),seq(-1,1,length.out=20))
  ld <- function(x,p) stats::dt((x-p[1])/p[2],df=p[3],log=TRUE)-log(p[2])
  for(x in samples)for(mask in 1:7) {
    held <- names(held_values)[as.logical(intToBits(mask)[seq_along(held_values)])]
    args <- as.list(held_values[held])
    f <- tryCatch(suppressWarnings(do.call(mllst,c(list(x=x),args))),error=identity)
    if(inherits(f,"error")) {
      expect_match(conditionMessage(f),"global certificate|[Uu]se `ml|unbounded|collapse|support cannot contain|does not exist|positive")
      next
    }
    expect_identical(unname(as.numeric(f[held])),unname(held_values[held]))
    expect_setequal(attr(f,"fixed"),held)
    expect_equal(attr(logLik(f),"df"),length(held_values)-length(held))
    expect_equal(as.numeric(logLik(f)),sum(ld(x,as.numeric(f))),tolerance=1e-7)
    free <- setdiff(names(held_values),held)
    if(!length(free))next
    encode <- function(p) {z<-c(p[1],log(p[2]));z<-c(z,log(max(p[3]-1,1e-6)));names(z)<-names(held_values);z[free]}
    decode <- function(z) {
      p<-held_values
      for(j in seq_along(z)) {
        k<-match(free[j],names(p))
        p[k]<-if(k==1) z[j] else if(k==2) exp(z[j]) else 1+exp(z[j])
      }
      p
    }
    objective <- function(z) {
      if(any(!is.finite(z))||any(abs(z)>30))return(1e100)
      v<-suppressWarnings(sum(ld(x,decode(z))))
      if(is.finite(v)) -v else 1e100
    }
    # Starts depend on the sample and held values, not on the fitted result.
    values <- c()
    for(shift in c(-1,0,1)) {
      start<-held_values;start[1]<-median(x)+shift;start[2]<-max(.2,sd(x))*exp(shift/2)
      start[held]<-held_values[held]
      o<-suppressWarnings(optim(encode(start),objective,method="Nelder-Mead",
           control=list(maxit=1800,reltol=1e-11)))
      values<-c(values,o$value)
    }
    expect_gte(as.numeric(logLik(f)),-min(values)-2e-6*length(x))
  }
})


test_that("lst conditional collapse, feasibility and invalid holds", {
  expect_error(suppressWarnings(mllst(c(0,0,1),mu=0,df=1), classes = "univariateML_restricted"),"unbounded")
  expect_error(suppressWarnings(mllst(c(0,1),mu=0,df=1), classes = "univariateML_restricted"),"boundary")
  expect_error(suppressWarnings(mllst(c(0,0,1),mu=0), classes = "univariateML_restricted"),"unbounded")
  expect_true(is.finite(logLik(suppressWarnings(mllst(rep(2,4),mu=0,df=3), classes = "univariateML_restricted"))))
  expect_equal(unname(suppressWarnings(mllst(rep(2,4),sigma=1,df=3), classes = "univariateML_restricted")["mu"]), 2, tolerance = 1e-10)
  expect_error(mllst(qnorm((1:100-.5)/100),mu=0),"mlnorm")
  expect_error(suppressWarnings(mllst(1:5,mu=Inf), classes = "univariateML_restricted"),"mu")
  expect_error(suppressWarnings(mllst(1:5,sigma=0), classes = "univariateML_restricted"),"sigma")
})


test_that("location-scale t held-location half ties compare all eligible faces", {
  # The conditional normal face beats the held-location Cauchy collapse.
  expect_error(suppressWarnings(mllst(c(0,1),mu=0), classes = "univariateML_restricted"),"unbounded")
})


test_that("lst held profiles preserve tiny and large units", {
  x<-c(-2,-.5,0,.7,3)
  args<-list(mu=0,df=1e20)
  base<-do.call(mllst,c(list(x=x),args))
  for(unit in c(1e-300,1e300)) {
    fit<-do.call(mllst,c(list(x=x*unit),args))
    expect_equal(unname(fit["sigma"])/unit,unname(base["sigma"]),tolerance=1e-8)
    expect_equal(as.numeric(logLik(fit))+length(x)*log(unit),as.numeric(logLik(base)),tolerance=1e-8)
  }
  expect_equal(unname(base["sigma"]),sqrt(mean(x^2)),tolerance=1e-8)
})

test_that("lst: extreme conditional bracket is checked", {
  f <- mllst(c(0,1e-300,1),mu=0,df=1)
  g <- mllst(c(0,1e-200,1e100),mu=0,df=1)
  expect_equal(unname(f["sigma"])/1e-300,1,tolerance=1e-9)
  expect_equal(unname(g["sigma"])/1e-200,1,tolerance=1e-9)
  expect_gt(as.numeric(logLik(f)),686)
  expect_equal(as.numeric(logLik(g))+3*log(1e100),as.numeric(logLik(f)),tolerance=1e-10)
  expect_error(mllst(c(0,1e-300,1),mu=0,df=1,iterlim=1))
  big <- .Machine$double.xmax
  wide <- mllst(c(big,-big,0),mu=big,df=1)
  expect_equal(unname(wide["sigma"])/big,sqrt((sqrt(73)-5)/6),tolerance=1e-9)
  expect_true(is.finite(as.numeric(logLik(wide))))
})

test_that("lst certificate normal stops expose the normal model", {
  err <- tryCatch(mllst(c(-1,-1,1,1)), error=identity)
  expect_s3_class(err,"univariateML_limit")
  expect_identical(err$model,"norm")
  expect_equal(unname(err$estimates),c(0,1))
  expect_true(is.finite(err$loglik_lower))
  expect_gte(err$loglik_upper,err$loglik_lower)
})


test_that("iterlim controls the global certificate and keeps budget witnesses", {
  x <- c(0.050954662455960954,-0.41009991819347347,-0.27514948570271125,1.738894665940981,0.7827929830488856,-0.6094885407586247,0.16676804415486185,2.1605246276102874,-0.2387465089482371,-2.306020779595189,0.7712778390740149,0.868444961637359,1.0920372377409862,-0.6483986076864828,0.46991123089786935,-0.42877220249733083,-0.6711991838272713,-0.02262549573968949,-1.4089791730105745,0.03065718253139144,0.7394838316847435,-0.9188201716268543,-0.9824239413172151,-1.2717118121176605,0.7072827328968989,1.1005705147845657,-0.31552546144261623,0.24877221879696262,-0.7638326991319095,-0.8839285063895818,0.6899451665252806,-0.06974028824316554,-0.497841648238298,0.8381413762133866,-0.26457437687827884,-0.38679889567518655,-0.1278879326472602,-0.06134395969980899,-1.9342834627670904,-0.9650194594318576,0.12782341531106875,-0.5397482053246428,1.393079864160065,-1.8866780642217882,0.48159934707033075,0.37619107597635915,-0.7842379492323549,0.16661327780961455,0.06570257810373901,1.5033378387590548,-1.5584653425173214,0.5575584145186088,-0.7733568166152429,0.17687773844287813,-0.453478962001212,-2.6420087840828708,-2.0359122776319354,0.40101402508509254,2.637322231411576,-1.2594962766931357,0.896216299275718,-1.124759799790428,-0.31742515720096587,-0.3950423506433641,2.0094231968658294,0.6377817892826372,1.362962386207389,0.4899601440673617,0.7184328548359303,0.7179914812225302,0.616123650652679,0.2661075130421014,-0.6585341582181332,-1.012868755256849,-0.5993024660073559,1.0810268064227586,0.5679558382979852,1.3096494218560304,0.8540889501811413,-1.3334550306342379)
  err <- tryCatch(mllst(x,iterlim=7),error=identity)
  expect_s3_class(err,"univariateML_budget")
  expect_match(conditionMessage(err),"Raising iterlim may resolve")
  expect_true(is.finite(err$loglik_lower))
  expect_true(length(err$candidates)>0)
  expect_s3_class(mllst(x,iterlim=20),"univariateML")
})

test_that("held-scale location certificates retain both equal maxima", {
  e <- tryCatch(mllst(c(-3,3),sigma=1,df=3),error=identity)
  expect_s3_class(e,"univariateML_unresolved")
  expect_equal(nrow(fit_payload(e)$candidates),2L)
  expect_true(is.finite(fit_payload(e)$loglik_lower))
  expect_true(is.finite(fit_payload(e)$loglik_upper))
  expect_equal(unname(mllst(c(-1,1),sigma=1,df=3)["mu"]),0,tolerance=1e-8)
})


test_that("held free-shape certification preserves the golden fit", {
  g <- jsonlite::fromJSON(file.path(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"),"lst","golden.json"))
  for (held in list("mu","sigma",c("mu","sigma"))) {
    args <- g$estimates[held]
    f <- do.call(mllst,c(list(x=g$data,iterlim=1000),args))
    expect_s3_class(f,"univariateML")
    expect_identical(unname(as.numeric(f[held])),unname(as.numeric(unlist(args))))
    expect_setequal(attr(f,"fixed"),held)
    expect_identical(attr(f,"certified"),TRUE)
    expect_true(all(is.finite(f)))
    expect_gte(as.numeric(logLik(f)),g$logLik-1e-6*length(g$data))
    expect_error(do.call(mllst,c(list(x=g$data,iterlim=1),args)),
      class=if(identical(held,"sigma")) "univariateML_budget" else "univariateML_numerical")
  }
})


test_that("balanced Cauchy fits refuse a rounded endpoint midpoint", {
  a <- 2^20
  b <- a + 2^-32
  e <- tryCatch(mllst(c(a,a,b,b),df=1),error=identity)
  expect_s3_class(e,"univariateML_numerical")
  expect_true(is.finite(e$loglik_lower))
  expect_identical(e$loglik_upper,Inf)
})


test_that("finite range overflow is numerical rather than invalid input", {
  e <- tryCatch(mllst(c(-1e308,0,1e308),df=3),error=identity)
  expect_s3_class(e,"univariateML_numerical")
  expect_identical(e$loglik_upper,Inf)
})


test_that("held solver exhaustion carries structured numerical details", {
  for (held in list(list(df=3),list(mu=0,df=3))) {
    e <- tryCatch(do.call(mllst,c(list(x=c(-3,-1,.2,1,8),iterlim=1),held)),error=identity)
    expect_s3_class(e,"univariateML_numerical")
    expect_true(is.finite(e$loglik_lower))
    expect_identical(e$loglik_upper,Inf)
  }
})

test_that("lst shape-only certificate honors the held-location shape exemption", {
  f <- mllst(c(-100,100),mu=0,sigma=1)
  expect_gt(unname(f["df"]),0)
  expect_lt(unname(f["df"]),.5)
  expect_length(attr(f,"restricted"),0L)
  expect_equal(as.numeric(logLik(f)),sum(dt(c(-100,100),df=f["df"],log=TRUE)),tolerance=1e-10)
  e <- tryCatch(mllst(c(-1,1),mu=0,sigma=1),error=identity)
  expect_s3_class(e,"univariateML_limit")
  expect_identical(e$model,"norm")
})

test_that("lst free-shape held solver stops retain a finite witness", {
  g <- jsonlite::fromJSON(file.path(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"),"lst","golden.json"))
  for(held in list("mu","sigma",c("mu","sigma"))) {
    e <- tryCatch(do.call(mllst,c(list(x=g$data,iterlim=1),g$estimates[held])),error=identity)
    expect_s3_class(e,if(identical(held,"sigma")) "univariateML_budget" else "univariateML_numerical")
    expect_true(is.finite(e$loglik_lower))
    expect_identical(e$loglik_upper,Inf)
    expect_gt(nrow(e$candidates),0L)
  }
})


test_that("lst symmetry proves distinct global maximizers", {
  e <- tryCatch(mllst(c(-100,-99,0,99,100),df=.5),error=identity)
  expect_s3_class(e,"univariateML_unresolved")
  expect_true(is.finite(fit_payload(e)$loglik_lower))
  expect_identical(fit_payload(e)$loglik_upper,Inf)
  expect_equal(nrow(fit_payload(e)$candidates),2L)
})

test_that("signed normal bounds certify a held-location normal face", {
  e <- tryCatch(mllst(c(-1,2),mu=.2),error=identity)
  expect_s3_class(e,"univariateML_limit")
  expect_identical(e$model,"norm")
  expect_identical(e$certified,TRUE)
  expect_true(is.finite(e$loglik_upper))
})

test_that("lst signed normal profile retains the normal limit class", {
  e <- tryCatch(mllst(qnorm((1:100-.5)/100),mu=0),error=identity)
  expect_s3_class(e,"univariateML_limit")
  expect_identical(e$model,"norm")
  expect_identical(e$certified,TRUE)
  expect_true(is.finite(e$loglik_upper))
  expect_match(conditionMessage(e),"Use `mlnorm`",fixed=TRUE)
})

test_that("extreme Student shapes retain tails and finite draws", {
  for (nu in c(1e8, 1e100, .Machine$double.xmax)) {
    for (f in list(mllst(mu=0,sigma=1,df=nu), mlstd(mean=0,sd=1,nu=nu),
                   mlsstd(mean=0,sd=1,nu=nu,xi=2), mlht(mu=0,nu=nu,sigma=1),
                   mlst(xi=0,omega=1,alpha=2,nu=nu))) {
      p <- c(.01,.25,.5,.75,.99)
      expect_equal(pml(qml(p,f),f),p,tolerance=1e-9)
      expect_true(all(is.finite(pml(0,f))))
      set.seed(163)
      expect_true(all(is.finite(rml(100,f))))
    }
  }
})

test_that("huge Student shapes preserve logarithmic tails", {
  f <- mllst(mu=0,sigma=1,df=.Machine$double.xmax)
  x <- c(10,40,100,1000)
  lp <- pml(x,f,lower.tail=FALSE,log.p=TRUE)
  expect_equal(lp,pnorm(x,lower.tail=FALSE,log.p=TRUE),tolerance=1e-12)
  expect_equal(qml(lp,f,lower.tail=FALSE,log.p=TRUE),x,tolerance=1e-10)
})

test_that("Student density overflow preserves the scaled squared radius", {
  nu <- .Machine$double.xmax
  x <- c(1.3407807929942597e+154,1.4e+154)
  target <- c(-6.2303296397089188e+307,-6.6272046396795535e+307)
  expect_equal(dstd(x,0,1,nu,log=TRUE)/target,c(1,1),tolerance=1e-12)
  expect_equal(dsstd(x,0,1,nu,1,log=TRUE)/target,c(1,1),tolerance=1e-12)
  expect_equal(dlst(x,0,1,nu,log=TRUE)/target,c(1,1),tolerance=1e-12)
  expect_equal(dstd(x,0,1,nu),c(0,0))
})

test_that("subunit Student joint search returns an accurate uncertified fit", {
  x <- c(-3,-1,-.4,.2,.8,1.1,2,5)
  f <- mllst(x,df=.4,tol=1e-10)
  expect_identical(attr(f,"certified"),FALSE)
  expect_equal(unname(f[["mu"]]),.58152104884899293051,tolerance=1e-10)
  expect_equal(unname(f[["sigma"]]),.74878786032077519987,tolerance=1e-10)
  expect_identical(unname(f[["df"]]),.4)
})

test_that("Student t improves on the normal in face-sim seam regressions", {
  cases <- c("686161" = 25L, "696112" = 100L, "706921" = 400L, "716007" = 1600L)
  for (seed in names(cases)) {
    set.seed(as.integer(seed), "Mersenne-Twister", "Inversion", "Rejection")
    x <- rnorm(cases[[seed]])
    fit <- mllst(x)
    scale <- fit[[2]]
    normal_scale <- sqrt(mean((x - mean(x))^2))
    gain <- sum(dt((x - fit[[1]]) / scale, df = fit[[3]], log = TRUE) -
                log(scale) - dnorm(x, mean(x), normal_scale, log = TRUE))
    expect_true(all(is.finite(fit)), info = seed)
    expect_true(gain > 0, info = seed)
    expect_true(isTRUE(attr(fit, "certified")), info = seed)
  }
})
