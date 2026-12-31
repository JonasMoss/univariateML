context("mllomax")

## Data generation.
set.seed(313)
tiny_data <- rlomax(n = 10, lambda = 1, kappa = 7)
small_data <- rlomax(n = 100, lambda = 10, kappa = 3)
medium_data <- rlomax(n = 1000, lambda = 1/2, kappa = 2)
large_data <- rlomax(n = 10000, lambda = 20, kappa = 13)

## Checks if the ML is correct.
mle2 <- suppressWarnings(nlm(function(p) {
  -sum(dlomax(x = small_data, lambda = p[1], kappa = p[2], log = TRUE))
}, p = c(1, 1))$estimate)

mle3 <- suppressWarnings(nlm(function(p) {
  -sum(dlomax(x = medium_data, lambda = p[1], kappa = p[2], log = TRUE))
}, p = c(1, 1))$estimate)

mle4 <- suppressWarnings(nlm(function(p) {
  -sum(dlomax(x = large_data, lambda = p[1], kappa = p[2], log = TRUE))
}, p = c(1, 1))$estimate)

expect_equal(mle2, as.numeric(mllomax(small_data)), tolerance = 1e-3)
expect_equal(mle3, as.numeric(mllomax(medium_data)), tolerance = 1e-3)
expect_equal(mle4, as.numeric(mllomax(large_data)), tolerance = 1e-3)

## Checks warning with small iterlim.
## expect_warning(mllomax(small_data, iterlim = 1))

## Error when the MLE does not exist.
expect_error(suppressWarnings(mllomax(airquality$Wind)))
expect_error(suppressWarnings(mllomax(tiny_data, start = median(tiny_data))))

## Finds errors with na and data out of bounds.
expect_error(mllomax(c(tiny_data, NA)))
expect_error(mllomax(c(0, tiny_data)))
expect_error(
  mllomax(rep(1, 5)),
  "Use `mlexp`"
)

## Checks that na.rm works as intended.
expect_equal(
  coef(mllomax(small_data)),
  coef(mllomax(c(small_data, NA), na.rm = TRUE))
)

## Is the log-likelihood correct?
est <- mllomax(small_data, na.rm = TRUE)
expect_equal(
  sum(dlomax(x = small_data, lambda = est[1], kappa = est[2], log = TRUE)),
  attr(est, "logLik")
)

## Check class.
expect_equal(attr(est, "model"), "Lomax")
expect_equal(class(est), "univariateML")

## Check support.
expect_equal(class(attr(est, "support"))[[1]], "numeric")

## Controls are tol and iterlim; the lambda0 start value was removed for 2.0.
fit_default <- mllomax(medium_data)
fit_tight <- mllomax(medium_data, tol = 1e-12)
expect_equal(coef(fit_tight), coef(fit_default), tolerance = 1e-6)
expect_error(mllomax(medium_data, lambda0 = 1), "`mllomax` has no argument `lambda0`")
expect_error(mllomax(medium_data, reltol = 1e-6), "`mllomax` has no argument `reltol`")

test_that("lomax fitting respects extreme scale changes", {
  set.seed(1)
  x <- ml_simulate("mllomax", 50)
  f <- mllomax(x)
  for (s in c(1e-300,1e300)) {
    g <- mllomax(x*s)
    expect_equal(attr(g,"logLik")+length(x)*log(s),attr(f,"logLik"),tolerance=1e-6)
  }
})

test_that("Lomax moment equality can have an attained fit or exponential escape", {
  for(x in list(c(1,1,40,60),c(1,1,1,1,20,20,20,36))) {
    expect_equal(mean(x^2),2*mean(x)^2)
    f <- mllomax(x)
    profile <- function(t) {l<-exp(t); S<-sum(log1p(l*x)); k<-length(x)/S; length(x)*(log(k)+t-1)-S}
    o <- optimize(profile,c(-15,5),maximum=TRUE,tol=1e-12)
    expect_equal(attr(f,"logLik"),o$objective,tolerance=1e-9)
  }
  expect_error(mllomax(c(1,1,4,12)),"ml exp|mlexp|ml.*exp")
})

test_that("a negative Lomax boundary score need not imply global escape", {
  x <- c(1,1,40,59)
  expect_lt(mean(x^2),2*mean(x)^2)
  f <- mllomax(x)
  profile <- function(t) {l<-exp(t); S<-sum(log1p(l*x)); k<-length(x)/S; length(x)*(log(k)+t-1)-S}
  o <- optimize(profile,c(-10,5),maximum=TRUE,tol=1e-12)
  expect_equal(attr(f,"logLik"),o$objective,tolerance=1e-9)
  expect_gt(attr(f,"logLik"),-length(x)*(log(mean(x))+1))
})

test_that("Lomax no longer takes a starting hint", {
  x<-c(1,1,2,3,100)
  for(start in c(1e-300,1e300)) {
    expect_error(mllomax(x,lambda0=start),"`mllomax` has no argument `lambda0`")
  }
})

test_that("Lomax exact criterion resolves nonlocal maxima", {
  samples <- list(c(1,100),c(.001,4,6),c(.001,1,2),c(1,29),c(1,1,1,12,12))
  gaps <- c(.590084,1.338305,.652423,.001924,1.90927e-4)
  rates <- c(0.7721986394822588, 1394.0822389719701, 1039.2879097707425, 0.23698695319903593, 0.03596229860503347)
  shapes <- c(0.40553600650270355, 0.1618879518227893, 0.1960813444978726, 0.8787077236096766, 6.0716127841124825)
  for (j in seq_along(samples)) {
    x <- samples[[j]]; f <- mllomax(x,tol=1e-12)
    expect_length(f, 2L)
    expect_equal(f[["lambda"]], rates[j], tolerance = 1e-10)
    expect_equal(f[["kappa"]], shapes[j], tolerance = 1e-10)
    expect_equal(attr(f,"logLik")+length(x)*(log(mean(x))+1),gaps[j],tolerance=5e-7)
    for (s in c(1e-200,1e200)) {
      g <- mllomax(x*s,tol=1e-12)
      expect_equal(as.numeric(g)*c(s,1),as.numeric(f),tolerance=1e-6)
    }
    g <- mllomax(rep(x,50),tol=1e-12)
    expect_equal(as.numeric(g),as.numeric(f),tolerance=1e-6)
    expect_equal(attr(g,"logLik")/50,attr(f,"logLik"),tolerance=1e-10)
  }
  for(x in list(c(1,10),c(1,28),rep(1,5))) expect_error(mllomax(x),"mlexp")
  set.seed(5)
  expect_error(mllomax(rexp(10)),"mlexp")
})

test_that("Lomax agrees with a slow independent psi and density oracle", {
  skip_unless_tier("full")
  set.seed(4801)
  for (j in seq_len(220)) {
    n <- c(2L,3L,5L,10L,50L)[1L+(j-1L)%%5L]
    x <- if(j%%2L) rexp(n) else rlomax(n = n, lambda = 1, kappa = runif(1, 0.3, 5))
    y <- x/mean(x); logubar <- -mean(log(y)); ubar <- exp(logubar)
    # Independent existence criterion, including every grid-local minimum.
    psi <- function(u) mean(log(exp(-u)+u*y))
    ug <- sort(unique(c(exp(seq(-25,logubar,length.out=1201)),seq(0,ubar,length.out=1201)[-1])))
    pv <- vapply(ug,psi,0.)
    ids <- which(pv[-c(1,length(pv))] <= pv[-c(length(pv)-1,length(pv))] &
                 pv[-c(1,length(pv))] <= pv[-c(1,2)])+1L
    minpsi <- min(pv)
    for (i in ids) minpsi <- min(minpsi,optimize(psi,ug[c(i-1,i+1)],tol=1e-12)$objective)
    # Internal density, independently profiled in log(lambda).
    profile <- function(t) {
      q <- exp(t); kappa <- 1/mean(log1p(q*y))
      sum(dlomax(x = y, lambda = q, kappa = kappa, log = TRUE))-n*log(mean(x))
    }
    # The theoretical endpoint can exceed the double exponent range.
    # Beyond log q=600 the profile is already far below the face here.
    upper <- min(logubar+ubar,600)
    tg <- seq(-25,upper,length.out=2401)
    lv <- vapply(tg,profile,0.)
    ids <- which(lv[-c(1,length(lv))] >= lv[-c(length(lv)-1,length(lv))] &
                 lv[-c(1,length(lv))] >= lv[-c(1,2)])+1L
    oracle <- max(lv)
    for(i in ids) oracle <- max(oracle,optimize(profile,tg[c(i-1,i+1)],maximum=TRUE,tol=1e-11)$objective)
    boundary <- -n*(log(mean(x))+1); gap <- oracle-boundary
    f <- tryCatch(mllomax(x,tol=1e-12),error=identity)
    if(gap > 1.1e-8*n) {
      expect_lt(minpsi,0)
      expect_false(inherits(f,"error"))
      if(!inherits(f,"error")) expect_gte(attr(f,"logLik"),oracle-1e-8*n)
    } else if(gap < .9e-8*n) {
      expect_true(inherits(f,"error"))
      if(inherits(f,"error")) expect_match(conditionMessage(f),"mlexp")
    }
  }
})

test_that("P2 held subsets agree with multistart reference likelihoods", {
  skip_unless_tier("full")
  set.seed(81029)
  id <- "lomax"
  pn <- c("lambda","kappa")
  held_default <- c(1,2)
  names(held_default) <- pn
  density <- dlomax
  ref <- function(x,p) {
    suppressWarnings(do.call(density,c(list(x=x),as.list(p),list(log=TRUE))))
  }
  samples <- list(n20=ml_simulate(paste0("ml",id),20),
                  n100=ml_simulate(paste0("ml",id),100))
  samples$ties <- rep(samples$n20[1:5],each=4)
  samples$small <- samples$n20[1:2]
  samples$singleton <- samples$n20[1]
  samples$constant <- rep(samples$n20[1],5)
  samples$limit <- rexp(100)
  subsets <- lapply(1:(2^length(pn)-1),function(mask)
    pn[as.logical(intToBits(mask)[seq_along(pn)])])
  for (x in samples) for (held in subsets) {
    hv <- held_default
    args <- c(list(x=x),as.list(hv[held]))
    f <- do.call(get(paste0("ml",id)),args)
    expect_identical(unname(as.numeric(f[held])),unname(hv[held]))
    expect_setequal(attr(f,"fixed"),held)
    p <- setNames(as.numeric(f),pn)
    expect_equal(as.numeric(logLik(f)),sum(ref(x,p)),tolerance=1e-8)
    free <- setdiff(pn,held)
    decode <- function(z) {
      q <- hv
      q[free] <- exp(z)
      q
    }
    cost <- function(z) {
      if(any(!is.finite(z)) || any(abs(z)>40)) return(1e100)
      v <- suppressWarnings(-sum(ref(x,decode(z))))
      if(is.finite(v)) v else 1e100
    }
    if(length(free)) {
      start <- log(hv[free])
      oracles <- lapply(c(-3,-1,0,1,3),function(d)
        optim(start+d,cost,method="BFGS",control=list(maxit=1000,reltol=1e-12))$value)
      best <- min(unlist(oracles))
    } else best <- -sum(ref(x,hv))
    expect_equal(as.numeric(logLik(f)),-best,tolerance=1e-6)
  }
  for (p in pn) for (bad in c(NA_real_,NaN,Inf,-Inf,if(p=="meanlog") numeric() else c(0,-1))) {
    expect_error(do.call(get(paste0("ml",id)),c(list(x=samples$n20),setNames(list(bad),p))))
  }
})

test_that("P2 held existence boundaries", {
expect_error(mllomax(rep(2,3)),"mlexp")
expect_true(is.finite(logLik(mllomax(rep(2,3),kappa=2))))
})

test_that("P2 held solver respects iterlim", {
  expect_error(suppressWarnings(mllomax(c(2,3),kappa=2,iterlim=1)))
})

test_that("lomax: P3 unfinished optimizer stops", {
  g <- jsonlite::fromJSON(file.path(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"), "lomax", "golden.json"))
  x <- g$data
  expect_error(mllomax(x, iterlim=1, tol=1e-10),
               "[Ff]ail|converge|unresolved|exhausted|score check")
})

test_that("lomax: P3 compressed profile rejects exhaustion", {
  g <- jsonlite::fromJSON(file.path(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"), "lomax", "golden.json"))
  x <- rep(g$data, ceiling(4097/length(g$data)))
  expect_error(mllomax(x,iterlim=1,tol=1e-10), "failed to converge")
  fit <- mllomax(x,tol=1e-10)
  # Replication keeps the MLE; the explicit tol=1e-10 gives <1e-13
  # coefficient error in the retained compressed-profile measurements.
  expect_equal(unname(fit["lambda"]),g$estimates$lambda,tolerance=1e-13)
  expect_equal(unname(fit["kappa"]),g$estimates$kappa,tolerance=1e-13)
})

test_that("limit detector describes its numerical comparison", {
  expect_error(mllomax(rep(1, 5)), "certified profile bound.*tolerance")
})

test_that("Lomax help describes the certificate", {
  rd <- umvl_rd_text("mllomax.Rd")
  expect_match(rd, "global profile upper bounds certify", fixed = TRUE)
  expect_match(rd, "numerical search does not establish a finite maximum", fixed = TRUE)
})

test_that("lomax: extreme conditional bracket is checked", {
  expect_error(mllomax(c(1e300,2e300),kappa=1e300),"[Ff]ail|converge|score|iteration")
  f <- mllomax(c(1,2),kappa=1e300)
  expect_equal(unname(f["lambda"])/1e-300,2/3,tolerance=1e-9)
  expect_equal(as.numeric(logLik(f)),2*(log(2/3)-1),tolerance=1e-10)
})

test_that("Lomax certificate failures give no unchecked estimate", {
  expect_error(mllomax(c(.Machine$double.xmin*.Machine$double.eps,1e300)),
               "numerical certificate comparisons")
  expect_error(mllomax(c(1,1,40,59),iterlim=1),
               "certificate budget exhausted")
  expect_error(mllomax(c(1,28)),"certified profile bound.*mlexp")
})

test_that("structured Lomax limits and budgets retain core diagnostics", {
  e <- tryCatch(mllomax(c(1,1,1)),univariateML_limit=identity)
  expect_identical(e$model,"exp")
  expect_equal(e$estimates,c(rate=1))
  expect_equal(e$limit_loglik,-3)
  b <- tryCatch(mllomax(c(1,1,40,59),iterlim=1),univariateML_budget=identity)
  expect_s3_class(b,"univariateML_stop")
  expect_true(is.finite(b$loglik_lower))
  expect_true(b$loglik_upper>=b$loglik_lower)
})

test_that("only the exact constant sample certifies the exponential limit", {
  stop_for <- function(x) tryCatch(mllomax(x), error = identity)
  expect_identical(stop_for(rep(1, 5))$certified, TRUE)
  expect_identical(stop_for(c(1, 28))$certified, FALSE)
})

## A maximum just above the exponential limit (issue 178).
expect_equal(as.numeric(mllomax(c(8, 500, 1910))),
  c(1.0281809273528165e-05, 121.66486432079749), tolerance = 1e-9)
expect_error(mllomax(c(9, 500, 1910)), class = "univariateML_limit")
