context("mlbbinom")

bb_sample <- function() {
  set.seed(720)
  rbbinom(n = 500, size = 10, alpha = 2, beta = 3)
}

test_that("known size and fixed shapes have correct attributes", {
  x <- bb_sample()
  for (held in list(list(), list(alpha=2), list(beta=3))) {
    fit <- do.call(mlbbinom, c(list(x=x, size=10), held))
    expect_equal(names(fit), c("size", "alpha", "beta"))
    expect_equal(attr(fit,"fixed"), c("size", names(held)))
    expect_equal(attr(logLik(fit),"df"), 2L-length(held))
    expect_equal(attr(fit,"logLik"), sum(dbbinom(x = x, size = 10, alpha = fit[2], beta = fit[3], log = TRUE)), tolerance=1e-9)
    expect_equal(AIC(fit), -2*as.numeric(logLik(fit))+2*(2-length(held)))
    if (length(held)) expect_equal(unname(fit[names(held)]), held[[1]])
  }
  expect_error(mlbbinom(x), "requires `size`")
  expect_error(mlbbinom(x,size=9), "smaller")
  expect_equal(attr(mlbbinom(x,size=10,alpha=2,beta=3), "fixed"), c("size","alpha","beta"))
  for (size in c(-1, 1.5, Inf)) expect_error(mlbbinom(x,size=size), "nonnegative integer")
})

test_that("faces and nonidentification are explicit", {
  expect_error(mlbbinom(c(4,5,5,6,5,4,6,5,5,5),size=10), "Use `mlbinom\\(x, size = 10\\)`")
  expect_error(mlbbinom(c(0,7,0,7),size=7), "two-point distribution")
  expect_error(mlbbinom(c(0,0),size=7), "point mass")
  bern <- mlbbinom(c(0,1,1,0),size=1)
  zero <- mlbbinom(c(0,0),size=0)
  expect_false(attr(bern,"unique"))
  expect_false(attr(zero,"unique"))
  expect_equal(attr(bern,"maximizer_shape_ray"),c(.5,.5))
  expect_equal(attr(zero,"free_positive_shapes"),c(1,1))
  expected <- c(.5,.5)
  actual <- unname(bern[c("alpha","beta")])
  expect_length(actual, length(expected))
  expect_true(all(abs(actual - expected) <= 1e-10 * abs(expected)))
  expect_equal(unname(zero[c("alpha","beta")]),c(1,1))
  expect_equal(as.numeric(logLik(bern)),-4*log(2))
  expect_equal(as.numeric(logLik(zero)),0)
  fit <- mlbbinom(c(0,1,1,0,1),size=1,alpha=2)
  expect_equal(unname(fit["beta"]),4/3,tolerance=1e-8)
})

test_that("fit agrees with slow multistart reference oracle", {
  skip_unless_tier("full")
  x <- bb_sample()
  for (held in list(list(),list(alpha=.4),list(beta=8))) {
    objective <- function(theta) {
      ab <- if (!length(held)) exp(theta) else if (names(held)=="alpha") c(held[[1]], exp(theta)) else c(exp(theta),held[[1]])
      -sum(dbbinom(x = x, size = 10, alpha = ab[1], beta = ab[2], log = TRUE))
    }
    values <- vapply(c(.05,.5,2,10,100), function(start) {
      optim(rep(log(start),if (length(held)) 1 else 2),objective,method="L-BFGS-B",lower=-10,upper=10,control=list(maxit=2000,factr=1e3))$value
    },numeric(1))
    fit <- do.call(mlbbinom,c(list(x=x,size=10),held))
    expect_equal(attr(fit,"logLik"),-min(values),tolerance=1e-7)
  }
})

test_that("beta-binomial quantiles invert the internal CDF", {
  fit <- mlbbinom(bb_sample(),size=10)
  for (lower in c(TRUE,FALSE)) for (log in c(TRUE,FALSE)) {
    u <- c(0,1e-12,.1,.5,.9,1-1e-12,1)
    p <- if (log) log(u) else u
    q <- qml(p,fit,lower.tail=lower,log.p=log)
    expect_equal(q[c(1,7)],if (lower) c(0,10) else c(10,0))
    f <- pml(q,fit,lower.tail=lower,log.p=log)
    prev <- pml(q-1,fit,lower.tail=lower,log.p=log)
    if (lower) {
      expect_true(all(f>=p))
      expect_true(all(prev[q>0]<p[q>0]))
    } else {
      expect_true(all(f<=p))
      expect_true(all(prev[q>0]>p[q>0]))
    }
  }
  expect_warning(expect_true(is.nan(qml(-.1,fit))),"NaNs")
  expect_true(is.na(qml(NA_real_,fit)))

})


test_that("bbinom: both held shapes permit exact size profiling", {
 set.seed(88)
 for(x in c(lapply(c(20,100),function(n) rbbinom(n = n, size = 8, alpha = 2, beta = 3)),list(c(0,0),c(0,1),c(2,2,3),rep(3,4)))) {
  for(size in list(8,NULL)) {
   f<-mlbbinom(x,size=size,alpha=2,beta=3)
   grid<-if(is.null(size)) seq(max(x),100) else size
   oracle<-max(vapply(grid,function(k)sum(dbbinom(x = x, size = k, alpha = 2, beta = 3, log = TRUE)),0.))
   expect_equal(attr(f,"logLik"),oracle,tolerance=1e-9)
   expect_identical(unname(f[c("alpha","beta")]),c(2,3))
   expect_setequal(attr(f,"fixed"),c(if(!is.null(size)) "size","alpha","beta"))
  }
 }
 expect_error(mlbbinom(1:3,size=NULL),"together with both shapes is not implemented")
 expect_error(mlbbinom(rep(3,3),size=NULL,beta=3),"point mass")
})

test_that("bbinom: P3 unfinished optimizer stops", {
  g <- jsonlite::fromJSON(file.path(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"), "bbinom", "golden.json"))
  x <- g$data
  expect_error(mlbbinom(x, iterlim=1, tol=1e-10, size=10),
               "[Ff]ail|converge|unresolved|exhausted|score check")
})

test_that("bbinom: retained free-size guards identify the unresolved profile", {
  expect_error(mlbbinom(c(0,1,2,4,8),size=NULL), "binomial and two-point limits.*no usable bound")
  far <- mlbbinom(c(0,1,2,4,8),size=NULL,beta=1e9)
  expect_true(attr(far, "certified"))
  expect_equal(unname(far["size"]),2079866221,tolerance=0)
  # Fixed alpha with beta proportional to size approaches NB with that
  # alpha held. Reflecting x to N-x would change the observed sample.
  x <- 0:10; alpha <- 2; mu <- 3
  for(N in c(1000,10000)) {
    finite <- dbbinom(x=x,size=N,alpha=alpha,beta=N*alpha/mu)
    face <- dnbinom(x,size=alpha,mu=mu)
    expect_lt(max(abs(finite-face)),2/N)
  }
})


test_that("held beta free-size fit has a certified tail", {
 x <- c(0, 1, 2, 4)
 f <- mlbbinom(x, size=NULL, beta=.5)
 expect_equal(unname(f["size"]), 4, tolerance = 0)
 expect_equal(attr(f,"fixed"), "beta")
 grid <- vapply(4:30, function(n) attr(mlbbinom(x,size=n,beta=.5),"logLik"), 0.)
 expect_equal(attr(f,"logLik"), max(grid), tolerance=1e-8)
 expect_error(mlbbinom(rep(3,4),size=NULL,beta=2), "point mass")
 zero <- mlbbinom(c(0,0),size=NULL,beta=2)
 expect_equal(as.numeric(zero),c(0,1,2))
 expect_true(attr(zero,"certified"));expect_false(attr(zero,"unique"))
 expect_equal(attr(zero,"free_positive_shapes"),c(1,0))
 expect_equal(as.numeric(logLik(zero)),0)
 expect_true(attr(mlbbinom(x,size=NULL,beta=1e9), "certified"))
})

test_that("seeded held-beta profiles agree with dense size enumeration", {
  set.seed(113)
  for (rep in 1:6) {
    x <- c(0, 4, sample(0:4, 8, replace=TRUE))
    b <- if (rep %% 2) .5 else 1.2
    fit <- mlbbinom(x, size=NULL, beta=b)
    oracle <- vapply(4:40, function(n) attr(mlbbinom(x,size=n,beta=b),"logLik"), 0.)
    expect_gte(attr(fit,"logLik"), max(oracle)-1e-7)
  }
})

test_that("held alpha free-size certificates and stopping outcomes", {
  x <- c(0, 0, 1, 1)
  fit <- mlbbinom(x, size=NULL, alpha=1)
  expect_equal(unname(fit["size"]), 1, tolerance = 0)
  expect_equal(attr(fit, "fixed"), "alpha")
  grid <- vapply(1:30, function(n) attr(mlbbinom(x,size=n,alpha=1),"logLik"), 0.)
  expect_equal(attr(fit,"logLik"), max(grid), tolerance=1e-7)
  zero <- mlbbinom(c(0,0),size=NULL,alpha=1)
  expect_equal(as.numeric(zero),c(0,1,1))
  expect_true(attr(zero,"certified"));expect_false(attr(zero,"unique"))
  expect_equal(attr(zero,"free_positive_shapes"),c(0,1))
  expect_equal(as.numeric(logLik(zero)),0)
  expect_error(mlbbinom(c(3,3),size=NULL,alpha=1), "point mass")
  expect_true(attr(mlbbinom(c(0,1001),size=NULL,alpha=1), "certified"))
  x <- c(0,0,0,10)
  e <- tryCatch(mlbbinom(x,size=NULL,alpha=1),error=identity)
  expect_s3_class(e,"univariateML_limit")
  expect_identical(e$model,"nbinom")
  expect_equal(e$estimates,c(size=1,prob=1/3.5))
  expect_equal(e$limit_loglik,sum(dnbinom(x,size=1,mu=mean(x),log=TRUE)))
  expect_match(conditionMessage(e),"mlnbinom")
  flat <- c(0,0,0,2)
  expect_error(mlbbinom(flat,size=NULL,alpha=1),class="univariateML_limit")
  expect_equal(unname(mlbbinom(flat,size=NULL,alpha=.99)["size"]),32,tolerance=0)
})

test_that("signed zero-score face and small finite gains are distinguished", {
  expect_error(mlbbinom(c(0,1,1,2),size=2), "Use `mlbinom")
  x <- c(rep(0L,25001),rep(1L,50000),rep(2L,25001))
  f <- mlbbinom(x,size=2)
  expected <- c(25000,25000)
  actual <- unname(f[c("alpha","beta")])
  expect_length(actual, length(expected))
  expect_true(all(abs(actual - expected) <= 1e-10 * abs(expected)))
})

test_that("binomial certificate exposes its face witness", {
  e <- tryCatch(mlbbinom(c(0,1,1,2),size=2),error=identity)
  expect_s3_class(e,"univariateML_limit")
  expect_equal(e$model,"binom")
  expect_equal(unname(e$estimates),c(2,.5))
  expect_true(nrow(e$candidates)>=1)
})

test_that("general-size profiles retain finite gains below the old preference", {
  x <- rep(0:3,c(12501,37499,37499,12501))
  f <- mlbbinom(x,size=3)
  expected <- c(18749.5,18749.5)
  actual <- unname(f[c("alpha","beta")])
  expect_length(actual, length(expected))
  expect_true(all(abs(actual - expected) <= 1e-10 * abs(expected)))
})

test_that("curvature closes near-zero negative face comparisons", {
  x <- rep(0:3,c(1000,3001,2999,1000))
  e <- tryCatch(mlbbinom(x,size=3),error=identity)
  expect_s3_class(e,"univariateML_limit")
  expect_equal(e$kind,"limit")
  expect_true(all(is.finite(e$candidates$loglik_lower)))
  expect_true(all(is.finite(e$candidates$size)))
})

test_that("fixed-size saturated tables enclose the public coefficients", {
  for (case in list(list(n=3,a=2,b=3,f=c(10,12,9,4)),
                    list(n=6,a=1,b=1,f=rep(1,7)))) {
    x <- rep(0:case$n,case$f)
    for (held in list(list(),list(alpha=case$a),list(beta=case$b))) {
      f <- do.call(mlbbinom,c(list(x=x,size=case$n),held))
      expect_equal(unname(f[c("alpha","beta")]),c(case$a,case$b),tolerance=1e-10)
    }
  }
})

test_that("unattainable coefficient accuracy stops with a finite witness", {
  x <- c(0,1,1,2,2,3,4,5,7,10)
  for (held in list(list(),list(alpha=2),list(beta=3))) {
    e <- tryCatch(do.call(mlbbinom,c(list(x=x,size=10,tol=1e-18),held)),error=identity)
    expect_s3_class(e,"univariateML_numerical")
    expect_s3_class(e,"univariateML_tolerance")
    expect_gt(e$attainable_tol,1e-18)
    expect_match(conditionMessage(e),"numerical accuracy failure")
    expect_true(any(is.finite(e$candidates$alpha) & is.finite(e$candidates$beta)))
    expect_true(all(is.finite(e$candidates$loglik_lower)))
  }
})

test_that("a rising beta-binomial profile clears the old size cap", {
  x <- c(2,4,0,1,4,0,1,2,1,4,3,3,0,1,0,0)
  f <- mlbbinom(x,size=NULL,beta=1e9)
  expect_true(attr(f,"certified"))
  expect_equal(unname(f["size"]),564234131,tolerance=0)
  expect_lte(abs(unname(f["alpha"])-2.880010114647486),1e-10*2.880010114647486)
  expect_equal(unname(f["beta"]),1000000000.0,tolerance=0)
  expect_equal(as.numeric(logLik(f)),-27.264802314667833,tolerance=1e-10)
  expect_error(mlbbinom(x,size=NULL,beta=1e9,iterlim=1),class="univariateML_budget")
})

test_that("large-count beta-binomial logLik retains the exact-input reference", {
  x <- c(1000000,1000001,1000003,1000008,1000011)
  fit <- mlbbinom(x,size=1000019,alpha=1.9337387365835597,beta=2.9406650178896676)
  expect_equal(as.numeric(logLik(fit)),-164.81779817797852,tolerance=1e-10)
  # Free size: the 60-digit profile peaks at size 2003591.
  fit <- mlbbinom(x,size=NULL,alpha=1.9337387365835597,beta=2.9406650178896676)
  expect_equal(as.numeric(logLik(fit)),-70.614524613750582,tolerance=1e-10)
})

test_that("beta-binomial size-zero maxima honor holds and return two shape witnesses", {
  for (size in list(NULL, 0)) for (alpha in list(NULL, 1)) for (beta in list(NULL, 1)) {
    f <- mlbbinom(rep(0, 4), size = size, alpha = alpha, beta = beta)
    expect_true(attr(f, "certified"))
    expect_identical(attr(f, "unique"), !is.null(alpha) && !is.null(beta))
    if (attr(f, "unique")) next
    rows <- attr(f, "maximizers")
    cols <- c("size", "alpha", "beta")
    expect_gte(nrow(unique(rows[cols])), 2L)
    expect_equal(as.numeric(rows[1, cols]), as.numeric(f))
    expect_true(all(rows$size == 0))
    expect_true(all(rows$alpha > 0 & rows$beta > 0))
    if (!is.null(alpha)) expect_true(all(rows$alpha == alpha))
    if (!is.null(beta)) expect_true(all(rows$beta == beta))
    expect_identical(attr(f, "maximizer_set")$pieces[[1]]$kind, "box")
  }
  f <- mlbbinom(rep(1, 4), size = NULL, alpha = 1, beta = 2)
  expect_true(attr(f, "certified"))
  expect_false(attr(f, "unique"))
  rows <- attr(f, "maximizers")
  expect_equal(rows$size, c(1, 2))
  expect_equal(rows$alpha, c(1, 1))
  expect_equal(rows$beta, c(2, 2))
  expect_equal(attr(f, "logLik"), -4 * log(3))
  expect_identical(attr(f, "maximizer_set")$pieces[[1]]$kind, "points")
})

test_that("the size-one beta-binomial shape ray retains every positive total shape", {
  x <- c(0, 1, 1)
  f <- mlbbinom(x, size = 1)
  relation <- attr(f, "maximizer_set")$pieces[[1]]
  expect_identical(relation$form, "part_over_sum")
  rows <- attr(f, "maximizers")
  expect_gte(nrow(rows), 2L)
  expect_equal(rows$alpha / (rows$alpha + rows$beta), rep(mean(x), nrow(rows)))
  expect_true(all(rows$alpha > 0 & rows$beta > 0))
})
