test_that("nhyper design, fixed subsets and errors are explicit", {
  expect_error(mlnhyper(3, N=20), "requires `r`")
  expect_error(mlnhyper(3, r=2), "requires `N`")
  expect_error(mlnhyper(3, r=2, N=20, m=NA_real_), "not NA")
  for (args in list(list(r=-1,N=20), list(r=21,N=20), list(r=2,N=2^53),
                    list(r=2,N=20,m=1), list(r=2,N=20,m=21)))
    expect_error(do.call(mlnhyper,c(list(c(3,4)),args)), "whole numbers")
  expect_error(mlnhyper(c(1,3),r=2,N=20), "positive probability")
  expect_error(mlnhyper(21,r=2,N=20), "positive probability")
  expect_error(mlnhyper(5,r=2,N=20,m=19), "positive probability")
  expect_error(mlnhyper(1,r=0,N=20), "positive probability")
  expect_error(mlnhyper(3.5,r=2,N=20), "Non-integral")
  a <- mlnhyper(c(3,4,5),r=2,N=20)
  expect_identical(names(a),c("m","N","r"))
  expect_equal(attr(a,"fixed"),c("N","r"))
  expect_equal(attr(logLik(a),"df"),1)
  b <- mlnhyper(c(3,4,5),r=2,N=20,m=8)
  expect_equal(attr(logLik(b),"df"),0)
  expect_equal(attr(b,"fixed"),c("m","N","r"))
  expect_equal(attr(b,"logLik"),sum(dnhyper(c(3,4,5),8,20,2,log=TRUE)))
  expect_no_warning(z <- mlnhyper(c(0,0),r=0,N=20))
  expect_false(attr(z, "unique"))
  expect_equal(attr(z, "maximizers")$m, c(0, 20))
  expect_match(attr(z, "outcome_message"), "Maximum is not unique")
  expect_equal(as.numeric(z),c(0,20,0))
  expect_equal(attr(z,"logLik"),0)
  expect_equal(attr(mlnhyper(0,r=0,N=0),"logLik"),0)
  expect_equal(unname(mlnhyper(c(2,2),r=2,N=20)["m"]), 20, tolerance = 0)
})

test_that("nhyper integer MLE agrees with independent reference enumeration", {
  set.seed(891)
  ties <- 0
  for (i in seq_len(120)) {
    N <- sample(5:45,1); r <- sample(1:N,1); m <- r + sample.int(N-r+1,1)-1
    x <- if (m == N) rep(r,7) else rnhyper(n = 7, m = m, N = N, r = r)
    a <- suppressWarnings(mlnhyper(x,r=r,N=N))
    grid <- r:(N-max(x)+r)
    ll <- vapply(grid,function(m) {
      if (m == N) return(if (all(x == r)) 0 else -Inf)
      sum(dnhyper(x = x, m = m, N = N, r = r, log = TRUE))
    },0)
    expect_equal(attr(a,"logLik"),max(ll),tolerance=1e-11)
    expect_true(unname(a["m"]) %in% grid[ll >= max(ll)-1e-10])
    ties <- ties + (sum(abs(ll-max(ll))<1e-10)>1)
  }
  # Single observation: ratio is one at m = r*(N+1)/x.
  expect_no_warning(a <- mlnhyper(6,r=2,N=20))
  expect_false(attr(a, "unique"))
  expect_equal(attr(a, "maximizers")$m, c(6, 7))
  expect_equal(unname(a["m"]), 6, tolerance = 0)
})

test_that("nhyper evaluation preserve tails and total-draw endpoints", {
  fit <- mlnhyper(c(3,4,5),r=2,N=20,m=8)
  x <- 2:14



  set.seed(42); a <- rml(30,fit)
  set.seed(42); b <- rnhyper(n = 30, m = 8, N = 20, r = 2)
  expect_equal(a,b)
  d <- univariateML_to_function(fit,"d"); p <- univariateML_to_function(fit,"p")
  q <- univariateML_to_function(fit,"q"); rr <- univariateML_to_function(fit,"r")
  expect_equal(d(3,1e12,2e12,3,log=TRUE),log(.5^3),tolerance=1e-11)
  expect_equal(d(1003,1000,2000,3,log=TRUE),dhyper(3,1000,1000,1003,log=TRUE)+log(3/1003))
  expect_equal(p(500,1000,2000,3,lower.tail=FALSE,log.p=TRUE),phyper(2,1000,1000,500,log.p=TRUE))
  expect_equal(q(-1e-100,8,20,2,log.p=TRUE),14)
  expect_equal(q(-1e-100,8,20,2,lower.tail=FALSE,log.p=TRUE),2)
  expect_equal(q(-1000,8,20,2,log.p=TRUE),2)
  expect_equal(q(-1000,8,20,2,lower.tail=FALSE,log.p=TRUE),14)
  expect_equal(p(14,8,20,2,lower.tail=FALSE,log.p=TRUE),-Inf)
  expect_equal(d(2,20,20,2),1)
  expect_equal(p(c(1,2),20,20,2),c(0,1))
  expect_equal(q(c(0,.5,1),20,20,2),c(2,2,2))
  expect_equal(rr(3,20,20,2),c(2,2,2))
  expect_equal(d(c(0,1),0,0,0),c(1,0))
  expect_equal(p(c(-1,0),0,0,0),c(0,1))
  expect_equal(q(c(0,.5,1),0,0,0),c(0,0,0))
  expect_equal(rr(3,0,0,0),c(0,0,0))
  expect_equal(sum(d(x,8,20,2)),1)
  expect_equal(p(x,8,20,2)+p(x,8,20,2,lower.tail=FALSE),rep(1,length(x)))
})


test_that("nhyper growing-urn limit counts black draws after subtracting r", {
  fit <- mlnhyper(c(3,4,5),r=3,N=2e12,m=1e12)
  x <- 3:30
  expect_equal(dml(x,fit,log=TRUE),dnbinom(x-3,size=3,prob=.5,log=TRUE),tolerance=1e-9)
  nb <- mlnbinom(x-3,size=3)
  expect_equal(unname(nb["prob"]),3/mean(x))
  expect_equal(attr(logLik(nb),"df"),1)
})

test_that("nhyper explicit NULL gives a reason and bootstrap replays held N", {
  x <- c(3,4,5)
  expect_true(is.finite(as.numeric(logLik(mlnhyper(x,N=NULL,r=2)))))
  expect_equal(attr(mlnhyper(x,N=NULL,r=2,m=8),"fixed"),c("m","r"))
  expect_equal(attr(mlnhyper(x,N=20,r=NULL),"fixed"),"N")
  for (args in list(list(),list(m=8))) {
    f <- do.call(mlnhyper,c(list(x=x,N=20,r=2),args))
    set.seed(132)
    b <- suppressWarnings(bootstrapml(f,reps=4,reducer=identity))
    expect_equal(unname(b["N",]),rep(20,4))
    expect_equal(unname(b["r",]),rep(2,4))
    if(length(args)) expect_equal(unname(b["m",]),rep(8,4))
  }
})

test_that("free stopping count matches the reference finite grid", {
  for (N in c(12, 25, 50)) for (m in c(3, 6, 9)) {
    x <- c(3, 4, 5, 4)
    grid <- max(1, max(x) - (N - m)):min(m, min(x))
    ll <- vapply(grid, function(r) sum(dnhyper(x = x, m = m, N = N, r = r, log = TRUE)), 0.0)
    fit <- suppressWarnings(mlnhyper(x, m = m, N = N, r = NULL))
    expect_equal(as.numeric(logLik(fit)), max(ll), tolerance = 1e-10)
    expect_true(unname(fit["r"]) %in% grid[abs(ll - max(ll)) < 1e-10])
    expect_setequal(attr(fit, "fixed"), c("m", "N"))
  }
  expect_no_warning(a <- mlnhyper(3, m = 7, N = 20, r = NULL))
  expect_false(attr(a, "unique"))
  expect_equal(attr(a, "maximizers")$r, c(1, 2))
  expect_equal(unname(a["r"]), 1, tolerance = 0)
  expect_equal(unname(mlnhyper(0, m = 7, N = 20, r = NULL)["r"]), 0, tolerance = 0)
  expect_error(mlnhyper(c(0, 1), m = 7, N = 20, r = NULL), "positive probability")
})

test_that("fully free nhyper can estimate the population", {
  expect_true(is.finite(as.numeric(logLik(mlnhyper(c(1, 2), N = NULL, r = NULL, m = NULL)))))
})

test_that("three finite nhyper grids match whole-grid enumeration", {
  # Independent closed form for the total number of draws x until the r-th
  # of m white balls among N: P(X = x) = C(x-1, r-1) C(N-x, m-r) / C(N, m)
  # on r <= x <= N - m + r. It agrees with extraDistr::dnhyper to 2e-14;
  # extraDistr is not a dependency.
  ref <- function(x,m,N,r) {
    if (r==0) return(if(all(x==0)) 0 else -Inf)
    if (any(x < r | x > N - m + r)) return(-Inf)
    sum(lchoose(x-1, r-1) + lchoose(N-x, m-r) - lchoose(N, m))
  }
  samples <- c(list(0,rep(0,100),4,rep(3,80),c(1,7),c(6,7,7)),
    lapply(1:20,function(i) rep((1:7)[(i%%4+1):7],(i%%5)+1)))
  check <- function(x,g,args,fixed) {
    g <- g[order(g$m,g$N,g$r),,drop=FALSE]
    ll <- apply(g,1,function(z) ref(x,z[1],z[2],z[3]))
    best <- max(ll)
    z <- g[which(is.finite(ll)&abs(ll-best)<=64*.Machine$double.eps*abs(best))[1],]
    f <- do.call(mlnhyper,c(list(x=x),args))
    expect_equal(as.numeric(f),as.numeric(z))
    expect_equal(as.numeric(logLik(f)),best,tolerance=1e-10)
    expect_identical(attr(f,"fixed"),fixed)
  }
  for (x in samples) {
    N <- 12
    g <- expand.grid(m=0:N,N=N,r=0:N)
    g <- g[g$r<=g$m & (g$r==0 | (g$r<=min(x)&g$m<=N-max(x)+g$r)),]
    check(x,g,list(N=N,r=NULL),"N")
    m <- 8
    rs <- if(max(x)==0) 0 else 1:min(m,min(x))
    g <- do.call(rbind,lapply(rs,function(r) {
      lo <- m+max(x)-r
      hi <- if(r==0) m else max(lo,floor(m*max(x)/r))
      data.frame(m=m,N=lo:hi,r=r)
    }))
    check(x,g,list(m=m,N=NULL,r=NULL),"m")
    r <- if(max(x)==0) 0 else min(2,min(x))
    lo <- m+max(x)-r
    hi <- if(r==0) m else max(lo,floor(m*max(x)/r))
    check(x,data.frame(m=m,N=lo:hi,r=r),list(m=m,N=NULL,r=r),c("m","r"))
  }
  expect_error(mlnhyper(3,m=8,N=NA_real_,r=2),"not NA")
  expect_error(mlnhyper(c(0,1),m=8,N=NULL,r=NULL),"positive probability")
  expect_error(mlnhyper(1,m=8,N=NULL,r=2),"positive probability")
  expect_error(mlnhyper(13,N=12,r=NULL),"positive probability")
  expect_identical(attr(mlnhyper(c(1,2),N=1e7,r=NULL), "certified"), FALSE)
  expect_identical(attr(mlnhyper(c(1,100),m=1e7,N=NULL,r=1), "certified"), FALSE)
})

test_that("joint population fits agree with a finite reference grid", {
  x <- c(3,3,3,4,4,4)
  ll <- function(N,r) max(vapply(r:(N-4+r), function(m)
    sum(dnhyper(x,m,N,r,log=TRUE)), 0.0))
  for (rr in list(2,NULL)) {
    f <- mlnhyper(x,r=rr,N=NULL,m=NULL)
    best <- max(vapply(4:300,function(N) max(vapply(if(is.null(rr)) 1:3 else rr,
      function(r) ll(N,r),0.0)),0.0))
    expect_equal(as.numeric(logLik(f)),best,tolerance=1e-9)
  }
  expect_equal(as.numeric(logLik(mlnhyper(c(2,2),r=2,N=NULL,m=NULL))),0)
  expect_identical(attr(mlnhyper(c(1,100001),r=1,N=NULL,m=NULL), "certified"), FALSE)
})

test_that("seeded joint nhyper fits match population grids", {
  set.seed(12102)
  for (i in 1:3) {
    x <- rnhyper(100,7,14,3)
    for (rr in list(3,NULL)) {
      f <- mlnhyper(x,r=rr,N=NULL,m=NULL)
      best <- max(vapply(max(x):120,function(N)
        max(vapply(if(is.null(rr)) 1:min(x) else rr,function(r)
          max(vapply(r:(N-max(x)+r),function(m)
            sum(dnhyper(x,m,N,r,log=TRUE)),0.0)),0.0)),0.0))
      expect_equal(as.numeric(logLik(f)),best,tolerance=1e-8)
    }
  }
  # Every urn visited loses to the growing-urn limit.
  expect_error(mlnhyper(c(1,1,1,1,1,30),r=1,N=NULL,m=NULL), "growing-urn limit")
})

test_that("nhyper finds the attained constant law at the representation boundary", {
  f <- mlnhyper(c(2,2),m=2^53-1,N=NULL,r=NULL)
  expect_equal(unname(f[c("m","N","r")]),c(2^53-1,2^53-1,2),tolerance=0)
  expect_equal(as.numeric(logLik(f)),0)
})

test_that("negative-hypergeometric large-count grid likelihoods use stable masses", {
  x <- c(1000000,1000001,1000003,1000008,1000011)
  a <- mlnhyper(x,m=20,N=NULL,r=NULL)
  b <- mlnhyper(x,m=20,N=NULL,r=3)
  expect_equal(attr(a,"logLik"),sum(dml(x,a,log=TRUE)),tolerance=1e-12)
  expect_equal(attr(b,"logLik"),sum(dml(x,b,log=TRUE)),tolerance=1e-12)
})


test_that("nhyper core decides the data outcome", {
  expect_error(mlnhyper(c(0,0),r=1,N=10), class="univariateML_invalid")
})

test_that("nhyper iterlim controls the held-composition population bisection", {
  x <- c(1000000, 1000001, 1000003, 1000008, 1000011)
  expect_error(mlnhyper(x, m = 20, N = NULL, r = 3, iterlim = 1),
               "integer likelihood search did not converge")
  f <- mlnhyper(x, m = 20, N = NULL, r = 3, iterlim = 100)
  expect_equal(unname(f["N"]), 6666697, tolerance = 0)
})

test_that("constant nhyper samples describe the point-mass maximizing set", {
  expect_no_warning(fit <- mlnhyper(c(2, 2), r = NULL, N = NULL, m = NULL))
  expect_false(attr(fit, "unique"))
  witnesses <- attr(fit, "maximizers")
  expect_gte(nrow(witnesses), 2L)
  expect_equal(as.numeric(witnesses[1, names(fit)]), as.numeric(fit))
  expect_true(all(witnesses$m == witnesses$N & witnesses$r == 2 &
                    witnesses$N >= 2 & witnesses$N <= 2^53 - 1))
  expect_match(attr(fit, "outcome_message"), "Maximum is not unique")
})

test_that("nhyper reports the all-zero maximum set for every hold pattern", {
  cap <- 2^53 - 1
  cases <- list(
    list(NULL, NULL, NULL, c(0, 0, 0), TRUE),
    list(NULL, NULL, 0, c(0, 0, 0), TRUE),
    list(2, NULL, NULL, c(2, 2, 0), TRUE),
    list(2, NULL, 0, c(2, 2, 0), TRUE),
    list(NULL, 5, NULL, c(0, 5, 0), TRUE),
    list(NULL, 5, 0, c(0, 5, 0), TRUE),
    list(2, 5, NULL, c(2, 5, 0), FALSE),
    list(2, 5, 0, c(2, 5, 0), FALSE),
    list(NULL, 0, NULL, c(0, 0, 0), FALSE),
    list(NULL, 0, 0, c(0, 0, 0), FALSE),
    list(cap, NULL, NULL, c(cap, cap, 0), FALSE),
    list(cap, NULL, 0, c(cap, cap, 0), FALSE)
  )
  for (case in cases) {
    expect_no_warning(fit <- mlnhyper(c(0, 0), m = case[[1]], N = case[[2]], r = case[[3]]))
    expect_s3_class(fit, "univariateML")
    expect_true(attr(fit, "certified"))
    expect_identical(attr(fit, "unique"), !case[[5]])
    expect_equal(as.numeric(fit), case[[4]], tolerance = 0)
    expect_equal(attr(fit, "logLik"), 0)
    rows <- attr(fit, "maximizers")
    message <- attr(fit, "outcome_message")
    if (!case[[5]]) {
      expect_null(rows)
      expect_null(message)
    } else {
      expect_match(message, "Maximum is not unique", fixed = TRUE)
      expect_gte(nrow(rows), 2L)
      expect_equal(as.numeric(rows[1, names(fit)]), case[[4]], tolerance = 0)
      expect_true(all(rows$r == 0 & rows$m >= 0 & rows$m <= rows$N & rows$N <= cap))
      for (i in seq_len(3L))
        if (!is.null(case[[i]])) expect_true(all(rows[[names(fit)[i]]] == case[[i]]))
      expect_equal(dnhyper(rep(0, nrow(rows)), m = rows$m, N = rows$N, r = rows$r),
                   rep(1, nrow(rows)))
    }
  }
})

test_that("negative hypergeometric adjacent populations are an exact tie", {
  f <- mlnhyper(rep(2, 4), m = 2, N = NULL, r = 1)
  expect_true(attr(f, "certified"))
  expect_false(attr(f, "unique"))
  rows <- attr(f, "maximizers")
  expect_equal(rows$N, c(3, 4))
  expect_equal(rows$m, c(2, 2))
  expect_equal(rows$r, c(1, 1))
  expect_equal(attr(f, "logLik"), -4 * log(3))
  expect_match(attr(f, "outcome_message"), "N = 3.*or.*N = 4")
})

test_that("maximizer sets serialize the integer count cap exactly", {
  z <- mlnhyper(c(0, 0), r = NULL, m = NULL, N = NULL)
  set <- attr(z, "maximizer_set")
  expect_identical(set$version, 1L)
  expect_identical(set$coordinates, c("m", "N", "r"))
  expect_identical(set$pieces[[1]]$axes[[2]]$upper, 2^53 - 1)
  expect_identical(set$pieces[[1]]$order[[1]], c(0L, 1L))
  expect_identical(attr(unserialize(serialize(z, NULL)), "maximizer_set"), set)
})

test_that("an exhausted adjacent-tie proof retains the fit and comparison candidates", {
  f <- mlnhyper(rep(c(1, 7), 50), N = 9, r = 1, iterlim = 1)
  expect_identical(attr(f, "unique"), NA)
  expect_false(attr(f, "certified"))
  expect_null(attr(f, "maximizer_set"))
  expect_equal(attr(f, "candidates")$m, c(1, 2))
  expect_equal(unname(coef(f)[["m"]]), 1)
  expect_error(vcov(f), "Uniqueness is undetermined", class = "univariateML_unsupported")
})
