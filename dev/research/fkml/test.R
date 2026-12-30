source("dev/research/fkml/fkml.R")
p <- c(.001, .25, .5, .75, .999)
for (a in c(-1, 0, .14, .5, 1)) for (b in c(-1, 0, .14, .5, 1)) {
  z <- fkml_coordinates(0, 2, a, b)
  y <- qfkml(p, z[1], z[2], a, b)
  stopifnot(abs(y[3]) < 1e-14, abs(y[4]-y[2]-2) < 1e-13,
            max(abs(pfkml(y, z[1], z[2], a, b)-p)) < 1e-11,
            all(dfkml(y, z[1], z[2], a, b)>0))
}
stopifnot(is.na(dfkml(NA_real_)), pfkml(-1000, log.p=TRUE)==-1000,
          isTRUE(all.equal(qfkml(log(p), lower.tail=FALSE, log.p=TRUE), -qlogis(p))))
set.seed(114)
x <- rfkml(15, a=-.5, b=.5)
set.seed(114)
stopifnot(identical(x, qfkml(runif(15), a=-.5, b=.5)))
f <- suppressWarnings(mlfkml(x))
stopifnot(f$status=="uncertified", !f$certified,
          abs(sum(do.call(dfkml, c(list(x=x, log=TRUE), as.list(f$coefficients))))-f$logLik)<1e-10,
          mlfkml(c(1,1,2))$status=="unbounded",
          mlfkml(c(0,0,1,3))$status=="unresolved",
          mlfkml(c(0,1))$certified,
          mlfkml(1:3, iterlim=1)$status=="budget",
          mlfkml(1:3)$status=="exact_uniform",
          mlfkml(c(0,1e-14,1-1e-14,1))$certified)
cat("R checks passed\n")
plateau <- mlfkml(c(-1,0,1), sigma=2)
stopifnot(plateau$status=="uniform_interval", identical(plateau$mu_interval,c(-1,1)),
          mlfkml(c(-1,1), sigma=.5,a=1,b=1)$status=="infeasible")
params <- list(mu=0, sigma=1, a=0, b=0)
for (mask in 0:14) {
  fixed <- params[as.logical(intToBits(mask)[1:4])]
  result <- suppressWarnings(do.call(mlfkml, c(list(x=seq(-2,2,length.out=9)), fixed)))
  stopifnot(result$status %in% c("uncertified","certified","exact_uniform","uniform_interval"),
            all(result$coefficients[names(fixed)]==unlist(fixed)))
}
cat("All 15 hold patterns passed\n")
if (.Machine$longdouble.digits >= 64) {
  corner <- mlfkml(c((0:11)*2^-21, 1, 2^40+(0:11)), tol=1e-10)
  stopifnot(corner$status=="certified", corner$certified,
            all(corner$coefficients[c("a","b")]==c(1,-1)))
}

stopifnot(mlfkml_certified(1:3)$certified,
          mlfkml_certified(c(1,1,2))$status=="unbounded",
          !suppressWarnings(mlfkml_certified(x))$certified)
set.seed(114)
stopifnot(mlfkml_certified(rnorm(1200), iterlim=1)$exclusion$stage=="rank")
u <- (1:18000)/18001
y <- 3-2*(1+u-2*sqrt(1-u))
fit <- mlfkml_certified(y, tol=1e-10)
cat("Reflected contact", fit$exclusion$nodes, "nodes\n")
stopifnot(fit$certified, fit$exclusion$stage=="unique",
          fit$coefficients["b"]==1, is.finite(fit$logLik),
          all(fit$bounds[,1]<=fit$coefficients & fit$coefficients<=fit$bounds[,2]))
stopifnot(fit$logLik_supremum[1]<=fit$logLik, fit$logLik<=fit$logLik_supremum[2])
tied <- mlfkml_certified(c(0,0,1,3))
stopifnot(tied$status=="unresolved", tied$logLik_supremum[1]<=-4*log(3),
          tied$logLik_supremum[2]>=-2*log(3))

# Keep the local proof distinct from global uniqueness. A tiny node
# budget should disable edge exclusion without losing the score enclosure.
set.seed(114)
small <- rnorm(100)
localfit <- suppressWarnings(mlfkml_certified(small, shape_only=FALSE, nodes=30000))
stopifnot(!localfit$certified, localfit$status=="uncertified",
          isTRUE(localfit$boundary$excluded), localfit$boundary$nodes<=30000,
          all(localfit$local$bounds[,1]<=localfit$coefficients),
          all(localfit$local$bounds[,2]>=localfit$coefficients),
          localfit$local$logLik_bounds[1]<=localfit$logLik,
          localfit$logLik<=localfit$local$logLik_bounds[2],
          localfit$logLik_supremum[1]>=localfit$local$logLik_bounds[1])
limited <- suppressWarnings(mlfkml_certified(small, shape_only=FALSE, nodes=1))
stopifnot(!limited$certified, !limited$boundary$excluded, limited$boundary$nodes==1,
          identical(limited$local, localfit$local))
stopifnot(is.null(.fkml_local(small, c(0,1,1,0), 1e-10, 1)),
          is.null(.fkml_local(small, localfit$coefficients, 1e-18, 1)))
cat("Interior maximum and boundary checks passed\n")

# The same sample keeps its local proof on a short budget and upgrades
# only after every possible competitor has been covered.
set.seed(114)
invisible(rnorm(30))
invisible(rfkml(30, a=.5, b=.5))
small <- rlogis(30)
partial <- suppressWarnings(mlfkml_certified(small, shape_only=FALSE, nodes=35000))
stopifnot(!partial$certified, partial$boundary$excluded, !partial$peaks$excluded,
          partial$exclusion$stage=="budget", partial$exclusion$nodes==35000)
# Even a narrow likelihood gap must not promote coefficient bounds.
winner <- mlfkml_certified(small, shape_only=FALSE)
stopifnot(winner$certified, all(winner$peaks$profile > 0),
          sum(winner$peaks$profile[-1]) <= winner$peaks$profile[1])
short <- winner$exclusion$nodes - 1
near <- suppressWarnings(mlfkml_certified(small, shape_only=FALSE, nodes=short))
stopifnot(!near$certified, !near$peaks$excluded, is.null(near$bounds),
          near$exclusion$stage=="budget", near$exclusion$nodes==short,
          near$logLik_supremum[2] < partial$logLik_supremum[2],
          diff(near$logLik_supremum) < 1e-5)
stopifnot(winner$certified, winner$status=="certified", winner$peaks$excluded,
          winner$exclusion$stage=="unique", winner$exclusion$nodes<=100000,
          near$logLik_supremum[2]>=winner$logLik_supremum[2],
          identical(winner$bounds, partial$local$bounds),
          winner$logLik_supremum[1]<=winner$logLik,
          winner$logLik_supremum[2]>=winner$logLik,
          diff(winner$logLik_supremum)<1e-9)
print(winner, digits=14)

# A contact certificate must cover interior competitors too.
set.seed(114)
invisible(rnorm(30))
half <- rfkml(30, a=.5, b=.5)
partial <- suppressWarnings(mlfkml_certified(-half, nodes=1))
stopifnot(partial$peaks$shape_only, length(partial$logLik_supremum)==2,
          !partial$certified, partial$contact=="maximum",
          !partial$peaks$excluded, partial$exclusion$stage=="budget",
          partial$exclusion$nodes==1)
contact <- mlfkml_certified(half, nodes=100000)
stopifnot(contact$certified, contact$peaks$shape_only, contact$contact=="minimum",
          contact$peaks$excluded, !contact$boundary$excluded,
          contact$coefficients[3]==1, diff(contact$logLik_supremum)<1e-9)
# Independently solved contact score equations at 50 decimal digits.
ref <- c(-.35370974271017295, 1.07962930867219222, 1, .529419834142642816)
stopifnot(all(contact$bounds[,1]<=ref & ref<=contact$bounds[,2]),
          contact$logLik_supremum[1]<=-31.6408791436270671,
          contact$logLik_supremum[2]>=-31.6408791436270671)
# A near-uniform contact previously failed before any global comparisons.
set.seed(81090)
mixture <- rnorm(80, sample(c(-2,2), 80, TRUE))
narrow <- mlfkml_certified(mixture)
stopifnot(narrow$certified, narrow$contact=="minimum", narrow$peaks$excluded,
          narrow$exclusion$nodes<=100000, narrow$coefficients["a"]==1,
          all(narrow$bounds[,1]<=narrow$coefficients & narrow$coefficients<=narrow$bounds[,2]))
mirror <- suppressWarnings(mlfkml_certified(-mixture, nodes=1L))
stopifnot(!mirror$certified, mirror$contact=="maximum", !is.null(mirror$local),
          is.null(mirror$bounds), mirror$exclusion$stage=="budget")
cat("Global contact checks passed\n")

# The support endpoints must stay separate during grouping. This sample
# used to reach depth 31 in the shape-only search.
set.seed(81055)
edge <- rfkml(80, a=1, b=.4)
auto <- mlfkml_certified(edge)
hybrid <- mlfkml_certified(edge, shape_only=FALSE)
stopifnot(auto$certified, auto$peaks$shape_only, auto$boundary$nodes==0,
          auto$peaks$tails["splits"]==0, auto$contact=="minimum",
          hybrid$certified, !hybrid$peaks$shape_only,
          identical(auto$bounds, hybrid$bounds),
          identical(auto$logLik_supremum, hybrid$logLik_supremum))
set.seed(81046)
tail_sample <- rfkml(30, a=-.15, b=-.15)
auto <- mlfkml_certified(tail_sample)
stopifnot(auto$certified, auto$peaks$shape_only, auto$peaks$excluded,
          auto$boundary$excluded, auto$boundary$nodes==0)
stepped <- suppressWarnings(mlfkml_certified(edge, nodes=1L, sweep_limit=1L))
stopifnot(!stepped$peaks$shape_only, !stepped$certified,
          inherits(try(mlfkml_certified(edge, sweep_limit=1L, shape_only=TRUE),
                       silent=TRUE), "try-error"))
cat("Automatic FKML search checks passed\n")

# The near-uniform sample that previously required a retry now
# completes using only shape splits.
set.seed(81109)
direct <- mlfkml_certified(runif(30), shape_only=TRUE)
stopifnot(direct$certified, direct$peaks$shape_only, direct$peaks$tails["splits"]==0)

# A negative opposite shape still exercises the shared retry budget.
set.seed(81004)
u <- rfkml(12, a=.15, b=.8)
strict <- suppressWarnings(mlfkml_certified(u, shape_only=TRUE))
rescued <- mlfkml_certified(u)
one_short <- suppressWarnings(mlfkml_certified(u, nodes=rescued$exclusion$nodes-1L))
stopifnot(!strict$certified, strict$peaks$shape_only, strict$peaks$tails["splits"]==0,
          rescued$certified, !rescued$peaks$shape_only,
          rescued$exclusion$shape_attempt$nodes==strict$exclusion$nodes,
          rescued$exclusion$nodes==strict$exclusion$nodes+rescued$peaks$nodes,
          !one_short$certified, is.null(one_short$bounds),
          one_short$exclusion$stage=="budget",
          one_short$exclusion$nodes==rescued$exclusion$nodes-1L,
          one_short$logLik_supremum[2]>=rescued$logLik_supremum[2])
cat("Shared search budget checks passed\n")

# Double contact. The exact span uniform and its feasible rounded
# representative must both be enclosed even on an asymmetric sample.
for (seed in c(81001,81036,81099,81119)) {
  set.seed(seed)
  u <- switch(as.character(seed), "81001"=rnorm(12),
              "81036"=rfkml(12,a=-.15,b=-.15), "81099"=runif(12), runif(80))
  fit <- mlfkml_certified(u)
  span <- diff(range(u))
  exact <- c(mean(range(u)), span/2, 1, 1)
  stopifnot(fit$certified, fit$contact=="both", !fit$boundary$excluded,
            fit$peaks$shape_only, fit$peaks$excluded, fit$peaks$tails["splits"]==0,
            all(fit$bounds[,1]<=exact & exact<=fit$bounds[,2]),
            all(fit$bounds[,1]<=fit$coefficients & fit$coefficients<=fit$bounds[,2]),
            fit$logLik_supremum[1]<=-length(u)*log(span),
            fit$logLik_supremum[2]>=-length(u)*log(span),
            abs(sum(dfkml(u,fit$coefficients[1],fit$coefficients[2],1,1,log=TRUE))-fit$logLik)<1e-10)
}
short <- suppressWarnings(mlfkml_certified(u, nodes=fit$exclusion$nodes-1))
stopifnot(!short$certified, short$contact=="both", !is.null(short$local),
          short$exclusion$stage=="budget", is.null(short$bounds))
# A uniform local maximum alone says nothing about global optimality.
set.seed(114)
v <- rnorm(30)
wrong <- .fkml_local(v,c(0,1,1,1),1e-10,2000L,shape_only=TRUE)
stopifnot(!is.null(wrong), !wrong$unique,
          sum(dnorm(v,log=TRUE)) > wrong$logLik_bounds[2])
cat("Double contact checks passed\n")

# The rate-only corner has both a support contact and a lower shape
# constraint. Reflection exchanges their roles. Check the last node.
set.seed(81068)
x <- rfkml(12, a=-.7, b=.1)
corner <- mlfkml_certified(x)
reflected <- mlfkml_certified(-x)
short <- suppressWarnings(mlfkml_certified(x, nodes=corner$exclusion$nodes-1L))
stopifnot(corner$certified, corner$lower_shape=="a", corner$contact=="maximum",
          all(corner$bounds["a",]==-1), all(corner$bounds["b",]==1),
          !corner$boundary$excluded, !corner$peaks$shape_only,
          reflected$certified, reflected$lower_shape=="b", reflected$contact=="minimum",
          identical(corner$logLik_supremum, reflected$logLik_supremum),
          all(corner$bounds["mu",]==-rev(reflected$bounds["mu",])),
          !short$certified, !is.null(short$local), is.null(short$bounds),
          short$exclusion$stage=="budget", !short$peaks$excluded)
# Smooth constrained roots also keep their local proof on interruption.
set.seed(81028)
x <- rfkml(80, a=-.7, b=.1)
for (v in list(x,-x)) {
  part <- suppressWarnings(mlfkml_certified(v,nodes=1L,shape_only=TRUE))
  stopifnot(!part$certified, part$peaks$shape_only, !part$boundary$excluded,
            part$exclusion$stage=="budget", is.null(part$contact),
            part$lower_shape==if (v[1]==x[1]) "a" else "b",
            all(part$local$bounds[part$lower_shape,]==-1))
}
cat("Lower shape face checks passed\n")
