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
localfit <- suppressWarnings(mlfkml_certified(small))
stopifnot(!localfit$certified, localfit$status=="uncertified",
          isTRUE(localfit$boundary$excluded), localfit$boundary$nodes<=1e5,
          all(localfit$local$bounds[,1]<=localfit$coefficients),
          all(localfit$local$bounds[,2]>=localfit$coefficients),
          localfit$local$logLik_bounds[1]<=localfit$logLik,
          localfit$logLik<=localfit$local$logLik_bounds[2],
          localfit$logLik_supremum[1]>=localfit$local$logLik_bounds[1])
limited <- suppressWarnings(mlfkml_certified(small, nodes=1))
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
partial <- suppressWarnings(mlfkml_certified(small, nodes=100000))
stopifnot(!partial$certified, partial$boundary$excluded, !partial$peaks$excluded,
          partial$exclusion$stage=="budget", partial$exclusion$nodes==100000)
# Even a narrow likelihood gap must not promote coefficient bounds.
winner <- mlfkml_certified(small, nodes=200000)
stopifnot(winner$certified, all(winner$peaks$profile > 0),
          sum(winner$peaks$profile[-1]) <= winner$peaks$profile[1])
short <- winner$exclusion$nodes - 1
near <- suppressWarnings(mlfkml_certified(small, nodes=short))
stopifnot(!near$certified, !near$peaks$excluded, is.null(near$bounds),
          near$exclusion$stage=="budget", near$exclusion$nodes==short,
          near$logLik_supremum[2] < partial$logLik_supremum[2],
          diff(near$logLik_supremum) < 1e-5)
stopifnot(winner$certified, winner$status=="certified", winner$peaks$excluded,
          winner$exclusion$stage=="unique", winner$exclusion$nodes<=200000,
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
stopifnot(!partial$certified, partial$contact=="maximum",
          !partial$peaks$excluded, partial$exclusion$stage=="budget",
          partial$exclusion$nodes==1)
contact <- mlfkml_certified(half, nodes=100000)
stopifnot(contact$certified, contact$contact=="minimum",
          contact$peaks$excluded, !contact$boundary$excluded,
          contact$coefficients[3]==1, diff(contact$logLik_supremum)<1e-9)
# Independently solved contact score equations at 50 decimal digits.
ref <- c(-.35370974271017295, 1.07962930867219222, 1, .529419834142642816)
stopifnot(all(contact$bounds[,1]<=ref & ref<=contact$bounds[,2]),
          contact$logLik_supremum[1]<=-31.6408791436270671,
          contact$logLik_supremum[2]>=-31.6408791436270671)
cat("Global contact checks passed\n")
