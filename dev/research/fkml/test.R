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
          mlfkml(1:3, iterlim=1)$status=="budget")
cat("R checks passed\n")
