# Reproduce the three ordinary contact fits from local_sweep.R.
source("dev/research/fkml/fkml.R")
sizes <- as.integer(commandArgs(TRUE))
if (!length(sizes)) sizes <- c(30L, 50L, 100L)
for (n in sizes) {
  set.seed(114)
  invisible(rnorm(n))
  x <- rfkml(n, a=.5, b=.5)
  fit <- mlfkml_certified(x, nodes=100000L, shape_only=FALSE)
  cat(n, fit$status, fit$exclusion$nodes, fit$peaks$depth, fit$contact, "\n")
  print(fit$peaks$profile)
  stopifnot(identical(fit$peaks$concave_fallbacks, 0), fit$peaks$profile["contracted"]>0)
  print(fit$bounds, digits=14)
  print(fit$logLik_supremum, digits=16)
  stopifnot(fit$certified, fit$exclusion$stage=="unique", fit$peaks$excluded,
            !fit$boundary$excluded, fit$exclusion$nodes<=100000,
            fit$contact==if (n==50) "maximum" else "minimum",
            all(fit$bounds[,1]<=fit$coefficients & fit$coefficients<=fit$bounds[,2]),
            diff(fit$logLik_supremum)<1e-9,
            fit$logLik_supremum[1]<=fit$logLik, fit$logLik<=fit$logLik_supremum[2])
  p <- fit$coefficients
  ll <- sum(dfkml(x,p[1],p[2],p[3],p[4],log=TRUE))
  stopifnot(is.finite(ll), abs(ll-fit$logLik)<1e-9)
  input <- tempfile()
  writeBin(as.double(c(p, fit$bounds, fit$logLik_supremum, x)), input)
  stopifnot(system2("python3", c("-B", "dev/research/fkml/contact_check.py",
                               shQuote(input)))==0)
  unlink(input)
}
