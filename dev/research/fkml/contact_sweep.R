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

# Opposite shape below zero. Exercise the automatic shared budget and
# independently check both face scores, including reflected contacts.
for (seed in c(81004L,81008L,81017L,81037L,81067L)) {
  set.seed(seed)
  x <- switch(as.character(seed),
              "81004"=rfkml(12,a=.15,b=.8),
              "81008"=rfkml(12,a=-.7,b=.1),
              "81017"=rfkml(30,a=.25,b=-.35),
              rfkml(12,a=.25,b=-.35))
  fit <- mlfkml_certified(x)
  stopifnot(fit$certified, fit$exclusion$nodes<=100000,
            fit$contact==if (seed<81017) "maximum" else "minimum",
            min(fit$coefficients[3:4])<0)
  input <- tempfile()
  writeBin(as.double(c(fit$coefficients,fit$bounds,fit$logLik_supremum,x)),input)
  stopifnot(system2("python3",c("-B","dev/research/fkml/contact_check.py",
                              shQuote(input)))==0)
  unlink(input)
}
