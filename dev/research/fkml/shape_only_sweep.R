# Paired certificate replay from the repository root. Optional arguments
# select sample sizes or "tails". See affine_profile.md.
source("dev/research/fkml/fkml.R")
cases <- commandArgs(TRUE)
if (!length(cases)) cases <- c("30","50","100","250","500","tails")
# Compile the worker outside the timed calls.
set.seed(114)
invisible(suppressWarnings(mlfkml_certified(rnorm(30), shape_only=TRUE, nodes=1L)))
cat("family n status checks depth sweeps pruned splits seconds hybrid_checks hybrid_seconds\n")
compare <- function(family,x) {
  t <- system.time(fit <- mlfkml_certified(x, shape_only=TRUE))["elapsed"]
  stopifnot(fit$certified, fit$exclusion$stage=="unique", fit$peaks$shape_only,
            fit$peaks$excluded, fit$boundary$nodes==0,
            fit$peaks$concave_fallbacks==0, fit$peaks$tails["splits"]==0,
            fit$peaks$sweep["pruned"]>0, fit$peaks$sweep["attempts"]>=fit$peaks$sweep["pruned"],
            fit$exclusion$nodes==fit$peaks$nodes, fit$exclusion$nodes<=100000)
  hybrid <- system.time(baseline <- mlfkml_certified(x, nodes=225000L, shape_only=FALSE))["elapsed"]
  cat(family,length(x),fit$status,fit$exclusion$nodes,fit$peaks$depth,
      fit$peaks$sweep,fit$peaks$tails["splits"],t,baseline$exclusion$nodes,hybrid,"\n")
  stopifnot(baseline$certified, identical(fit$bounds,baseline$bounds),
            identical(fit$logLik_supremum,baseline$logLik_supremum))
  if (family=="normal" && length(x)==30) {
    short <- suppressWarnings(mlfkml_certified(x, shape_only=TRUE,nodes=fit$exclusion$nodes-1))
    stopifnot(!short$certified, !short$boundary$excluded, !short$peaks$excluded,
              is.null(short$bounds), short$exclusion$stage=="budget",
              short$logLik_supremum[2]>=fit$logLik_supremum[2])
  }
}
for (case in cases) {
  if (case=="tails") {
    for (spec in list(c(30,-.125,-.125), c(50,-.125,.2), c(100,-.125,-.125),
                      c(30,-.25,.2), c(30,-.375,.2))) {
      set.seed(114)
      compare(paste0("tail",spec[2]),rfkml(spec[1],a=spec[2],b=spec[3]))
    }
  } else {
    n <- as.integer(case)
    set.seed(114)
    samples <- list(normal=rnorm(n), half=rfkml(n,a=.5,b=.5), logistic=rlogis(n))
    for (name in names(samples)) compare(name,samples[[name]])
  }
}
