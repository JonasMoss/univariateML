# Run from the repository root with the baseline and current worker paths.
# Both workers must use the 32-double protocol. See peaks.md.
source("dev/research/fkml/fkml.R")
workers <- normalizePath(commandArgs(TRUE), mustWork=TRUE)
stopifnot(length(workers)==2)
set.seed(114)
samples <- list(normal=rnorm(30), contact=rfkml(30,a=.5,b=.5), logistic=rlogis(30))
set.seed(114)
samples$heavy <- rfkml(30,a=-.125,b=-.125)
for (family in names(samples)) {
  x <- samples[[family]]
  baseline <- NULL
  order <- c(1,2,2,1,1,2)
  elapsed <- numeric(length(order))
  for (i in seq_along(order)) {
    environment(.fkml_local)$worker <- workers[order[i]]
    elapsed[i] <- system.time(fit <- mlfkml_certified(x,nodes=200000L, shape_only=FALSE))["elapsed"]
    if (is.null(baseline)) baseline <- fit
    stopifnot(fit$certified, identical(fit$bounds,baseline$bounds),
              identical(fit$logLik_supremum,baseline$logLik_supremum))
  }
  cat(family, "median seconds", tapply(elapsed, order, median),
      "nodes", baseline$exclusion$nodes, fit$exclusion$nodes,
      "splits", baseline$peaks$tails["splits"], fit$peaks$tails["splits"], "\n")
}
