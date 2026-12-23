# Run from the repository root. Optional arguments select sample sizes.
source("dev/research/fkml/fkml.R")
sizes <- as.integer(commandArgs(TRUE))
if (!length(sizes)) sizes <- c(30L, 50L, 100L)
for (n in sizes) {
  set.seed(114)
  normal <- rnorm(n)
  invisible(rfkml(n, a = .5, b = .5))  # Match local_sweep.R
  samples <- list(normal = normal, logistic = rlogis(n))
  for (family in names(samples)) {
    fit <- mlfkml_certified(samples[[family]], nodes = 2000000L)
    cat(n, family, fit$certified, fit$exclusion$nodes, fit$peaks$depth,
        fit$coefficients, fit$logLik, diff(fit$logLik_supremum), "\n")
    stopifnot(fit$certified, isTRUE(fit$peaks$excluded))
  }
}
