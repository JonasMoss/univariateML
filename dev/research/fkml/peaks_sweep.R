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
    fit <- mlfkml_certified(samples[[family]], nodes = 150000L, shape_only=FALSE)
    cat(n, family, fit$certified, fit$exclusion$nodes, fit$peaks$depth,
        fit$coefficients, fit$logLik, diff(fit$logLik_supremum), "\n")
    stopifnot(fit$certified, isTRUE(fit$peaks$excluded), fit$exclusion$nodes <= 150000)
    print(fit$peaks$profile)
    stopifnot(identical(fit$peaks$concave_fallbacks, 0))
    input <- tempfile()
    writeBin(as.double(c(fit$coefficients, fit$bounds, fit$logLik_supremum,
                         samples[[family]])), input)
    stopifnot(system2("python3", c("-B", "dev/research/fkml/local_check.py",
                                 shQuote(input))) == 0)
    unlink(input)
  }
}
