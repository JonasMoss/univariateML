# Optional replay of the selected ordinary samples in local_fit.md.
source("dev/research/fkml/fkml.R")
for (n in c(30, 50, 100, 250, 500)) {
  set.seed(114)
  samples <- list(normal=rnorm(n), half=rfkml(n, a=.5, b=.5), logistic=rlogis(n))
  for (family in names(samples)) {
    fit <- suppressWarnings(mlfkml_certified(samples[[family]]))
    cat(n, family, "local", !is.null(fit$local), "boundary excluded",
        isTRUE(fit$boundary$excluded), "globally certified", fit$certified,
        "concave fallbacks", fit$peaks$concave_fallbacks, "\n")
    stopifnot(identical(fit$peaks$concave_fallbacks, 0))
    if (family != "normal" || n >= 50) stopifnot(fit$certified)
    if (fit$certified) {
      stopifnot(fit$status=="certified", fit$peaks$excluded, fit$exclusion$stage=="unique")
    } else {
      stopifnot(fit$status=="uncertified", fit$exclusion$stage=="budget")
    }
    if (family=="half" && n<=100) {
      stopifnot(!is.null(fit$local), !fit$boundary$excluded, any(fit$coefficients[3:4]==1))
    } else {
      stopifnot(!is.null(fit$local), isTRUE(fit$boundary$excluded),
                fit$logLik_supremum[1]<=fit$logLik_supremum[2])
    }
  }
}
