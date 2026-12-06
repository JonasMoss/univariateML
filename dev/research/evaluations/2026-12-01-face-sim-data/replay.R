# Example: Rscript replay.R normal 1600 0 716007
library(univariateML, lib.loc = "build/face-lib")
args <- commandArgs(TRUE)
group <- args[1]
n <- as.integer(args[2])
truth <- as.numeric(args[3])
seed <- as.integer(args[4])
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(seed)
if (group == "counts") {
  x <- rpois(n, truth)
  print(c(S = sum(x), T = sum(x * (x - 1)), difference = n * sum(x * (x - 1)) - sum(x)^2))
  print(tryCatch(mlnbinom(x), error = identity))
  quit()
}
x <- rnorm(n)
null <- mlnorm(x)
center <- null[["mean"]]
scale <- null[["sd"]]
z <- (x - center) / scale
cat("Normal profile derivative:", sum(z^4 - 3) / 4, "\n")
# Relative likelihood evaluated using the ordinary t density from base R.
gain <- function(p) {
  a <- p[1]
  s <- exp(p[2])
  dt_value <- dt((z - a) / s, df = 1 / p[3], log = TRUE)
  sum(dt_value - log(s) - dnorm(z, log = TRUE))
}
for (name in c("mllst", "mlstd")) {
  fit <- tryCatch(getExportedValue("univariateML", name)(x), error = identity)
  print(fit)
}
for (upper in c(1, 0.5)) {
  fits <- lapply(c(.0001, .001, .01, .1, .4), function(tau)
    optim(c(0, -tau, tau), gain, method = "L-BFGS-B",
          lower = c(-2, -3, 1e-10), upper = c(2, 2, upper),
          control = list(fnscale = -1, ndeps = c(1e-6, 1e-6, 1e-7),
                         factr = 100, pgtol = 1e-8)))
  fit <- fits[[which.max(vapply(fits, function(fit) fit$value, numeric(1)))]]
  a <- fit$par[1]
  s <- exp(fit$par[2])
  tau <- fit$par[3]
  print(c(upper = upper, location = center + scale * a, ordinary_scale = scale * s,
          sd = if (tau < .5) scale * s / sqrt(1 - 2 * tau) else Inf,
          df = 1 / tau, lr = 2 * fit$value, convergence = fit$convergence))
}
