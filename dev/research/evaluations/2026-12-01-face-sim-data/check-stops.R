# Resolve the other Student face from its condition payload and evaluate
# independent finite-likelihood witnesses for every suspect Student stop.
library(univariateML, lib.loc = "build/face-lib")
data_dir <- commandArgs(TRUE)[1]
raw <- do.call(rbind, lapply(list.files(data_dir, "^normal-.*csv[.]gz$", full.names = TRUE), read.csv))
problems <- subset(raw, outcome == "failure" | (outcome == "escape" & !face))
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
rows <- lapply(seq_len(nrow(problems)), function(i) {
  d <- problems[i, ]
  set.seed(d$seed)
  x <- rnorm(d$n)
  null <- mlnorm(x)
  center <- null[["mean"]]
  scale <- null[["sd"]]
  z <- (x - center) / scale
  fit <- tryCatch(getExportedValue("univariateML", paste0("ml", d$family))(x), error = identity)
  stopifnot(inherits(fit, "error"), identical(conditionMessage(fit), d$message))
  t2 <- grepl("nu -> 2 (infinite variance)", d$message, fixed = TRUE)
  stop_loc <- stop_scale <- stop_tau <- stop_lr <- stop_density_lr <- NA_real_
  if (t2) {
    co <- fit$estimates
    stopifnot(length(co) == 3L, co[[3]] == 2, co[[2]] > 0,
              length(fit$limit_loglik) == 1L, is.finite(fit$limit_loglik))
    stop_loc <- co[[1]]
    stop_scale <- Inf
    stop_tau <- .5
    stop_lr <- 2 * (fit$limit_loglik - d$null_ll)
    stop_density_lr <- 2 * (sum(dt((x - co[[1]]) / co[[2]], 2, log = TRUE) - log(co[[2]])) -
                            d$null_ll)
  }
  # At fixed normal location, log ordinary scale -tau follows the
  # efficient shape direction at the face. Backtrack along that path.
  score <- sum(z^4 - 3) / 4
  finite_lr <- witness_tau <- NA_real_
  if (score > 0) {
    trial <- min(score / (1.5 * d$n), .25) * 2^-(0:30)
    lrs <- vapply(trial, function(tau)
      2 * sum(dt(z * exp(tau), df = 1 / tau, log = TRUE) + tau - dnorm(z, log = TRUE)), 0)
    best <- which.max(lrs)
    witness_tau <- trial[best]
    finite_lr <- lrs[best]
  }
  data.frame(family = d$family, n = d$n, seed = d$seed, t2, score,
             witness_tau, finite_lr, stop_loc, stop_scale, stop_tau, stop_lr, stop_density_lr)
})
write.csv(do.call(rbind, rows), file.path(data_dir, "student-stops.csv"), row.names = FALSE)
