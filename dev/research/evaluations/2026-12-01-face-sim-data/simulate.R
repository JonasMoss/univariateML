# Run from the repository root with the worktree-local library installed.
library(univariateML, lib.loc = "build/face-lib")
args <- commandArgs(TRUE)
group <- args[[1]]
reps <- if (length(args) >= 2) as.integer(args[[2]]) else 3000L
output <- args[[3]]
sizes <- c(25, 100, 400, 1600, 6400)
grid <- if (group == "counts") expand.grid(n = sizes, truth = c(.5, 2, 10)) else
  data.frame(n = sizes, truth = 0)
if (length(args) >= 4) grid <- grid[grid$n %in% as.integer(strsplit(args[[4]], ",")[[1]]), ]
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
draw <- function(group, n, truth, seed) {
  set.seed(seed)
  if (group == "counts") rpois(n, truth) else rnorm(n)
}
fit_one <- function(x, family, n, truth, seed, null_ll, face, loc0, scale0) {
  warnings <- character()
  fit <- withCallingHandlers(
    tryCatch(getExportedValue("univariateML", paste0("ml", family))(x), error = identity),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expected <- if (family == "nbinom") "mlpois" else "mlnorm"
  error <- inherits(fit, "error")
  message <- if (error) conditionMessage(fit) else ""
  outcome <- if (!error) "estimate" else if (inherits(fit, "univariateML_limit") &&
    grepl(expected, message, fixed = TRUE)) "escape" else "failure"
  certified <- if (error) fit$certified else attr(fit, "certified")
  loc <- scale <- tau <- density_lr <- NA_real_
  lr <- if (outcome == "escape") 0 else NA_real_
  if (outcome == "escape") {
    loc <- loc0
    scale <- scale0
    tau <- 0
  }
  if (!error) {
    lr <- 2 * (as.numeric(logLik(fit)) - null_ll)
    if (family == "nbinom") {
      size <- fit[["size"]]
      prob <- fit[["prob"]]
      loc <- if (size == 0) 0 else size * (1 - prob) / prob
      tau <- 1 / size
      ll <- sum(dnbinom(x, size, prob, log = TRUE))
    } else {
      if (family == "lst") {
        loc <- fit[["mu"]]
        scale <- ordinary <- fit[["sigma"]]
        df <- fit[["df"]]
      } else {
        loc <- fit[["mean"]]
        scale <- fit[["sd"]]
        df <- fit[["nu"]]
        ordinary <- scale * sqrt(1 - 2 / df)
      }
      tau <- 1 / df
      ll <- sum(dt((x - loc) / ordinary, df, log = TRUE) - log(ordinary))
    }
    density_lr <- 2 * (ll - null_ll)
  }
  data.frame(group, family, n, truth, seed, outcome, face, certified =
    if (length(certified)) as.logical(certified) else NA,
    kind = if (error && length(fit$kind)) fit$kind else "",
    reason = if (error && length(fit$reason)) fit$reason else "",
    message, warnings = paste(warnings, collapse = " | "), null_ll, lr, density_lr,
    loc, scale, tau, loc0, scale0)
}
for (i in seq_len(nrow(grid))) {
  n <- grid$n[i]
  truth <- grid$truth[i]
  offset <- (match(n, sizes) + 5L * match(truth, c(0, .5, 2, 10))) * 10000L
  time <- proc.time()[["elapsed"]]
  rows <- lapply(seq_len(reps), function(j) {
    seed <- 626000L + offset + j
    x <- draw(group, n, truth, seed)
    if (group == "counts") {
      null <- mlpois(x)
      loc <- null[["lambda"]]
      face <- sum(x) > 0 && n * sum(x * (x - 1)) <= sum(x)^2
      fit_one(x, "nbinom", n, truth, seed, as.numeric(logLik(null)), face, loc, NA_real_)
    } else {
      null <- mlnorm(x)
      loc <- null[["mean"]]
      scale <- null[["sd"]]
      face <- mean(((x - loc) / scale)^4) <= 3
      do.call(rbind, lapply(c("lst", "std"), function(family)
        fit_one(x, family, n, truth, seed, as.numeric(logLik(null)), face, loc, scale)))
    }
  })
  filename <- file.path(output, paste0(group, "-", truth, "-", n, ".csv.gz"))
  conn <- gzfile(paste0(filename, ".tmp"), "wt")
  write.csv(do.call(rbind, rows), conn, row.names = FALSE)
  close(conn)
  stopifnot(file.rename(paste0(filename, ".tmp"), filename))
  cat(group, truth, n, reps, proc.time()[["elapsed"]] - time, "seconds\n")
  flush.console()
}
