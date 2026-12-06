# Run from the worktree after compiling the assembled R package.
# Rscript dev/research/evaluations/2026-12-01-lst-seam-data/replay.R [output.csv]
pkgload::load_all("univariateML-r", quiet = TRUE, compile = FALSE, export_all = FALSE)

source_dir <- "dev/research/evaluations/2026-12-01-face-sim-data"
wrong <- read.csv(file.path(source_dir, "exact-student-signs.csv"))
stops <- subset(read.csv(file.path(source_dir, "failures.csv")),
                group == "normal" & family %in% c("lst", "std"))
samples <- unique(rbind(wrong[c("n", "seed")], stops[c("n", "seed")]))
samples <- samples[order(samples$n, samples$seed), ]

RNGkind("Mersenne-Twister", "Inversion", "Rejection")
results <- lapply(seq_len(nrow(samples)), function(i) {
  n <- samples$n[i]
  seed <- samples$seed[i]
  set.seed(seed)
  x <- rnorm(n)
  normal_scale <- sqrt(mean((x - mean(x))^2))
  normal_density <- dnorm(x, mean(x), normal_scale, log = TRUE)
  do.call(rbind, lapply(c("lst", "std"), function(family) {
    fit <- tryCatch(suppressWarnings(get(paste0("ml", family))(x)), error = identity)
    prior <- if (seed %in% wrong$seed) "wrong normal" else
      if (any(stops$seed == seed & stops$family == family)) "numerical stop" else "other"
    result <- data.frame(n, seed, family, prior, outcome = "finite", certified = NA,
                         df = NA_real_, gain = NA_real_, message = "")
    if (inherits(fit, "error")) {
      result$message <- conditionMessage(fit)
      result$outcome <- if (grepl("Use `mlnorm`", result$message, fixed = TRUE)) "normal" else "stop"
      return(result)
    }
    result$certified <- isTRUE(attr(fit, "certified"))
    result$df <- fit[[3]]
    scale <- if (family == "lst") fit[[2]] else fit[[2]] * sqrt(1 - 2 / result$df)
    result$gain <- sum(dt((x - fit[[1]]) / scale, df = result$df, log = TRUE) -
                         log(scale) - normal_density)
    result
  }))
})
results <- do.call(rbind, results)
args <- commandArgs(TRUE)
if (length(args)) write.csv(results, args[[1]], row.names = FALSE)
print(xtabs(~ n + prior + outcome, results))
print(xtabs(~ n + family + certified, results))
print(subset(results, outcome != "finite" | !is.finite(gain) | gain <= 0))
stopifnot(all(results$outcome == "finite"),
          all(is.finite(results$df)), all(is.finite(results$gain)), all(results$gain > 0))
