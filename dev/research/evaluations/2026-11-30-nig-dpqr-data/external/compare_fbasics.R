# Run after compare_external.py (which writes rows.csv). fBasics is optional, not a package dependency.
suppressMessages(library(fBasics))
args <- commandArgs(trailingOnly = FALSE)
here <- dirname(normalizePath(sub("^--file=", "", args[grep("^--file=", args)])))
r <- read.csv(file.path(here, "rows.csv"))
res <- t(sapply(seq_len(nrow(r)), function(i) with(r[i, ], {
  d <- suppressWarnings(tryCatch(log(dnig(x, alpha, beta, delta, mu)), error = function(e) NaN))
  p <- suppressWarnings(tryCatch(pnig(x, alpha, beta, delta, mu), error = function(e) NaN))
  small <- if (lp < lq) log(p) else log1p(-p)
  c(set = pt, x = x, logd = abs(d - ld) / max(1, abs(ld)), logtail = abs(small - min(lp, lq)) / max(1, abs(min(lp, lq))))
})))
ok <- !is.na(res[, 3]) & !is.na(res[, 4]) & res[, 3] < 1e-8 & res[, 4] < 1e-8
cat("fBasics", as.character(packageVersion("fBasics")), ": rows within 1e-8:", sum(ok), ", outside or failed:", sum(!ok), "\n")
print(signif(res[!ok, , drop = FALSE], 3))
