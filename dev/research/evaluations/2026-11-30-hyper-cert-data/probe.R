# Run from the repository root after the targeted recipe builds the R DLL.
invisible(pkgload::load_all("univariateML-r", compile = FALSE, export_all = FALSE,
                           quiet = TRUE))
fit <- get("mlhyper_", asNamespace("univariateML"))
input <- read.delim(file("stdin"), colClasses = "character")
optional <- function(v) if (v == "-") NULL else as.numeric(v)
serialize_rows <- function(z) {
  if (is.null(z) || nrow(z) == 0) return("-")
  paste(apply(z[c("m", "N", "k")], 1, paste, collapse = ","), collapse = ";")
}
for (i in seq_len(nrow(input))) {
  r <- input[i, ]
  sample <- rep(as.numeric(strsplit(r$values, ",", fixed = TRUE)[[1]]),
                as.integer(strsplit(r$counts, ",", fixed = TRUE)[[1]]))
  held <- lapply(r[c("k", "N", "m")], optional)
  result <- do.call(fit, c(list(x = sample), held))
  iterations <- if (length(sample) >= 100) 10L else 30L
  elapsed <- system.time(for (iteration in seq_len(iterations)) {
    do.call(fit, c(list(x = sample), held))
  })[["elapsed"]] / iterations
  if (inherits(result, "univariateML_stop")) {
    fields <- c(r$id, result$kind, result$certified, "-", "-", "-",
                sprintf("%.17g", result$limit_loglik), result$model, "-", "-", elapsed)
  } else {
    coef <- result$estimates
    fields <- c(r$id, "estimate", attr(coef, "certified"), unname(coef[c("m", "N", "k")]),
                sprintf("%.17g", result$logLik), "-", result$iterations,
                serialize_rows(attr(coef, "maximizers")), elapsed)
  }
  cat(paste(fields, collapse = "\t"), "\n", sep = "")
}
