# fitdistrplus and MASS fits. Usage: Rscript fit_r.R samples.csv out.csv
suppressPackageStartupMessages({library(MASS); library(fitdistrplus); library(actuar)})
a <- commandArgs(TRUE)
S <- read.csv(a[1], stringsAsFactors = FALSE)

# Location-scale t in the d/p/q convention, for fitdistrplus.
dlst <- function(x, df, m, s, log = FALSE) {
  d <- dt((x - m) / s, df, log = TRUE) - log(s)
  if (log) d else exp(d)
}
plst <- function(q, df, m, s) pt((q - m) / s, df)
qlst <- function(p, df, m, s) m + s * qt(p, df)

run <- function(f) {
  w <- h <- character(); e <- ""; conv <- 0L
  sink(nullfile()); on.exit(sink())
  r <- withCallingHandlers(
    tryCatch(f(), error = function(z) { e <<- conditionMessage(z); NULL }),
    warning = function(z) {
      # fitdistrplus sets options(warn = -1) around its calls, so those warnings
      # never reach the user. Keep them apart from the visible ones.
      if (getOption("warn") < 0) h <<- c(h, conditionMessage(z)) else w <<- c(w, conditionMessage(z))
      invokeRestart("muffleWarning")
    })
  if (!is.null(r$convergence)) conv <- r$convergence
  if (conv != 0) w <- c(w, paste("convergence code", conv))
  list(est = r$estimate, w = paste(unique(w), collapse = " | "), h = paste(unique(h), collapse = " | "),
       se = if (is.null(r)) "" else if (all(is.finite(r$sd)) && length(r$sd)) "finite" else "missing",
       e = trimws(gsub("\\s+", " ", e)))
}

# Moment starts for the two cases where fitdistr() demands a start.
beta_start <- function(x) {
  m <- mean(x); k <- m * (1 - m) / mean((x - m)^2) - 1
  list(shape1 = m * k, shape2 = (1 - m) * k)
}
lomax_start <- function(x) {
  m <- mean(x); v <- mean((x - m)^2)
  k <- if (v > m^2) 2 * v / (v - m^2) else 10   # no moment estimate exists when v <= m^2
  list(shape = k, scale = m * (k - 1))
}

canon <- list(
  gamma = function(p) c(p[["shape"]], 1 / p[["rate"]]),
  weibull = function(p) p[c("shape", "scale")],
  lnorm = function(p) p[c("meanlog", "sdlog")],
  logis = function(p) p[c("location", "scale")],
  cauchy = function(p) p[c("location", "scale")],
  t = function(p) p[c("df", "m", "s")],
  beta = function(p) p[c("shape1", "shape2")],
  nbinom = function(p) p[c("size", "mu")],
  lomax = function(p) p[c("shape", "scale")])

mass <- list(
  gamma = function(x) fitdistr(x, "gamma"),
  weibull = function(x) fitdistr(x, "weibull"),
  lnorm = function(x) fitdistr(x, "lognormal"),
  logis = function(x) fitdistr(x, "logistic"),
  cauchy = function(x) fitdistr(x, "cauchy"),
  t = function(x) fitdistr(x, "t"),
  beta = function(x) fitdistr(x, "beta", start = beta_start(x)),
  nbinom = function(x) fitdistr(x, "negative binomial"),
  lomax = function(x) fitdistr(x, dpareto, start = lomax_start(x)))

fdp <- function(family, x) {
  if (family == "t")
    return(fitdist(x, "lst", start = list(df = 10, m = median(x), s = IQR(x) / 2)))
  fitdist(x, if (family == "lomax") "pareto" else family)
}

out <- vector("list", 2 * nrow(S))
for (i in seq_len(nrow(S))) {
  x <- as.numeric(strsplit(S$x[i], " ")[[1]])
  fam <- S$family[i]
  tools <- list(fitdistrplus = function() fdp(fam, x), MASS = function() mass[[fam]](x))
  for (j in 1:2) {
    r <- run(tools[[j]])
    out[[2 * i - 2 + j]] <- data.frame(
      case = S$case[i], tool = names(tools)[j],
      par = if (is.null(r$est)) "" else paste(sprintf("%a", as.numeric(canon[[fam]](r$est))), collapse = " "),
      warning = r$w, error = r$e, hidden = r$h, se = r$se)
  }
}
write.csv(do.call(rbind, out), a[2], row.names = FALSE)
