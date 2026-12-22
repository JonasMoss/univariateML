# Standalone research interface. Source from the repository root.
local({
  old <- Sys.getenv("PKG_CPPFLAGS", unset = NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("PKG_CPPFLAGS") else Sys.setenv(PKG_CPPFLAGS = old))
  inc <- normalizePath("univariateML-cpp/include", mustWork = TRUE)
  Sys.setenv(PKG_CPPFLAGS = paste(if (is.na(old)) "" else old, paste0("-I", shQuote(inc))))
  Rcpp::sourceCpp("dev/research/fkml/bridge.cpp", env = parent.env(environment()))
})

dfkml <- function(x, mu=0, sigma=1, a=0, b=0, log=FALSE)
  fkml_eval("d", x, mu, sigma, a, b, TRUE, log)
pfkml <- function(q, mu=0, sigma=1, a=0, b=0, lower.tail=TRUE, log.p=FALSE)
  fkml_eval("p", q, mu, sigma, a, b, lower.tail, log.p)
qfkml <- function(p, mu=0, sigma=1, a=0, b=0, lower.tail=TRUE, log.p=FALSE)
  fkml_eval("q", p, mu, sigma, a, b, lower.tail, log.p)
rfkml <- function(n, mu=0, sigma=1, a=0, b=0)
  qfkml(stats::runif(n), mu, sigma, a, b)

mlfkml <- function(x, mu=NULL, sigma=NULL, a=NULL, b=NULL, tol=1e-6, iterlim=5000L) {
  held <- function(z, shape=FALSE) {
    if (is.null(z)) return(NaN)
    stopifnot(is.numeric(z), length(z)==1, is.finite(z), !shape || abs(z)<=1)
    z
  }
  stopifnot(is.numeric(x), is.numeric(iterlim), length(iterlim)==1,
            iterlim >= 1, iterlim <= .Machine$integer.max, iterlim == floor(iterlim))
  result <- fkml_search(x, tol, iterlim, held(a, TRUE), held(b, TRUE), held(mu), held(sigma))
  if (result$status == "uncertified")
    warning("FKML candidate is uncertified. Global optimality and coefficient accuracy are unknown.")
  result
}

# All four parameters free. The node budget applies only to interval exclusion.
mlfkml_certified <- function(x, tol=1e-10, iterlim=5000L, nodes=100000L) {
  valid_limit <- function(k)
    is.numeric(k) && length(k)==1 && is.finite(k) && k>=1 &&
      k<=.Machine$integer.max && k==floor(k)
  stopifnot(is.numeric(x), valid_limit(nodes), valid_limit(iterlim),
            is.numeric(tol), length(tol)==1, tol>0, tol<1)
  fallback <- function(stage, used=0L) {
    fit <- mlfkml(x, tol=tol, iterlim=iterlim)
    fit$exclusion <- list(stage=stage, nodes=used)
    fit
  }
  if (length(x)<2 || length(x)>1e7 || any(!is.finite(x)))
    return(fallback("skipped"))
  path <- tempfile()
  on.exit(unlink(path))
  writeBin(c(as.double(tol), as.double(x)), path, endian="little")
  reply <- system2("python3", c("-B", "dev/research/fkml/certify.py",
                               shQuote(path), as.integer(nodes)), stdout=TRUE)
  if (!is.null(attr(reply, "status")) || length(reply)!=1)
    stop("FKML interval worker failed")
  info <- strsplit(reply, " ", fixed=TRUE)[[1]]
  used <- as.integer(info[2])
  data <- readBin(path, "double", 14, endian="little")
  limits <- if (length(data)) setNames(data[1:2], c("lower","upper"))
  if (info[1]!="unique") {
    fit <- fallback(info[1], used)
    fit$logLik_supremum <- limits
    return(fit)
  }
  z <- data[-(1:2)]
  stopifnot(length(z)==12, all(is.finite(z)))
  p <- setNames(z[1:4], c("mu","sigma","a","b"))
  bounds <- matrix(z[5:12], 4, 2, byrow=TRUE,
                   dimnames=list(names(p), c("lower","upper")))
  ll <- sum(dfkml(x, p[1], p[2], p[3], p[4], log=TRUE))
  if (!is.finite(ll)) {
    fit <- fallback("density", used)
    fit$logLik_supremum <- limits
    return(fit)
  }
  list(status="certified", certified=TRUE, evaluations=1L, coefficients=p,
       logLik=ll, logLik_supremum=limits, bounds=bounds, exclusion=list(stage="unique", nodes=used))
}
