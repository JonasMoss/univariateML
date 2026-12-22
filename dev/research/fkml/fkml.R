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
