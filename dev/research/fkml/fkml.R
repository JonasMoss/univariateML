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

# The local worker is compiled once per R session. It reads the numerical
# candidate and the observations without decimal conversion.
.fkml_local <- local({
  worker <- NULL
  function(x, p, tol, nodes) {
    if (length(x)<3 || length(x)>10000) return(NULL)
    contact <- (p[3]==1 && p[4]>0 && p[4]<1) ||
               (p[4]==1 && p[3]>0 && p[3]<1)
    if (!contact && any(abs(p[3:4])>=1)) return(NULL)
    if (is.null(worker) || !file.exists(worker)) {
      exe <- tempfile(fileext=if (.Platform$OS.type=="windows") ".exe" else "")
      status <- system2("c++", c("-std=c++17", "-O3", "-ffp-contract=off",
                               "dev/research/fkml/local_fit.cpp", "-o", shQuote(exe)))
      if (status!=0) stop("FKML local proof worker compilation failed")
      worker <<- exe
    }
    input <- tempfile()
    output <- tempfile()
    on.exit(unlink(c(input, output)))
    writeBin(as.double(c(length(x), tol, p, nodes, x)), input)
    status <- system2(worker, shQuote(c(input, output)))
    if (status==1) return(NULL)
    if (status!=0) stop("FKML local proof worker failed")
    z <- readBin(output, "double", 30)
    stopifnot(length(z)==30, all(is.finite(z[-20])),
              is.finite(z[20]) || (z[17]==0 && z[20]==Inf))
    list(contact=contact, interior=z[15]==1, nodes=z[16], unique=z[17]==1,
         peak_nodes=z[18], depth=z[19], maximum=z[20],
         profile=c(attempts=z[21], pruned=z[22], contracted=z[23]), concave_fallbacks=z[24],
         tails=c(deep_bounds=z[28], deep_contracted=z[29], splits=z[30]),
         power=c(bounds=z[25], pruned=z[26], contracted=z[27]),
         bounds=matrix(z[1:8], 4, 2, byrow=TRUE,
                       dimnames=list(names(p), c("lower","upper"))),
         coefficients=setNames(z[9:12], names(p)),
         logLik_bounds=setNames(z[13:14], c("lower","upper")))
  }
})

# All four parameters free. The node budget applies only to interval exclusion.
mlfkml_certified <- function(x, tol=1e-10, iterlim=5000L, nodes=100000L) {
  valid_limit <- function(k)
    is.numeric(k) && length(k)==1 && is.finite(k) && k>=1 &&
      k<=.Machine$integer.max && k==floor(k)
  stopifnot(is.numeric(x), valid_limit(nodes), valid_limit(iterlim),
            is.numeric(tol), length(tol)==1, tol>0, tol<1)
  fallback <- function(stage, used=0L, limits=NULL) {
    fit <- fkml_search(x, tol, iterlim, NaN, NaN, NaN, NaN)
    if (fit$status=="uncertified") {
      proof <- .fkml_local(x, fit$coefficients, tol, nodes-used)
      if (is.null(proof) || fit$logLik > proof$logLik_bounds[2]) {
        warning("FKML candidate is uncertified. Global optimality and coefficient accuracy are unknown.")
      } else {
        fit$boundary <- list(excluded=proof$interior, nodes=proof$nodes)
        fit$local <- proof[c("bounds","logLik_bounds")]
        if (length(limits)) limits[1] <- max(limits[1], proof$logLik_bounds[1])
        fit$coefficients <- proof$coefficients
        fit$logLik <- mean(proof$logLik_bounds)
        if (proof$interior || proof$contact) {
          if (proof$contact)
            fit$contact <- if (proof$coefficients[3]==1) "minimum" else "maximum"
          used <- used + proof$nodes + proof$peak_nodes
          fit$peaks <- list(nodes=proof$peak_nodes, depth=proof$depth,
                            excluded=proof$unique, profile=proof$profile,
                            concave_fallbacks=proof$concave_fallbacks, power=proof$power,
                            tails=proof$tails)
          stage <- if (used>=nodes) "budget" else "peaks"
        } else {
          used <- used + proof$nodes
          stage <- if (used>=nodes) "budget" else "boundary"
        }
        if (is.finite(proof$maximum)) {
          if (!length(limits))
            limits <- c(lower=unname(proof$logLik_bounds[1]), upper=proof$maximum)
          limits[2] <- min(limits[2], proof$maximum)
        }
        if (proof$unique) {
          fit$status <- "certified"
          fit$certified <- TRUE
          fit$bounds <- proof$bounds
          stage <- "unique"
        } else {
          warning("Strict local FKML maximum verified. Global optimality remains uncertified.")
        }
      }
    }
    fit$logLik_supremum <- limits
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
  if (info[1]!="unique") return(fallback(info[1], used, limits))
  z <- data[-(1:2)]
  stopifnot(length(z)==12, all(is.finite(z)))
  p <- setNames(z[1:4], c("mu","sigma","a","b"))
  bounds <- matrix(z[5:12], 4, 2, byrow=TRUE,
                   dimnames=list(names(p), c("lower","upper")))
  ll <- sum(dfkml(x, p[1], p[2], p[3], p[4], log=TRUE))
  if (!is.finite(ll)) return(fallback("density", used, limits))
  list(status="certified", certified=TRUE, evaluations=1L, coefficients=p,
       logLik=ll, logLik_supremum=limits, bounds=bounds, exclusion=list(stage="unique", nodes=used))
}
