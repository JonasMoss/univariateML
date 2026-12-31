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
  function(x, p, tol, nodes, sweep_limit=0L, shape_only=FALSE) {
    if (length(x)<3 || length(x)>10000) return(NULL)
    shapes <- p[3:4]
    if (any(abs(shapes)>1) || all(shapes==-1)) return(NULL)
    contact <- any(shapes==1)
    lower <- any(shapes==-1)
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
    writeBin(as.double(c(length(x), tol, p, nodes, x, sweep_limit, shape_only)), input)
    status <- system2(worker, shQuote(c(input, output)))
    if (status==1) return(NULL)
    if (status!=0) stop("FKML local proof worker failed")
    z <- readBin(output, "double", 32)
    stopifnot(length(z)==32, all(is.finite(z[-20])),
              is.finite(z[20]) || (z[17]==0 && z[20]==Inf))
    list(contact=contact, interior=z[15]==1 && !lower, searched=z[15]==1 || contact, nodes=z[16], unique=z[17]==1,
         peak_nodes=z[18], depth=z[19], maximum=z[20],
         profile=c(attempts=z[21], pruned=z[22], contracted=z[23]), concave_fallbacks=z[24],
         sweep=c(attempts=z[31], pruned=z[32]),
         tails=c(deep_bounds=z[28], deep_contracted=z[29], splits=z[30]),
         power=c(bounds=z[25], pruned=z[26], contracted=z[27]),
         bounds=matrix(z[1:8], 4, 2, byrow=TRUE,
                       dimnames=list(names(p), c("lower","upper"))),
         coefficients=setNames(z[9:12], names(p)),
         logLik_bounds=setNames(z[13:14], c("lower","upper")))
  }
})

# All four parameters free. The node budget applies only to interval exclusion.
mlfkml_certified <- function(x, tol=1e-10, iterlim=5000L, nodes=100000L,
                             sweep_limit=0L, shape_only=NULL) {
  automatic <- is.null(shape_only)
  if (automatic) shape_only <- length(x)<1000L && isTRUE(sweep_limit==0)
  valid_limit <- function(k, minimum=1)
    is.numeric(k) && length(k)==1 && is.finite(k) && k>=minimum &&
      k<=.Machine$integer.max && k==floor(k)
  stopifnot(is.numeric(x), valid_limit(nodes), valid_limit(iterlim),
            valid_limit(sweep_limit, 0),
            is.logical(shape_only), length(shape_only)==1, !is.na(shape_only),
            !shape_only || sweep_limit==0,
            is.numeric(tol), length(tol)==1, tol>0, tol<1)
  fallback <- function(stage, used=0L, limits=NULL) {
    fit <- fkml_search(x, tol, iterlim, NaN, NaN, NaN, NaN)
    first <- NULL
    if (fit$status=="uncertified") {
      # A simultaneous contact and lower shape still uses hybrid directly.
      lower <- which(fit$coefficients[3:4]==-1)
      if (automatic && length(lower) && any(fit$coefficients[3:4]==1)) shape_only <- FALSE
      proof <- .fkml_local(x, fit$coefficients, tol, nodes-used, sweep_limit, shape_only)
      # A shape-only proof can stall at a depth or arithmetic limit.
      # Retry from the original candidate, charging both searches. Only
      # the contact neighborhood can differ before the first tree opens.
      if (automatic && shape_only && !isTRUE(proof$unique) &&
          (!is.null(proof) || any(fit$coefficients[3:4]==1))) {
        spent <- if (is.null(proof)) 0 else proof$nodes + proof$peak_nodes
        if (spent < nodes-used) {
          retry <- .fkml_local(x, fit$coefficients, tol, nodes-used-spent, 0L, FALSE)
          if (!is.null(retry)) {
            first <- list(nodes=spent, depth=proof$depth)
            used <- used + spent
            if (!is.null(proof) && fit$logLik<=proof$logLik_bounds[2])
              retry$maximum <- min(retry$maximum, proof$maximum)
            proof <- retry
            shape_only <- FALSE
          }
        }
      }
      if (is.null(proof) || fit$logLik > proof$logLik_bounds[2]) {
        warning("FKML candidate is uncertified. Global optimality and coefficient accuracy are unknown.")
      } else {
        fit$boundary <- list(excluded=proof$interior && (!shape_only || proof$unique),
                             nodes=proof$nodes)
        fit$local <- proof[c("bounds","logLik_bounds")]
        if (length(limits)) limits[1] <- max(limits[1], proof$logLik_bounds[1])
        fit$coefficients <- proof$coefficients
        fit$logLik <- mean(proof$logLik_bounds)
        if (all(proof$coefficients[3:4]==1)) {
          # The feasible rounded uniform can be slightly wider than the
          # exact span. Report its likelihood and enclose both on success.
          fit$logLik <- -length(x)*log(2*fit$coefficients[2])
          if (proof$unique && length(limits)) limits[1] <- proof$logLik_bounds[1]
        }
        if (length(lower)) fit$lower_shape <- names(lower)
        if (proof$searched) {
          if (proof$contact) {
            fit$contact <- if (all(proof$coefficients[3:4]==1)) "both" else
              if (proof$coefficients[3]==1) "minimum" else "maximum"
          }
          used <- used + proof$nodes + proof$peak_nodes
          fit$peaks <- list(nodes=proof$peak_nodes, depth=proof$depth, shape_only=shape_only,
                            excluded=proof$unique, profile=proof$profile,
                            concave_fallbacks=proof$concave_fallbacks, power=proof$power,
                            tails=proof$tails, sweep=proof$sweep)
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
    if (length(first)) fit$exclusion$shape_attempt <- first
    fit
  }
  # The strict profile covers the closed shape square directly. Skip
  # the rank and edge trees, which can branch on nuisance coordinates.
  # Automatic routing keeps the global likelihood enclosure. Below
  # 1,000 the Python driver computes it without opening a rank tree.
  if (shape_only && !automatic) return(fallback("skipped"))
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

# Outer profile over a shape rectangle. See mode_profile.md for coordinates.
fkml_profile_bound <- local({
  worker <- NULL
  function(x, a=c(-1,1), b=c(-1,1), shift=c(-Inf,Inf), witnesses=NULL,
           bins=64L, leaves=1L) {
    interval <- function(v) {
      stopifnot(is.numeric(v), length(v) %in% 1:2, all(abs(v)<=1),
                v[1]<=v[length(v)])
      rep_len(v, 2)
    }
    if (is.null(witnesses)) witnesses <- matrix(numeric(), 0, 2)
    stopifnot(is.numeric(x), length(x)>=3, length(x)<=10000, all(is.finite(x)),
              max(tabulate(match(x,x))) < length(x)/2,
              is.numeric(shift), length(shift)==2, shift[1]<=shift[2],
              shift[1]==-Inf || abs(shift[1])<=2^36,
              shift[2]==Inf || abs(shift[2])<=2^36,
              is.matrix(witnesses), is.numeric(witnesses), ncol(witnesses)==2,
              all(is.finite(witnesses)), all(witnesses[,2]>0),
              length(bins)==1, is.numeric(bins), bins %in% c(32,64,128,256),
              length(leaves)==1, is.numeric(leaves), leaves>=1,
              leaves<=.Machine$integer.max, leaves==floor(leaves))
    box <- c(interval(a), interval(b))
    strip <- pmax(-2^36, pmin(2^36, shift))
    if (is.null(worker) || !file.exists(worker)) {
      exe <- tempfile(fileext=if (.Platform$OS.type=="windows") ".exe" else "")
      status <- system2("c++", c("-std=c++17", "-O3", "-ffp-contract=off",
                                  "dev/research/fkml/mode_profile.cpp", "-o", shQuote(exe)))
      if (status!=0) stop("FKML profile worker compilation failed")
      worker <<- exe
    }
    input <- tempfile()
    output <- tempfile()
    on.exit(unlink(c(input, output)))
    m <- nrow(witnesses)
    evaluate <- function(box, parent=NULL) {
      writeBin(as.double(c(length(x), bins, box, strip, x, t(witnesses))), input)
      if (system2(worker, shQuote(c(input, output)))!=0)
        stop("FKML profile bound inconclusive")
      z <- readBin(output, "double", m+1L)
      stopifnot(length(z)==m+1L, is.finite(z[1]), all(z[-1]<Inf))
      if (!is.null(parent)) {
        z[1] <- min(z[1], parent[5])
        z[-1] <- pmax(z[-1], parent[-(1:5)])
      }
      c(box, z)
    }
    cells <- matrix(evaluate(box), nrow=1)
    repeat {
      deficit <- cells[,5]
      if (m) deficit <- deficit - apply(cells[,-(1:5),drop=FALSE], 1, min)
      if (nrow(cells)>=leaves || (m && all(deficit<0))) break
      i <- which.max(deficit)
      parent <- cells[i,]
      left <- right <- parent[1:4]
      j <- if (left[2]-left[1] >= left[4]-left[3]) 1L else 3L
      mid <- (left[j]+left[j+1])/2
      if (mid<=left[j] || mid>=left[j+1]) break
      left[j+1] <- right[j] <- mid
      cells[i,] <- evaluate(left, parent)
      cells <- rbind(cells, evaluate(right, parent), deparse.level=0)
    }
    colnames(cells) <- c("a_lo","a_hi","b_lo","b_hi","upper",
                         if (m) paste0("lower",seq_len(m)))
    list(upper=max(cells[,5]), cells=cells, separated=if (m) all(deficit<0) else NA)
  }
})
