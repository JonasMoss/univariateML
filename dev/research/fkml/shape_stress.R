# Run from the repository root. Optional arguments are cores and replicate count.
source("dev/research/fkml/fkml.R")
# An optional final "oracle" runs just the 14 former failures with mpmath.
args <- commandArgs(TRUE)
oracle <- "oracle" %in% args
args <- as.integer(args[args!="oracle"])
cores <- if (length(args)) args[1] else 1L
reps <- if (length(args)>1) args[2] else 4L
stopifnot(cores>=1, reps>=1)
draw <- list(normal=rnorm, logistic=rlogis, half=function(n) rfkml(n,a=.5,b=.5),
             skew=function(n) rfkml(n,a=.15,b=.8), edge=function(n) rfkml(n,a=1,b=.4),
             negative=function(n) rfkml(n,a=-.15,b=-.15),
             mixed=function(n) rfkml(n,a=.25,b=-.35),
             deep=function(n) rfkml(n,a=-.7,b=.1),
             uniform=runif, mixture=function(n) rnorm(n, sample(c(-2,2),n,TRUE)))
grid <- expand.grid(family=names(draw), n=c(12L,30L,80L), rep=seq_len(reps),
                    stringsAsFactors=FALSE)
# Warm the shared executable before forking. Use independent, reproducible samples.
set.seed(114)
invisible(suppressWarnings(mlfkml_certified(rnorm(30), nodes=1L, shape_only=TRUE)))
compare <- function(i) {
  case <- grid[i,]
  seed <- 81000L+i
  set.seed(seed)
  x <- draw[[case$family]](case$n)
  run <- function(automatic) {
    elapsed <- system.time(f <- suppressWarnings(
      mlfkml_certified(x, nodes=100000L, shape_only=if (automatic) NULL else FALSE)))["elapsed"]
    stopifnot(f$exclusion$nodes<=100000L)
    stopifnot(length(f$logLik_supremum)==2, diff(f$logLik_supremum)>=0)
    first <- f$exclusion$shape_attempt
    if (length(first)) {
      stopifnot(automatic, !isTRUE(f$peaks$shape_only),
                first$nodes + f$boundary$nodes + sum(f$peaks$nodes)==f$exclusion$nodes)
    } else if (length(f$lower_shape)) {
      stopifnot(!f$boundary$excluded)
      if (isTRUE(f$peaks$shape_only))
        stopifnot(automatic, f$boundary$nodes==0, f$peaks$tails["splits"]==0)
    } else if (automatic && length(f$peaks))
      stopifnot(f$peaks$shape_only, f$boundary$nodes==0,
                f$peaks$concave_fallbacks==0, f$peaks$tails["splits"]==0)
    if (f$certified && length(f$bounds))
      stopifnot(all(f$bounds[,1]<=f$coefficients & f$coefficients<=f$bounds[,2]),
                f$logLik_supremum[1]<=f$logLik,
                f$logLik<=f$logLik_supremum[2])
    f$seconds <- unname(elapsed)
    f
  }
  if (oracle) {
    fit <- run(TRUE)
    stopifnot(fit$certified, fit$peaks$excluded, fit$exclusion$stage=="unique")
    p <- fit$coefficients
    bounds <- fit$bounds
    unit <- pmax(c(bounds[2,1], bounds[2,1], 1, 1), bounds[,1], -bounds[,2])
    ll <- sum(dfkml(x, p[1], p[2], p[3], p[4], log=TRUE))
    stopifnot(all(abs(bounds-p)<=1e-10*unit),
              abs(ll-fit$logLik)<=1e-10*max(1,abs(fit$logLik)),
              diff(fit$logLik_supremum)<=1e-10*max(1,abs(fit$logLik)))
    input <- tempfile()
    on.exit(unlink(input))
    writeBin(as.double(c(fit$coefficients, fit$bounds, fit$logLik_supremum, x)), input)
    script <- if (length(fit$contact)) "contact_check.py" else "local_check.py"
    proof <- system2("python3", c("-B", paste0("dev/research/fkml/",script), shQuote(input)),
                     stdout=TRUE)
    stopifnot(is.null(attr(proof, "status")))
    message(seed, " ", paste(proof, collapse=" "))
    return(data.frame(seed, family=case$family, n=case$n, checks=fit$exclusion$nodes,
                      depth=fit$peaks$depth, oracle=script))
  }
  if ((case$rep+i)%%2) {
    s <- run(TRUE)
    h <- run(FALSE)
  } else {
    h <- run(FALSE)
    s <- run(TRUE)
  }
  if (s$certified && h$certified)
    stopifnot(identical(s$bounds,h$bounds), identical(s$coefficients,h$coefficients),
              identical(s$logLik_supremum,h$logLik_supremum))
  stopifnot(s$logLik_supremum[1]<=h$logLik_supremum[2],
            h$logLik_supremum[1]<=s$logLik_supremum[2])
  first <- s$exclusion$shape_attempt
  if (length(first)) {
    strict <- suppressWarnings(mlfkml_certified(x, shape_only=TRUE))
    stopifnot(!strict$certified, strict$exclusion$nodes==first$nodes,
              !isTRUE(strict$peaks$excluded))
  }
  row <- data.frame(seed, family=case$family, n=case$n,
                    automatic=s$certified, hybrid=h$certified, retry=length(first)>0,
                    stage=s$exclusion$stage,
                    hybrid_stage=h$exclusion$stage, checks=s$exclusion$nodes,
                    hybrid_checks=h$exclusion$nodes, seconds=s$seconds, hybrid_seconds=h$seconds)
  message(paste(row,collapse=" "))
  row
}
indices <- seq_len(nrow(grid))
if (oracle) {
  stopifnot(reps==4L)
  indices <- c(18,28,38,48,53,54,58,71,87,88,90,104,113,118)
}
rows <- parallel::mclapply(indices, compare, mc.cores=cores,
                           mc.preschedule=FALSE, mc.set.seed=FALSE)
stopifnot(all(vapply(rows,is.data.frame,logical(1))))
results <- do.call(rbind, rows)
write.csv(results, row.names=FALSE)
# Regression condition for the fixed study. Extra explorations still report losses.
if (reps==4L && !oracle) stopifnot(all(results$automatic))
