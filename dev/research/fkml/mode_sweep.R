# Run from the repository root.
source("dev/research/fkml/fkml.R")
x <- c(1, -1.01, 1.01, -1)
shape <- c(-1, -15/16)
strip <- c(-.75,.75)
w <- cbind(shift=c(-15,15), rate=30.805)
root <- fkml_profile_bound(x, shape, shape, strip, w, bins=256)
fit <- fkml_profile_bound(x, shape, shape, strip, w, bins=256, leaves=32)
cells <- fit$cells
gap <- pmin(cells[,"lower1"], cells[,"lower2"]) - cells[,"upper"]
stopifnot(!root$separated, fit$separated, min(gap)>0,
          sum((cells[,2]-cells[,1])*(cells[,4]-cells[,3]))==diff(shape)^2)
cat("Separated modes in", nrow(cells), "rectangles. Minimum gap", min(gap), "\n")
uniform <- fkml_profile_bound(-2:2, 1, 1, leaves=2)
stopifnot(nrow(uniform$cells)==1, is.na(uniform$separated),
          abs(uniform$upper+5*log(4))<1e-8,
          inherits(try(fkml_profile_bound(c(0,0,1,2)), silent=TRUE),"try-error"))

set.seed(114)
x <- rnorm(30)
candidate <- mlfkml_certified(x, nodes=150000L, shape_only=FALSE)
assisted <- mlfkml_certified(x, nodes=150000L, sweep_limit=12L)
counts <- assisted$peaks$sweep
stopifnot(candidate$certified, assisted$certified, identical(candidate$bounds, assisted$bounds),
          identical(candidate$logLik_supremum, assisted$logLik_supremum),
          all(candidate$peaks$sweep==0), counts["attempts"]<=12,
          counts["attempts"]>counts["pruned"], counts["pruned"]>0)
cat("Sweep attempts and exclusions", counts, "peak nodes",
    candidate$peaks$nodes, assisted$peaks$nodes, "\n")
lower <- candidate$logLik_supremum[1]
root <- fkml_profile_bound(x, shape, shape, bins=128)
refined <- fkml_profile_bound(x, shape, shape, bins=128, leaves=5)
stopifnot(length(lower)==1, root$upper>=lower, refined$upper<lower)
cat("Normal sample, root and refined upper bounds", root$upper, refined$upper,
    "versus feasible lower bound", lower, "\n")

# A contact search must keep its entire cover after inconclusive sweeps.
half <- rfkml(30, a=.5, b=.5)
contact <- mlfkml_certified(half, sweep_limit=12L)
stopifnot(contact$certified, contact$contact=="minimum",
          contact$peaks$sweep["attempts"]>contact$peaks$sweep["pruned"])
short <- suppressWarnings(mlfkml_certified(half, nodes=contact$exclusion$nodes-1,
                                           sweep_limit=12L))
stopifnot(!short$certified, short$exclusion$stage=="budget",
          short$peaks$sweep["attempts"]>0, is.null(short$bounds),
          short$logLik_supremum[2]>=contact$logLik_supremum[2])
cat("Contact fallback and one-node-short checks passed\n")
