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
candidate <- mlfkml_certified(x, nodes=150000L)
lower <- candidate$logLik_supremum[1]
root <- fkml_profile_bound(x, shape, shape, bins=128)
refined <- fkml_profile_bound(x, shape, shape, bins=128, leaves=5)
stopifnot(length(lower)==1, root$upper>=lower, refined$upper<lower)
cat("Normal sample, root and refined upper bounds", root$upper, refined$upper,
    "versus feasible lower bound", lower, "\n")
