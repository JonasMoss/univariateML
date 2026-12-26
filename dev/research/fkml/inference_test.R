source("dev/research/fkml/fkml.R")
source("dev/research/fkml/inference.R")
set.seed(114)
for (a in c(-1,0,.5,.83,1)) for (b in c(-1,0,.5,.83,1)) {
  x <- rfkml(121,3,2,a,b)
  band <- fkml_band(x)
  result <- fkml_slice(band,a,b,2,3)
  prob <- pfkml(band$x,3,2,a,b)
  stopifnot(result$accepted==all(band$lo<=prob & prob<=band$hi))
  # Independent elimination using the C++ quantiles on all ordered pairs.
  l <- qfkml(band$lo,a=a,b=b)
  u <- qfkml(band$hi,a=a,b=b)
  low <- 0
  high <- Inf
  for (i in seq_along(l)) for (j in seq_along(l)) {
    den <- u[i]-l[j]
    if (den>0) low <- max(low,(band$x[i]-band$x[j])/den)
    if (den<0) high <- min(high,(band$x[i]-band$x[j])/den)
  }
  stopifnot(isTRUE(all.equal(unname(result$sigma),c(low,high))))
  region <- fkml_region(band,12)
  cells <- region$cells
  # Exercise off-grid shapes and points on the four faces.
  for (k in 1:15) {
    pair <- if (k==1) c(a,b) else runif(2,-1,1)
    s <- fkml_slice(band,pair[1],pair[2])
    if (!s$accepted) next
    scale <- mean(s$sigma)
    loc <- mean(fkml_slice(band,pair[1],pair[2],scale)$mu)
    qs <- qfkml(c(.25,.5,.75),loc,scale,pair[1],pair[2])
    value <- c(pair,scale,loc,qs[2],qs[3]-qs[1])
    stopifnot(any(with(cells,a.lo<=pair[1] & pair[1]<=a.hi & b.lo<=pair[2] &
                        pair[2]<=b.hi & sigma.lo<=scale & scale<=sigma.hi)),
              all(value>=region$bounds[,1]),all(value<=region$bounds[,2]))
  }
}
set.seed(42)
x <- rfkml(300,a=-.7,b=.8)
set.seed(8)
p <- fkml_shape_test(x,-.7,.8)
set.seed(8)
stopifnot(p$p.value==fkml_shape_test(3+2*x,-.7,.8)$p.value,
          fkml_shape_test(x,1,1)$p.value<=.01,
          fkml_region(fkml_band(x))$reject.symmetry,
          !fkml_region(fkml_band(1:3))$reject.symmetry,
          is.infinite(fkml_slice(fkml_band(1:3),0,0)$sigma[2]),
          isTRUE(all.equal(fkml_slice(fkml_band(x),-.7,.8)$sigma,
                           fkml_slice(fkml_band(-x),.8,-.7)$sigma)))
for (bad in list(1:2,c(1,2,2),c(1,NA,3),c(1,2,Inf)))
  stopifnot(inherits(try(fkml_band(bad),silent=TRUE),"try-error"))
cat("FKML inference checks passed\n")
