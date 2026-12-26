# Independent draws via the research C++ quantile function.
source("dev/research/fkml/fkml.R")
source("dev/research/fkml/inference.R")
set.seed(11407)
design <- expand.grid(a=c(-1,0,.5,.8,1),b=c(-1,0,.5,.8,1))
design <- rbind(design,data.frame(a=c(.49,.51,.99,-.99),b=c(.51,.99,-.99,.49)))
for (i in seq_len(nrow(design))) {
  a <- design$a[i]
  b <- design$b[i]
  rates <- replicate(400, {
    x <- rfkml(80,3,2,a,b)
    band <- fkml_band(x)
    full <- fkml_slice(band,a,b,2,3)$accepted
    shape <- fkml_slice(band,a,b)$accepted
    stopifnot(!full || shape)
    c(rank=fkml_shape_test(x,a,b,199)$p.value<=.05,full=!full,shape=!shape)
  })
  cat(a,b,rowSums(rates),"\n")
}
