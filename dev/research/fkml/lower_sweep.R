# Run from the repository root. Optional arguments select stress seeds.
source("dev/research/fkml/fkml.R")
sizes <- c("81028"=80L,"81048"=30L,"81058"=80L,"81068"=12L,"81118"=80L)
seeds <- commandArgs(TRUE)
if (!length(seeds)) seeds <- names(sizes)
stopifnot(all(seeds %in% names(sizes)))
for (seed in seeds) {
  set.seed(as.integer(seed))
  x <- rfkml(sizes[[seed]],a=-.7,b=.1)
  fit <- mlfkml_certified(x)
  stopifnot(fit$certified, fit$exclusion$stage=="unique", fit$exclusion$nodes<=100000L,
            fit$peaks$shape_only==(seed!="81068"),
            fit$peaks$excluded, !fit$boundary$excluded, identical(fit$lower_shape,"a"),
            all(fit$bounds["a",]==-1), all(fit$bounds[,1]<=fit$coefficients),
            all(fit$coefficients<=fit$bounds[,2]), diff(fit$logLik_supremum)<1e-8,
            fit$logLik_supremum[1]<=fit$logLik, fit$logLik<=fit$logLik_supremum[2])
  cat(seed,fit$exclusion$nodes,fit$peaks$depth,"\n")
  print(fit$bounds,digits=16)
  print(fit$logLik_supremum,digits=16)
  input <- tempfile()
  writeBin(as.double(c(fit$coefficients,fit$bounds,fit$logLik_supremum,x)),input)
  replay <- if (seed=="81068") "contact_check.py" else "local_check.py"
  stopifnot(system2("python3",c("-B",paste0("dev/research/fkml/",replay),shQuote(input)))==0)
  unlink(input)
}
