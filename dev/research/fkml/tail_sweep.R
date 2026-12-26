# Negative fitted shapes on one or both sides. Run from the repository root.
source("dev/research/fkml/fkml.R")
cases <- data.frame(n=c(30, 50, 100, 30, 30), a=c(-.125, -.125, -.125, -.25, -.375),
                    b=c(-.125, .2, -.125, .2, .2), budget=c(200000, 200000, 200000, 200000, 225000))
for (i in seq_len(nrow(cases))) {
  case <- cases[i, ]
  set.seed(114)
  x <- rfkml(case$n, a=case$a, b=case$b)
  fit <- mlfkml_certified(x, nodes=case$budget, shape_only=FALSE)
  cat(case$n, fit$status, fit$exclusion$nodes, fit$peaks$depth, fit$coefficients, "\n")
  print(fit$peaks$power)
  print(fit$peaks$tails)
  stopifnot(fit$certified, fit$exclusion$stage=="unique",
            fit$coefficients[3]<0, (fit$coefficients[4]>0)==(case$b>0),
            fit$exclusion$nodes<=case$budget, fit$peaks$power["pruned"]>0,
            sum(fit$peaks$power[-1])<=fit$peaks$power[1])
  if (case$a<=-.25) stopifnot(fit$peaks$tails["deep_contracted"]>0)
  stopifnot(fit$peaks$power["contracted"]>0)
  input <- tempfile()
  writeBin(as.double(c(fit$coefficients, fit$bounds, fit$logLik_supremum, x)), input)
  stopifnot(system2("python3", c("-B", "dev/research/fkml/local_check.py",
                               shQuote(input)))==0)
  unlink(input)
}
