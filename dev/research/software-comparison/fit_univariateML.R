# This repository's fits, checked against truth.py. Usage: Rscript fit_univariateML.R samples.csv out.csv lib
a <- commandArgs(TRUE)
library(univariateML, lib.loc = a[3])
S <- read.csv(a[1], stringsAsFactors = FALSE)
fam <- list(
  gamma = list(mlgamma, function(p) c(p[["shape"]], p[["scale"]])),
  weibull = list(mlweibull, function(p) c(p[["shape"]], p[["scale"]])),
  lnorm = list(mllnorm, function(p) c(p[["meanlog"]], p[["sdlog"]])),
  logis = list(mllogis, function(p) c(p[["location"]], p[["scale"]])),
  cauchy = list(mlcauchy, function(p) c(p[["location"]], p[["scale"]])),
  t = list(mllst, function(p) c(p[["df"]], p[["mu"]], p[["sigma"]])),
  beta = list(mlbeta, function(p) c(p[["shape1"]], p[["shape2"]])),
  nbinom = list(mlnbinom, function(p) c(p[["size"]], p[["size"]] * (1 - p[["prob"]]) / p[["prob"]])),
  lomax = list(mllomax, function(p) c(p[["kappa"]], 1 / p[["lambda"]])))
out <- lapply(seq_len(nrow(S)), function(i) {
  x <- as.numeric(strsplit(S$x[i], " ")[[1]])
  w <- character(); e <- ""; f <- fam[[S$family[i]]]
  r <- withCallingHandlers(tryCatch(f[[1]](x), error = function(z) { e <<- conditionMessage(z); NULL }),
    warning = function(z) { w <<- c(w, conditionMessage(z)); invokeRestart("muffleWarning") })
  data.frame(case = S$case[i], tool = "univariateML",
             par = if (is.null(r)) "" else paste(sprintf("%a", f[[2]](r)), collapse = " "),
             warning = paste(unique(w), collapse = " | "), error = gsub("\\s+", " ", e))
})
write.csv(do.call(rbind, out), a[2], row.names = FALSE)
