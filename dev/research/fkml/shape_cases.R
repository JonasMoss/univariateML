# Shared paired stress cases. Source fkml.R first and set reps.
draw <- list(normal=rnorm, logistic=rlogis, half=function(n) rfkml(n,a=.5,b=.5),
             skew=function(n) rfkml(n,a=.15,b=.8), edge=function(n) rfkml(n,a=1,b=.4),
             negative=function(n) rfkml(n,a=-.15,b=-.15),
             mixed=function(n) rfkml(n,a=.25,b=-.35),
             deep=function(n) rfkml(n,a=-.7,b=.1),
             uniform=runif, mixture=function(n) rnorm(n, sample(c(-2,2),n,TRUE)))
grid <- expand.grid(family=names(draw), n=c(12L,30L,80L), rep=seq_len(reps),
                    stringsAsFactors=FALSE)
oracle_cases <- c(18,28,38,48,53,54,58,71,87,88,90,104,113,118)
