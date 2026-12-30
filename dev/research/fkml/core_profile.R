# Rscript dev/research/fkml/core_profile.R [workers] [oracle|all|quick]
# Exercise the library directly, without the standalone exclusion process.
source("dev/research/fkml/fkml.R")
args <- commandArgs(TRUE)
workers <- if (length(args)) as.integer(args[1]) else 1L
mode <- if (length(args)>1L) args[2] else "quick"
stopifnot(workers>0L, mode %in% c("oracle","all","quick"))
reps <- 4L
source("dev/research/fkml/shape_cases.R")
exe <- tempfile()
stopifnot(system2("c++",c("-std=c++17","-IunivariateML-cpp/include","-O3","-ffp-contract=off",
                        "-Wall","-Wextra","-Werror","dev/research/fkml/core_profile.cpp",
                        "-o",shQuote(exe)))==0)
run <- function(x,budget) {
  input <- paste(length(x),as.integer(budget),paste(sprintf("%.17g",x),collapse=" "))
  line <- system2(exe, input=input, stdout=TRUE)
  stopifnot(length(line)==1L, is.null(attr(line,"status")))
  fields <- strsplit(line, " ",fixed=TRUE)[[1L]]
  stopifnot(length(fields)==21)
  z <- as.double(fields[-1])
  stopifnot(z[1]<=budget, z[2]<=z[1])
  list(status=fields[1], used=z[1], nodes=z[2], retried=z[3], proof=z[4:17], ll=z[18], global=z[19:20])
}
if (mode=="quick") {
  set.seed(114)
  x <- rnorm(30)
  fit <- run(x,100000)
  stopifnot(fit$status=="certified", fit$nodes>0, abs(fit$ll+44.5238002258195)<1e-9)
  short <- run(x,fit$used-1)
  stopifnot(short$status=="budget", short$used==fit$used-1,
            short$nodes==fit$nodes-1, identical(short$proof,fit$proof),
            identical(fit$proof[13:14],fit$global), all(is.finite(short$global)),
            short$global[1]<=fit$global[1], short$global[2]>=fit$global[2])
  cat("Profile exclusion and one-short budget passed in",fit$used,"evaluations\n")
} else {
  run_case <- function(i) {
    case <- grid[i,]
    seed <- 81000L+i
    set.seed(seed)
    x <- draw[[case$family]](case$n)
    fit <- run(x,128000L)
    ok <- fit$status %in% c("certified","exact_uniform")
    if (fit$status=="certified" && fit$nodes>0) {
      v <- fit$proof
      stopifnot(all(is.finite(v)), all(v[5:8]<=v[9:12]), v[13]<=v[14],
                identical(fit$global,v[13:14]))
      unit <- pmax(c(v[6],v[6],1,1),v[5:8],-v[9:12])
      stopifnot(all(abs(v[1:4]-v[5:8])<=1e-10*unit),
                all(abs(v[1:4]-v[9:12])<=1e-10*unit),
                all(abs(v[13:14]-fit$ll)<=1e-10*max(1,abs(fit$ll))))
      if (i %in% oracle_cases) {
        input <- tempfile()
        on.exit(unlink(input))
        writeBin(as.double(c(v,x)), input)
        script <- if (any(v[3:4]==1)) "contact_check.py" else "local_check.py"
        out <- system2("python3", c("-B",paste0("dev/research/fkml/",script),shQuote(input)),
                       stdout=TRUE)
        stopifnot(is.null(attr(out,"status")))
        message(seed, " ", paste(out,collapse=" "))
      }
    } else if (i %in% oracle_cases) ok <- FALSE
    message(seed," ",fit$status," ",fit$used," ",fit$nodes," ",fit$retried)
    data.frame(seed,family=case$family,n=case$n,status=fit$status,checks=fit$used,
               nodes=fit$nodes,retried=fit$retried,ok)
  }
  ids <- if (mode=="oracle") oracle_cases else c(oracle_cases,setdiff(seq_len(nrow(grid)),oracle_cases))
  rows <- parallel::mclapply(ids,run_case,mc.cores=workers,mc.preschedule=FALSE)
  stopifnot(all(vapply(rows,is.data.frame,logical(1))))
  results <- do.call(rbind,rows)
  write.csv(results,stdout(),row.names=FALSE)
  stopifnot(all(results$ok))
}
