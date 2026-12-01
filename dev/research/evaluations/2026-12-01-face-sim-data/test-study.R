# Check the study's outputs and run existing family tests on the installed copy.
.libPaths(c(normalizePath("build/face-lib"), .libPaths()))
library(univariateML)
args <- commandArgs(TRUE)
data_dir <- args[1]
summary <- read.csv(file.path(data_dir, "summary.csv"))
failures <- read.csv(file.path(data_dir, "failures.csv"))
signs <- read.csv(file.path(data_dir, "exact-student-signs.csv"))
diagnostics <- read.csv(file.path(data_dir, "diagnostics.csv"))
wrong <- subset(diagnostics, family %in% c("lst", "std") & outcome == "escape" & !face)
stopifnot(identical(sort(unique(wrong$seed)), sort(signs$seed)), all(signs$sign == 1))
stopifnot(nrow(summary) == 23, all(summary$B == 3000),
          all(summary$escapes + summary$estimates + summary$other_escape + summary$failures == summary$B),
          all(summary$mcse < 0.01),
          sum(summary$failures) == nrow(failures),
          all(summary$local_face[summary$family == "nbinom"] ==
                summary$escapes[summary$family == "nbinom"]),
          all(mlnbinom(c(0, 0, 0))[["size"]] == 0),
          isTRUE(all.equal(pmax(qnorm(c(.90, .95, .99)), 0)^2,
                           qchisq(c(.8, .9, .98), 1))))
Sys.setenv(UMVL_TEST_TIER = "dev",
           UMVL_DISTRIBUTIONS_DIR = normalizePath("univariateML-cpp/include/cppunivariate/distributions"),
           TESTTHAT_CPUS = "1")
testthat::test_dir("univariateML-r/tests/testthat", filter = "^dist-(nbinom|lst|std)$",
                   package = "univariateML", load_package = "installed",
                   stop_on_failure = TRUE)
