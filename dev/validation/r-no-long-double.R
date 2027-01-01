# Run R tests with the number parser of an R without long double (arm64 macOS).
# From the repository root, after `just regen`, on x86-64 Linux:
#   Rscript dev/validation/r-no-long-double.R [test file ...]
# Without arguments it runs every test file of univariateML-r. Arguments can be
# the sources under bindings/r/, whose decimals have not been made exact.
root <- normalizePath(".")
build <- tempfile("parser")
dir.create(build)
file.copy(file.path(root, "dev/validation/r-no-long-double.c"), file.path(build, "parser.c"))
library_file <- file.path(build, paste0("parser", .Platform$dynlib.ext))
stopifnot(system2(file.path(R.home("bin"), "R"),
                  c("CMD", "SHLIB", "-o", library_file, file.path(build, "parser.c")), stdout = FALSE) == 0L)
files <- commandArgs(TRUE)
if (!length(files)) files <- list.files("univariateML-r/tests/testthat", "^test.*[.]R$", full.names = TRUE)
files <- normalizePath(files)
# The sources need the helpers and fixtures of the assembled tests.
folder <- file.path(build, "tests")
dir.create(folder)
assembled <- list.files("univariateML-r/tests/testthat", full.names = TRUE)
invisible(file.symlink(normalizePath(assembled[!grepl("^test", basename(assembled))]),
                       file.path(folder, basename(assembled[!grepl("^test", basename(assembled))]))))
if (!nzchar(Sys.getenv("UMVL_DISTRIBUTIONS_DIR")))
  Sys.setenv(UMVL_DISTRIBUTIONS_DIR = file.path(root, "univariateML-cpp/include/cppunivariate/distributions"))
suppressMessages(pkgload::load_all("univariateML-r", compile = FALSE, quiet = TRUE))
dyn.load(library_file)
invisible(.C("no_long_double"))
stopifnot(as.numeric("9e307") != 0x1.005419221015dp+1023) # the parser is in place
bad <- 0
for (file in files) {
  copy <- file.path(folder, "test-current.R")
  file.copy(file, copy, overwrite = TRUE)
  result <- as.data.frame(testthat::test_file(copy, reporter = "silent", package = "univariateML",
                                              load_package = "none"))
  failed <- sum(result$failed) + sum(result$error)
  bad <- bad + failed
  cat(basename(dirname(file)), basename(file), sum(result$nb), "checks,", failed, "failed\n")
}
quit(status = as.integer(bad > 0))
