# Check that run_local_tests() stops for every kind of failure, serial and
# parallel. Run from the repository root: just test-runner-check
source("bindings/r/scripts/run_local_tests.R")
outcome <- function(lines, parallel) {
  package <- tempfile("runner")
  tests <- file.path(package, "tests", "testthat")
  dir.create(tests, recursive = TRUE)
  on.exit(unlink(package, recursive = TRUE))
  writeLines(c("Package: runner", "Version: 0.0.1", "Title: Runner Check", "Description: Test fixture.",
               "License: MIT", "Encoding: UTF-8", "Config/testthat/edition: 3",
               if (parallel) "Config/testthat/parallel: true"), file.path(package, "DESCRIPTION"))
  writeLines("", file.path(package, "NAMESPACE"))
  writeLines(lines, file.path(tests, "test-a.R"))
  writeLines("test_that(\"passes\", expect_true(TRUE))", file.path(tests, "test-b.R"))
  capture.output(result <- tryCatch({
    suppressMessages(run_local_tests(package))
    "pass"
  }, error = function(e) "stop"))
  result
}
cases <- list(
  pass = c("expect_equal(1, 1)", "test_that(\"ok\", expect_equal(1, 1))"),
  stop = "expect_equal(1, 2)",
  stop = c("expect_equal(1, 2)", "test_that(\"ok\", expect_equal(1, 1))"),
  stop = "test_that(\"bad\", expect_equal(1, 2))",
  stop = "stop(\"broken file\")")
Sys.setenv(TESTTHAT_CPUS = "2")
for (parallel in c(FALSE, TRUE)) for (i in seq_along(cases)) {
  got <- outcome(cases[[i]], parallel)
  if (got != names(cases)[i]) stop("case ", i, if (parallel) " parallel" else " serial", ": expected ", names(cases)[i], ", got ", got)
}
cat("Test runner check: ", 2L * length(cases), " cases agree\n", sep = "")
