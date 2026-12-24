# testthat::test_local() that also stops for failures outside test_that().
# testthat leaves those out of its results object, so stop_on_failure misses
# them. The progress reporter counts them.
run_local_tests <- function(path, filter = NULL, ...) {
  reporter <- testthat::ParallelProgressReporter$new()
  results <- testthat::test_local(path, filter = filter, reporter = reporter, stop_on_failure = TRUE, ...)
  if (reporter$n_fail > 0L) stop("Test failures outside test_that(): ", reporter$n_fail, call. = FALSE)
  invisible(results)
}
