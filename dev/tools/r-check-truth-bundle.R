# Compare the actual contents of a generated or unpacked source package
# with the canonical family and modifier tables. Run from the repository root.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
fixtures <- file.path(args[[1L]], "tests", "testthat", "fixtures")
tables <- readRDS(file.path(fixtures, "truth.rds"))
files <- function(path, prefix = "") {
  paths <- Sys.glob(file.path(path, "*", "truth.json"))
  setNames(paths, paste0(prefix, basename(dirname(paths))))
}
sources <- c(files("univariateML-cpp/include/cppunivariate/distributions"),
             files("univariateML-cpp/tests/modifiers/fixtures", "modifier/"))
stopifnot(length(sources) > 0L, !anyDuplicated(names(tables)),
          setequal(names(tables), names(sources)))
for (id in names(sources)) {
  source_table <- jsonlite::fromJSON(sources[[id]], simplifyVector = FALSE)
  if (!identical(tables[[id]], source_table))
    stop("Packaged truth table differs from source for ", id)
}
message(length(sources), " packaged truth tables match canonical JSON")
