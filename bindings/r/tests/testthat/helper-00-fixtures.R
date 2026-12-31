# Resolve once before the existing fixture consumers, including truth tests.
# An explicit dossier override continues to support repository development.
if (!nzchar(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"))) {
  Sys.setenv(UMVL_DISTRIBUTIONS_DIR = normalizePath(testthat::test_path("fixtures"),
                                                 mustWork = TRUE))
}

# Load once per worker. A checkout override still reads canonical JSON.
umvl_truth <- local({
  tables <- NULL
  function(id, directory = testthat::test_path("fixtures")) {
    bundle <- file.path(directory, "truth.rds")
    if (!file.exists(bundle)) {
      return(jsonlite::fromJSON(file.path(directory, id, "truth.json"),
                                simplifyVector = FALSE))
    }
    if (is.null(tables)) tables <<- readRDS(bundle)
    if (is.null(tables[[id]])) stop("Missing truth table for ", id)
    tables[[id]]
  }
})
