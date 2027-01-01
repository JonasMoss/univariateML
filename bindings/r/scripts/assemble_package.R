# Wipe and rebuild univariateML-r/ from workspace sources.
#
# Run from bindings/r/ cwd, e.g. via `just assemble`.
#
# After this script, package/ contains hand-authored sources only.
# The codegen scripts, Rcpp::compileAttributes(), and roxygen2 layer
# generated files (ml00_metadata.R, ml02_wrappers.R, RcppExports.*,
# NAMESPACE, man/*.Rd) on top in subsequent regen steps.

PKG_DIR <- Sys.getenv("UMVL_PKG_DIR", "../../univariateML-r")

unlink(PKG_DIR, recursive = TRUE, force = TRUE)
dir.create(PKG_DIR, recursive = TRUE)

top_files <- c(
  "DESCRIPTION", "NAMESPACE", ".Rbuildignore", "LICENSE", "LICENSE.md",
  "README.md", "NEWS.md"
)
for (f in top_files) {
  if (file.exists(f)) {
    file.copy(f, PKG_DIR, overwrite = TRUE)
  }
}

for (d in c("R", "src", "tests", "data", "inst", "vignettes")) {
  if (dir.exists(d)) {
    file.copy(d, PKG_DIR, recursive = TRUE)
  }
}

# README.md references images at man/figures/. Roxygen2 owns
# man/*.Rd, but man/figures/ is hand-authored asset content; copy it
# into the freshly assembled package so the rendered README in the
# tarball still resolves its image links.
if (dir.exists(file.path("man", "figures"))) {
  dir.create(file.path(PKG_DIR, "man"), recursive = TRUE, showWarnings = FALSE)
  file.copy(
    file.path("man", "figures"), file.path(PKG_DIR, "man"),
    recursive = TRUE
  )
}

# Binding-neutral validation and fit results, shared with WebAssembly.
file.copy("../common", file.path(PKG_DIR, "src"), recursive = TRUE)
file.copy("scripts/common_fit.h", file.path(PKG_DIR, "src"))

# One folder per distribution: copy each distributions/<id>/adapter.cpp to
# src/dist_<id>.cpp and test.R to tests/testthat/test-dist-<id>.R.
dist_dir <- Sys.getenv(
  "UMVL_DOSSIER_DIR",
  "../../univariateML-cpp/include/cppunivariate/distributions"
)
binding_dist_dir <- Sys.getenv("UMVL_BINDINGS_DIR", "distributions")
for (folder in list.dirs(binding_dist_dir, full.names = TRUE, recursive = FALSE)) {
  id <- basename(folder)
  adapter <- file.path(folder, "adapter.cpp")
  if (file.exists(adapter)) {
    file.copy(adapter, file.path(PKG_DIR, "src", paste0("dist_", id, ".cpp")))
  }
  test <- file.path(folder, "test.R")
  if (file.exists(test)) {
    file.copy(test, file.path(PKG_DIR, "tests", "testthat", paste0("test-dist-", id, ".R")))
  }
}

# Private modifier kernels have no public family dossier or wrapper.
for (adapter in list.files("modifier-adapters",full.names=TRUE))
  file.copy(adapter,file.path(PKG_DIR,"src",paste0("modifier_",basename(adapter))))
for (test in list.files("modifier-tests",full.names=TRUE))
  file.copy(test,file.path(PKG_DIR,"tests","testthat",paste0("test-modifier-kernel-",basename(test))))

# Test data must have the intended bits on every platform.
source(file.path("scripts", "exact_literals.R"))
for (test in list.files(file.path(PKG_DIR, "tests", "testthat"), pattern = "\\.R$", full.names = TRUE))
  exact_literals(test)

# Test-only generated configuration inventory, for modifier refusal conformance.
dir.create(file.path(PKG_DIR,"tests","testthat","fixtures"), recursive=TRUE, showWarnings=FALSE)
file.copy("../../dev/validation/capabilities.csv",file.path(PKG_DIR,"tests","testthat","fixtures","capabilities.csv"),overwrite=TRUE)

# Keep every truth row, parsed exactly as in the R tests. Compress the
# tables together to stay below the source-archive size limit. The tables
# and other fixtures are test data only and are never installed.
truth <- list()
fixtures <- file.path(PKG_DIR, "tests", "testthat", "fixtures")
for (folder in list.dirs(dist_dir, full.names = TRUE, recursive = FALSE)) {
  id <- basename(folder)
  readme <- file.path(folder, "README.md")
  if (!file.exists(readme) || !file.exists(file.path(folder, "mle.hpp"))) next
  target <- file.path(fixtures, id)
  dir.create(target, recursive = TRUE, showWarnings = FALSE)
  lines <- readLines(readme, warn = FALSE, encoding = "UTF-8")
  marks <- which(trimws(lines) == "---")
  stopifnot(length(marks) >= 2L, marks[1L] == 1L)
  writeLines(lines[seq_len(marks[2L])], file.path(target, "README.md"))
  json <- list.files(folder, pattern = "\\.json$", full.names = TRUE)
  table <- file.path(folder, "truth.json")
  if (file.exists(table))
    truth[[id]] <- jsonlite::fromJSON(table, simplifyVector = FALSE)
  file.copy(setdiff(json, table), target)
}

modifier_dir <- "../../univariateML-cpp/tests/modifiers/fixtures"
for (folder in list.dirs(modifier_dir, full.names = TRUE, recursive = FALSE)) {
  id <- basename(folder)
  target <- file.path(fixtures, "modifiers", id)
  dir.create(target, recursive = TRUE, showWarnings = FALSE)
  truth[[paste0("modifier/", id)]] <- jsonlite::fromJSON(
    file.path(folder, "truth.json"), simplifyVector = FALSE)
  file.copy(file.path(folder, c("README.md", "golden.json")), target)
}
saveRDS(truth, file.path(fixtures, "truth.rds"), version = 2, compress = "xz")

source(file.path("scripts", "codegen_dpqr.R"))

source(file.path("scripts", "unity_build.R"))
configure_unity_build(PKG_DIR)

invisible(NULL)
