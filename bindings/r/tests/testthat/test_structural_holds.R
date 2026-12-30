# Exercise the public wrappers with explicit NULL for every free coefficient.
# The frozen data supply inputs only. The dossier supplies the expected outcome.
test_that("structural hold exceptions reach the right public stop", {
  root <- Sys.getenv("UMVL_DISTRIBUTIONS_DIR")
  for (id in umvl_filter_families(names(univariateML_metadata))) {
    meta <- univariateML_metadata[[id]]
    if (!length(meta$holds)) next
    g <- jsonlite::fromJSON(file.path(root, sub("^ml", "", id), "golden.json"))
    for (rule in meta$holds) {
      held <- unlist(rule$held)
      label <- paste(id, paste(held, collapse = "+"))
      args <- setNames(vector("list", length(meta$names)), meta$names)
      if (length(held)) args[held] <- g$estimates[held]
      call_fit <- function(x) tryCatch(do.call(get(id), c(list(x = x), args)), error = identity)
      kind <- switch(rule$status, "no-mle" = "nomle", "not-implemented" = "unsupported")
      valid <- list(golden = g$data, ties = rep(range(g$data), 2L),
                    constant = rep(g$data[1L], 3L))
      for (sample in names(valid)) {
        info <- paste(label, sample)
        err <- call_fit(valid[[sample]])
        expect_identical(class(err)[1], paste0("univariateML_", kind), info = info)
        expect_identical(err$kind, kind, info = info)
        expect_identical(err$reason, if (kind == "nomle") "unbounded" else "unsupported", info = info)
        expect_true(nzchar(conditionMessage(err)), info = info)
      }
      invalid <- list(empty = numeric(), nonfinite = c(g$data[1L], Inf))
      for (sample in names(invalid)) {
        info <- paste(label, sample)
        bad <- call_fit(invalid[[sample]])
        expect_identical(class(bad)[1], "univariateML_invalid", info = info)
        expect_identical(bad$kind, "invalid", info = info)
        expect_identical(bad$reason, "invalid-input", info = info)
      }
    }
  }
})

test_that("endpoint decisions validate the sample and held values first", {
  expect_error(mlfatigue(c(-2, -2, 1), mu = NULL), class = "univariateML_nomle")
  expect_error(mlfatigue(c(1, 2), FALSE, NULL, alpha = 1), class = "univariateML_unsupported")
  expect_error(mlfatigue(c(1, 2), mu = NULL, beta = 0), class = "univariateML_invalid")
  expect_error(mlgenbeta(c(1, 2, 2), scale = NULL, shape1 = 1), class = "univariateML_nomle")
  expect_error(mlgenbeta(c(0, 1), scale = NULL), class = "univariateML_invalid")
  expect_error(mlgenbeta(c(1, 2), scale = NULL, shape3 = -1), class = "univariateML_invalid")
  expect_error(mlgenbeta(c(1, 2), scale = NaN), class = "univariateML_invalid")
  expect_error(mlpareto2(c(1, Inf), min = NULL), class = "univariateML_invalid")
  expect_error(mlpareto3(c(1, 2), min = NULL, scale = -1), class = "univariateML_invalid")
  expect_error(mlfpareto(c(1, 2), min = NULL, shape1 = -1), class = "univariateML_invalid")
  expect_s3_class(mlfatigue(c(1, 2, 3), mu = 0), "univariateML")
  expect_s3_class(mlgenbeta(c(.2, .4, .7), scale = 1, shape1 = 1, shape3 = 1), "univariateML")
})
