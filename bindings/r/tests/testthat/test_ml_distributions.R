quiet <- function(e) suppressWarnings(e)
ids <- umvl_filter_families(names(ml_distributions))
fixed_model <- function(id, values, ...)
  do.call(paste0("ml", id), c(values, list(...)))
simulated <- function(id) {
  meta <- univariateML_metadata[[paste0("ml", id)]]
  stats::setNames(as.list(meta$simulate), meta$names)
}
# Points inside, at and beyond the support.
evaluation_points <- function(model, type, support) {
  x <- quiet(qml(c(0.01, 0.3, 0.7, 0.99), model))
  if (type == "discrete") x <- round(x)
  ends <- support[is.finite(support)]
  unique(c(x[is.finite(x)], ends, ends - 1, ends + 1))
}

test_that("every family has a complete entry", {
  expect_identical(names(ml_distributions), univariateML_models)
  for (id in names(ml_distributions)) {
    entry <- ml_distributions[[id]]
    meta <- univariateML_metadata[[paste0("ml", id)]]
    expect_identical(names(entry), c("name", "type", "parameters", "required", "default", "can_fit",
                                     "d", "p", "q", "r", "support", "support_parameters"), info = id)
    expect_identical(entry$type, if (meta$support$type == "Z") "discrete" else "continuous", info = id)
    expect_identical(entry$parameters, meta$names, info = id)
    k <- length(meta$names) + 1L
    for (type in c("d", "p", "q", "r"))
      expect_identical(names(formals(entry[[type]]))[seq_len(k)][-1L], meta$names, info = paste(id, type))
    expect_identical(names(formals(entry$d))[k + 1L], "log", info = id)
    expect_identical(names(formals(entry$q))[k + 1:2], c("lower.tail", "log.p"), info = id)
    # Downstream packages evaluate this expression.
    expect_identical(eval(parse(text = meta$density)), entry$d, info = id)
  }
})

test_that("unknown names and fields are errors", {
  expect_error(ml_distributions$gama, "Unknown distribution `gama`")
  expect_error(ml_distributions[["gam"]], "Unknown distribution")
  expect_error(ml_distributions$gamma$dens, "Unknown field")
  expect_output(print(ml_distributions), "zipfmand")
  expect_output(print(ml_distributions$gpd), "depends on the parameters")
})

test_that("functions agree with fixed models and their supports", {
  for (id in ids) {
    entry <- ml_distributions[[id]]
    values <- simulated(id)
    model <- do.call(paste0("ml", id), values)
    support <- do.call(entry$support, values)
    call <- function(type, first, ...) quiet(do.call(entry[[type]], c(list(first), values, list(...))))
    x <- evaluation_points(model, entry$type, support)
    u <- c(0, 0.2, 0.5, 1)
    for (log in c(FALSE, TRUE)) {
      expect_identical(call("d", x, log = log), quiet(dml(x, model, log = log)), info = id)
      for (lower in c(FALSE, TRUE)) {
        expect_identical(call("p", x, lower.tail = lower, log.p = log),
                         quiet(pml(x, model, lower.tail = lower, log.p = log)), info = id)
        p <- if (log) log(u) else u
        expect_identical(call("q", p, lower.tail = lower, log.p = log),
                         quiet(qml(p, model, lower.tail = lower, log.p = log)), info = id)
      }
    }
    expect_identical(call("q", c(0, 1)), support, info = id)
    expect_true(all(call("d", x[x < support[1L] | x > support[2L]]) == 0), info = id)
    set.seed(1); draws <- call("r", 5)
    set.seed(1); expect_identical(draws, quiet(rml(5, model)), info = id)
    expect_true(all(draws >= support[1L] & draws <= support[2L]), info = id)
    if (!length(entry$support_parameters)) expect_identical(entry$support(), support, info = id)
    else expect_error(entry$support(), "depends on the parameters", info = id)
  }
})

test_that("parameters recycle like separate scalar calls", {
  for (id in ids) {
    entry <- ml_distributions[[id]]
    values <- simulated(id)
    model <- do.call(paste0("ml", id), values)
    support <- do.call(entry$support, values)
    x <- evaluation_points(model, entry$type, support)
    other <- univariateML_metadata[[paste0("ml", id)]]$names
    # Repeating the coefficients takes the vector path; the second setting is invalid.
    repeated <- lapply(values, function(v) c(v, v))
    expect_identical(quiet(do.call(entry$d, c(list(rep(x, each = 2L)), repeated))),
                     rep(quiet(do.call(entry$d, c(list(x), values))), each = 2L), info = id)
    missing <- values
    missing[[1L]] <- c(values[[1L]], NA)
    got <- quiet(do.call(entry$p, c(list(rep(x[1L], 2L)), missing)))
    expect_identical(is.na(got), c(FALSE, TRUE), info = id)
  }
  gpd <- ml_distributions$gpd
  xi <- c(-0.5, -0.25, 0.1)
  expect_identical(gpd$d(c(2, 4, 1), 0, 1, xi),
                   mapply(function(x, xi) gpd$d(x, 0, 1, xi), c(2, 4, 1), xi))
  expect_identical(gpd$q(1, 0, 1, xi), c(2, 4, Inf))
  expect_identical(ml_distributions$unif$p(c(0, 3), min = 0, max = 2:3), c(0, 1))
})

test_that("arguments behave as in stats", {
  m <- matrix(1:4, 2, dimnames = list(c("a", "b"), NULL))
  expect_identical(dimnames(ml_distributions$gumbel$d(m, 0, 1)), dimnames(m))
  expect_identical(names(ml_distributions$gpd$p(c(a = 1, b = 2), 0, 1, 0)), c("a", "b"))
  expect_error(ml_distributions$gamma$d(1, shape = 2), "scale")
  expect_error(ml_distributions$gamma$d("1", 2, 1), "Non-numeric")
  expect_warning(value <- ml_distributions$gpd$d(c(-1, 0, 1), 0, -1, 0), "NaN")
  expect_true(all(is.nan(value)))
  expect_warning(value <- ml_distributions$gpd$support(0, -1, 0), "NaN")
  expect_true(all(is.nan(value)))
  expect_warning(value <- ml_distributions$gumbel$r(3, 0, numeric()), "NA")
  expect_identical(value, rep(NA_real_, 3))
  expect_identical(ml_distributions$gumbel$d(numeric(), 0, 1), numeric())
  expect_error(ml_distributions$gamma$support(1:2, 1), "one value")
})

test_that("degenerate lattice laws have one-point supports", {
  D <- ml_distributions
  expect_identical(D$pois$support(0), c(0, 0))
  expect_identical(D$binom$support(5, 0), c(0, 0))
  expect_identical(D$binom$support(5, 1), c(5, 5))
  # Quantiles at probabilities 0 and 1 follow stats.
  expect_identical(D$binom$q(c(0, 1), 5, 0), stats::qbinom(c(0, 1), 5, 0))
  expect_identical(D$binom$q(c(0, 1), 5, 1), stats::qbinom(c(0, 1), 5, 1))
  expect_identical(D$cmb$support(5, 1, 1), c(5, 5))
  expect_identical(D$nbinom$support(3, 1), c(0, 0))
  expect_identical(D$pois$support(1e-20), c(0, Inf))
  expect_identical(D$pois$support(2, zero = "modified", p0 = 1), c(0, 0))
  expect_identical(D$pois$support(2, zero = "modified", p0 = 0), c(1, Inf))
  expect_identical(D$pois$support(2, zero = "inflated", pi = 1), c(0, 0))
  expect_identical(D$binom$support(1, 0.5, zero = "truncated"), c(1, 1))
})

test_that("modified distributions agree with fixed modified models", {
  cases <- list(
    list("pois", list(lambda = 2), list(zero = "truncated")),
    list("pois", list(lambda = 2), list(zero = "modified", p0 = 0.3)),
    list("pois", list(lambda = 2), list(zero = "inflated", pi = 0.3)),
    list("binom", list(size = 6, prob = 0.3), list(zero = "inflated", pi = 0.2)),
    list("nbinom", list(size = 2, prob = 0.3), list(zero = "modified", p0 = 0.2)),
    list("geom", list(prob = 0.3), list(zero = "inflated", pi = 0.2)),
    list("lgser", list(theta = 0.4), list(zero = "modified", p0 = 0.2)),
    list("pois", list(lambda = 2), list(truncate = c(1, 5))),
    list("pois", list(lambda = 2), list(truncate = c(2.5, Inf))),
    list("binom", list(size = 6, prob = 0.3), list(truncate = c(-1, 4))),
    list("nbinom", list(size = 2, prob = 0.3), list(truncate = c(2, 9))),
    list("geom", list(prob = 0.3), list(truncate = c(2, 9))),
    list("zeta", list(s = 0.5), list(truncate = c(1, 20))),
    list("norm", list(mean = 0, sd = 1), list(truncate = c(-1, 2))),
    list("norm", list(mean = 0, sd = 1), list(truncate = c(1, Inf))))
  for (case in cases) {
    info <- paste(case[[1L]], deparse(case[[3L]]))
    entry <- ml_distributions[[case[[1L]]]]
    args <- c(case[[2L]], case[[3L]])
    model <- do.call(paste0("ml", case[[1L]]), args)
    call <- function(type, first, ...) do.call(entry[[type]], c(list(first), args, list(...)))
    x <- -1:8
    u <- c(0, 0.2, 0.9, 1)
    expect_identical(call("d", x), dml(x, model), info = info)
    expect_identical(call("p", x, log.p = TRUE), pml(x, model, log.p = TRUE), info = info)
    expect_identical(call("q", u, lower.tail = FALSE), qml(u, model, lower.tail = FALSE), info = info)
    support <- do.call(entry$support, args)
    expect_identical(call("q", c(0, 1)), support, info = info)
    set.seed(1); draws <- call("r", 20)
    set.seed(1); expect_identical(draws, rml(20, model), info = info)
    expect_true(all(draws >= support[1L] & draws <= support[2L]), info = info)
    if (entry$type == "discrete" && all(is.finite(support)))
      expect_equal(sum(call("d", seq(support[1L], support[2L]))), 1, tolerance = 1e-12, info = info)
  }
  lambda <- c(1, 2, 3)
  expect_identical(ml_distributions$pois$d(1:3, lambda, zero = "truncated"),
                   mapply(function(x, l) ml_distributions$pois$d(x, l, zero = "truncated"), 1:3, lambda))
  expect_warning(value <- ml_distributions$pois$d(1, c(-1, NA, 2), zero = "truncated"), "NaN")
  expect_identical(is.nan(value), c(TRUE, FALSE, FALSE))
  expect_identical(is.na(value), c(TRUE, TRUE, FALSE))
})

test_that("unsupported modifications stop", {
  D <- ml_distributions
  expect_error(D$gamma$d(3, 2, 1, truncate = c(2, 5)), "not implemented")
  expect_error(D$pois$d(1, 2, zero = "truncated", truncate = c(0, 3)), "not implemented")
  expect_error(D$pois$d(1, 2, zero = "inflated"), "needs `pi`")
  expect_error(D$pois$d(1, 2, pi = 0.2), "not used")
  expect_error(D$norm$d(1, 0, 1, truncate = c(0, NA)), "closed window")
  expect_error(D$pois$d(1, 2, truncate = c(1.2, 1.8)), "probability")
})

test_that("default and support_parameters describe the families", {
  off <- names(Filter(function(d) !d$default, ml_distributions))
  expect_setequal(off, c("ferguson", "sinexp", "ssqnorm"))
  expect_identical(ml_distributions$fatigue$support_parameters, "mu")
  expect_identical(ml_distributions$gpd$support_parameters, c("mu", "sigma", "xi"))
  expect_identical(ml_distributions$gamma$support_parameters, character())
  # Only the named parameters may move an end.
  for (id in ids) {
    entry <- ml_distributions[[id]]
    values <- simulated(id)
    before <- do.call(entry$support, values)
    for (p in setdiff(entry$parameters, entry$support_parameters)) {
      moved <- values
      moved[[p]] <- if (moved[[p]] == 0) 0.01 else moved[[p]] * 1.01
      after <- quiet(do.call(entry$support, moved))
      if (!anyNA(after)) expect_identical(after, before, info = paste(id, p))
    }
  }
})

test_that("can_fit checks its argument", {
  gk <- ml_distributions$gk
  expect_false(gk$can_fit())
  expect_false(gk$can_fit("g"))
  expect_true(gk$can_fit("k"))
  expect_true(gk$can_fit(c("k", "g", "k")))
  expect_error(gk$can_fit("kappa"), "Unknown parameter `kappa`", fixed = TRUE)
  expect_error(gk$can_fit(1), "character vector")
  expect_error(gk$can_fit(NA_character_), "character vector")
})

# The structural hold sweep checks every FALSE. This checks every TRUE: some
# sample must have a fit, so a missing dossier exception is an error.
test_that("can_fit is TRUE only where some sample has a fit", {
  skip_unless_tier("dev")
  for (id in ids) {
    entry <- ml_distributions[[id]]
    values <- simulated(id)
    for (mask in seq_len(2^length(values)) - 1) {
      hold <- entry$parameters[bitwAnd(mask, 2^(seq_along(values) - 1)) > 0]
      if (!entry$can_fit(hold)) next
      free <- setdiff(entry$required, hold)
      args <- c(values[hold], stats::setNames(vector("list", length(free)), free))
      fits <- function(x, args) tryCatch({
        quiet(do.call(paste0("ml", id), c(list(x), args)))
        TRUE
      }, univariateML_stop = function(e) FALSE)
      found <- FALSE
      for (seed in 101:108) {
        set.seed(seed)
        found <- fits(quiet(do.call(entry$r, c(list(50), values))), args)
        if (found) break
      }
      # A few fits exist only for constant samples, here with the uniform gpd.
      if (!found) {
        if ("xi" %in% hold) args$xi <- -1
        found <- fits(if (entry$type == "discrete") c(0, 0, 0) else c(0.5, 0.5, 0.5), args)
      }
      expect_true(found, info = paste(id, paste(hold, collapse = "+")))
    }
  }
})
