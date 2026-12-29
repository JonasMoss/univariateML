regularity <- getFromNamespace("ml_regularity", "univariateML")
metadata <- getFromNamespace("univariateML_metadata", "univariateML")

affected <- function(fit, parm = names(fit)) {
  sort(unique(as.character(unlist(lapply(regularity(fit, parm)$failures, `[[`, "coefficients")))))
}

# A fit at chosen coefficients. The check needs no data.
at <- function(id, coefficients, held = character(), restricted = NULL) {
  suppressWarnings(getFromNamespace("univariateML_construct", "univariateML")(
    unlist(coefficients), paste0("ml", id), list(logLik = 0, n = 10), fixed = held, restricted = restricted))
}

regularity_warnings <- function(expr) {
  seen <- list()
  withCallingHandlers(expr, univariateML_regularity = function(w) {
    seen[[length(seen) + 1L]] <<- w
    invokeRestart("muffleWarning")
  })
  seen
}

test_that("every family states where regularity fails", {
  # A new family fails here until its README has a `regularity` field.
  for (name in names(metadata)) {
    records <- metadata[[name]][["regularity"]]
    expect_true(is.list(records), info = name)
    # The simulation values are an interior point. Every predicate must evaluate there.
    fit <- at(substring(name, 3L), metadata[[name]]$simulate)
    expect_true(regularity(fit)$settled, info = name)
    expect_length(regularity(fit, character())$failures, 0L)
    expect_length(regularity(at(substring(name, 3L), metadata[[name]]$simulate, names(fit)))$failures, 0L)
  }
})

test_that("default golden fits warn only for documented irregular families", {
  root <- Sys.getenv("UMVL_DISTRIBUTIONS_DIR")
  skip_if(!nzchar(root), "no distribution goldens")
  irregular <- list(
    binom = "size", dlaplace = "location", dunif = c("max", "min"), hnorm = "mu", hyper = "m",
    nhyper = "m", pareto = "b", power = "alpha", triang = c("a", "b"), unif = c("max", "min"))
  for (id in umvl_filter_families(sub("^ml", "", names(metadata)))) {
    g <- jsonlite::fromJSON(file.path(root, id, "golden.json"))
    fit <- suppressWarnings(do.call(getFromNamespace(paste0("ml", id), "univariateML"),
                                    c(list(as.numeric(g$data)), golden_fit_args(id))))
    expected <- if (is.null(irregular[[id]])) character() else irregular[[id]]
    expect_identical(affected(fit), expected, info = id)
  }
})

test_that("documented regimes depend on the values and the holds", {
  check <- function(id, coefficients, held, expected) {
    expect_identical(affected(at(id, coefficients, held)), sort(expected),
                     info = paste(id, deparse(coefficients), "held", paste(held, collapse = ",")))
  }
  none <- character()
  check("ferguson", list(theta = 1), none, "theta")
  check("ferguson", list(theta = .8), "theta", none)
  for (shape in c(.625, .75, .75 + .Machine$double.eps)) {
    v <- list(lambda = shape, alpha = 2, beta = 0, mu = 0)
    check("vg", v, c("lambda", "alpha", "beta"), if (shape <= .75) "mu" else none)
    check("vg", v, c("lambda", "mu"), none)
  }
  # Free positive-density endpoints. Holding the endpoint restores regularity.
  for (case in list(list("pareto", list(a = 2, b = 1), "b"), list("power", list(alpha = 1, beta = 2), "alpha"),
                    list("hnorm", list(mu = 0, sigma = 1), "mu"), list("hcauchy", list(mu = 0, sigma = 1), "mu"),
                    list("ht", list(mu = 0, nu = 3, sigma = 1), "mu"),
                    list("pareto2", list(shape = 2, scale = 1, min = 0), "min"))) {
    check(case[[1]], case[[2]], none, case[[3]])
    check(case[[1]], case[[2]], case[[3]], none)
  }
  check("unif", list(min = 0, max = 1), none, c("min", "max"))
  check("unif", list(min = 0, max = 1), "min", "max")
  # Endpoints whose density vanishes, by edge exponent.
  for (shape in c(1, 1.5, 2)) {
    check("pareto3", list(shape = shape, scale = 1, min = 0), "shape", "min")
    check("pareto4", list(shape1 = 1, shape2 = shape, scale = 1, min = 0), c("shape1", "shape2"), "min")
    check("fpareto", list(shape1 = 1, shape2 = shape / 2, shape3 = 2, scale = 1, min = 0), c("shape2", "shape3"), "min")
    check("nsbeta", list(shape1 = shape, shape2 = 3, min = 0, max = 1), c("shape1", "shape2"), "min")
    check("nsbeta", list(shape1 = 3, shape2 = shape, min = 0, max = 1), c("shape1", "shape2"), "max")
  }
  check("pareto3", list(shape = 2.1, scale = 1, min = 0), "shape", none)
  check("nsbeta", list(shape1 = 3, shape2 = 3, min = 0, max = 1), c("shape1", "shape2"), none)
  check("pareto3", list(shape = 1, scale = 1, min = 0), "min", none)
  check("frechet", list(lambda = 2, mu = 0, sigma = 1), none, none)
  # Extreme values and moving support.
  for (xi in c(-1, -.7, -.5)) {
    check("gev", list(mu = 0, sigma = 1, xi = xi), none, c("mu", "sigma", "xi"))
    check("gpd", list(mu = 0, sigma = 1, xi = xi), "mu", c("sigma", "xi"))
    check("gpd", list(mu = 0, sigma = 1, xi = xi), c("mu", "xi"), "sigma")
  }
  for (xi in c(-.49, 0, .5)) {
    check("gev", list(mu = 0, sigma = 1, xi = xi), none, none)
    check("gpd", list(mu = 0, sigma = 1, xi = xi), "mu", none)
  }
  check("tlambda", list(mu = 0, sigma = 1, lambda = .5), none, c("mu", "sigma", "lambda"))
  check("tlambda", list(mu = 0, sigma = 1, lambda = 2), "lambda", c("mu", "sigma"))
  check("tlambda", list(mu = 0, sigma = 1, lambda = .49), none, none)
  # Cusps. The Laplace median and exponents above one half stay root-n normal.
  check("laplace", list(mu = 0, sigma = 1), none, none)
  check("ged", list(mean = 0, sd = 1, nu = .6), "nu", none)
  check("ged", list(mean = 0, sd = 1, nu = .5), "nu", "mean")
  check("ged", list(mean = 0, sd = 1, nu = .5), c("mean", "nu"), none)
  check("sged", list(mean = 0, sd = 1, nu = .4, xi = 1), c("mean", "nu", "xi"), none)
  check("sged", list(mean = 0, sd = 1, nu = .4, xi = 2), c("mean", "nu", "xi"), "sd")
  check("sged", list(mean = 0, sd = 1, nu = .6, xi = 2), "nu", none)
  # Triangular.
  check("triang", list(a = 0, b = 1, c = .3), c("a", "b"), none)
  check("triang", list(a = 0, b = 1, c = .3), "a", "b")
  check("triang", list(a = 0, b = 1, c = 0), c("a", "b"), "c")
  # Singular information.
  check("sn", list(xi = 0, omega = 1, alpha = 0), none, c("xi", "omega", "alpha"))
  check("sn", list(xi = 0, omega = 1, alpha = 0), "xi", none)
  check("bnbinom", list(size = 2, alpha = 3, beta = 2), none, c("size", "alpha", "beta"))
  check("bnbinom", list(size = 2, alpha = 3, beta = 2), "size", none)
  check("genbeta", list(shape1 = 2, shape2 = 1, shape3 = 3, scale = 1), "scale", c("shape1", "shape2", "shape3"))
  check("genbeta", list(shape1 = 2, shape2 = 1, shape3 = 3, scale = 1), c("shape1", "scale"), none)
  check("foldnorm", list(mu = 0, sigma = 1), none, c("mu", "sigma"))
  check("foldnorm", list(mu = 0, sigma = 1), "mu", none)
  check("bhatt", list(mu = 0, sigma = 1, a = 0), none, c("mu", "sigma", "a"))
  check("bhatt", list(mu = 0, sigma = 1, a = 0), "a", none)
  # Integer coefficients and small designs.
  check("binom", list(size = 5, prob = .5), none, "size")
  check("binom", list(size = 5, prob = .5), "size", none)
  check("binom", list(size = 0, prob = .5), "size", "prob")
  check("bbinom", list(size = 5, alpha = 1, beta = 2), "alpha", "size")
  check("bbinom", list(size = 1, alpha = 1, beta = 2), "size", c("alpha", "beta"))
  check("bbinom", list(size = 1, alpha = 1, beta = 2), c("size", "alpha"), none)
  check("cmb", list(size = 5, prob = .5, nu = 1), none, "size")
  check("cmb", list(size = 1, prob = .5, nu = 1), "size", c("prob", "nu"))
  check("cmb", list(size = 1, prob = .5, nu = 1), c("size", "nu"), none)
  check("dlaplace", list(location = 0, scale = .5), "location", none)
  check("hyper", list(m = 5, N = 10, k = 3), none, c("m", "N", "k"))
  check("nhyper", list(m = 5, N = 10, r = 3), c("N", "r"), "m")
  check("dunif", list(min = 1, max = 5), "max", "min")
  # Boundaries of the parameter space.
  check("binom", list(size = 5, prob = 1), "size", "prob")
  check("cmb", list(size = 5, prob = 0, nu = 1), c("size", "nu"), "prob")
  check("pois", list(lambda = 0), none, "lambda")
  check("geom", list(prob = 1), none, "prob")
  check("nbinom", list(size = 0, prob = .5), none, c("size", "prob"))
  check("cmp", list(lambda = .5, nu = 0), none, c("lambda", "nu"))
  check("cmp", list(lambda = .5, nu = 0), "nu", none)
  check("skellam", list(mu1 = 0, mu2 = 1), none, c("mu1", "mu2"))
  check("sgomp", list(b = 1, eta = 0), none, c("b", "eta"))
  check("sgomp", list(b = 1, eta = 0), "eta", none)
  check("pig", list(mean = 1, shape = 0), none, c("mean", "shape"))
  # Fitting restrictions.
  expect_identical(affected(at("lst", list(mu = 0, sigma = 1, df = 1), restricted = c(df = "lower"))),
                   c("df", "mu", "sigma"))
  check("lst", list(mu = 0, sigma = 1, df = 1), "mu", none)
})

test_that("confint keeps its numbers and signals one classed warning", {
  x <- (1:20)^2 / 400
  for (fit in list(mlunif(x), mlpareto(1 + x), mlnorm(x), mlgamma(x))) {
    set.seed(5)
    expected <- bootstrapml(fit, reps = 10)
    seed <- .Random.seed
    set.seed(5)
    seen <- regularity_warnings(actual <- confint(fit, reps = 10))
    expect_identical(actual, expected)
    expect_identical(.Random.seed, seed)
    expect_length(seen, if (univariateML_name(fit) %in% c("mlunif", "mlpareto")) 1L else 0L)
  }
  w <- regularity_warnings(confint(mlunif(x), reps = 2))[[1L]]
  expect_identical(class(w), c("univariateML_irregular", "univariateML_regularity", "warning", "condition"))
  expect_match(conditionMessage(w), "^mlunif: .*`min`, `max`.*excludes the true endpoint")
  # `parm` matters only where the sources separate the coefficients.
  expect_length(regularity_warnings(confint(mlpareto(1 + x), "a", reps = 2)), 0L)
  expect_length(regularity_warnings(confint(mlpareto(1 + x), "b", reps = 2)), 1L)
  expect_length(regularity_warnings(confint(mlpareto(1 + x, b = 1), reps = 2)), 0L)
})

test_that("modified fits combine both classifications", {
  x <- c(0, 0, 0, 1, 1, 2, 2, 3, 4, 6)
  status <- function(fit) {
    check <- regularity(fit)
    if (length(check$failures)) "irregular" else if (check$settled) "regular" else "open"
  }
  expect_identical(status(mlpois(x, zero = "modified")), "regular")
  expect_identical(status(mlpois(x, zero = "inflated")), "regular")
  expect_identical(status(mlpois(x + 1, zero = "modified")), "irregular")
  expect_identical(status(mlpois(x[x > 0], zero = "truncated")), "regular")
  expect_identical(status(mlgeom(x, zero = "modified")), "regular")
  expect_identical(status(mlnbinom(x, zero = "modified")), "regular")
  expect_identical(status(mlbinom(x, size = 8, zero = "modified")), "regular")
  expect_identical(status(mlbinom(pmin(x, 1), size = 1, zero = "modified", prob = .5)), "regular")
  expect_identical(status(mlpois(x, truncate = c(0, 10))), "regular")
  expect_identical(status(mlpois(x, truncate = c(0, NA))), "irregular")
  expect_identical(status(mlgeom(x, truncate = c(0, 10))), "open")
  expect_identical(status(mlgeom(x, truncate = c(0, 10), prob = .3)), "regular")
  expect_identical(status(mlnorm(c(.2, .4, .5, .55, .7), truncate = c(0, 1))), "regular")
  expect_identical(status(mlzeta(x[x > 0], truncate = c(1, 10))), "regular")
  expect_identical(status(mllgser(x, zero = "modified")), "regular")

  y <- c(.3, .7, 1.1, 1.6, 2.4)
  censored <- mlexp(cbind(y, ifelse(y > 2, Inf, y)))
  seen <- regularity_warnings(confint(censored, reps = 2, type = "nonparametric"))
  expect_length(seen, 1L)
  expect_s3_class(seen[[1L]], "univariateML_regularity_open")
  expect_false(inherits(seen[[1L]], "univariateML_irregular"))
  expect_match(conditionMessage(seen[[1L]]), "^mlexp: regularity is not established for this censored fit")
})

test_that("the README reader requires a usable regularity field", {
  repo <- file.path(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"), "..", "..", "..", "..")
  loader <- file.path(repo, "bindings", "r", "scripts", "load_distributions.R")
  skip_if(!file.exists(loader), "no repository checkout")
  skip_if_not_installed("yaml")
  env <- new.env()
  source(loader, local = env)
  good <- list(regime = "r", when = "free(a) && a <= 1", reason = "why", source = "dev/x.md#y")
  valid <- function(records) env$.umvl_validate_regularity(records, "a", "demo")
  expect_silent(valid(list()))
  expect_silent(valid(list(good)))
  for (change in list(list(when = "b > 1"), list(when = "system(a)"), list(when = "a >"), list(reason = ""),
                      list(affects = "b"), list(source = NULL), list(extra = 1)))
    expect_error(valid(list(utils::modifyList(good, change))), "invalid regularity for demo")
  # Removing the field from a complete dossier is an error.
  root <- file.path(tempfile(), "distributions")
  dir.create(file.path(root, "exp"), recursive = TRUE)
  lines <- readLines(file.path(Sys.getenv("UMVL_DISTRIBUTIONS_DIR"), "exp", "README.md"))
  writeLines(lines[lines != "regularity: []"], file.path(root, "exp", "README.md"))
  expect_error(env$.umvl_from_readme(file.path(root, "exp", "README.md"), "exp"), "missing regularity for exp")
})
