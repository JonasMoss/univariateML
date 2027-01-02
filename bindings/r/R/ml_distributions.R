# The exported list of distributions. This file must sort after
# ml00_metadata.R, whose metadata it reads when the package is built.

ml_check_numeric <- function(values) {
  if (!all(vapply(values, function(v) typeof(v) %in% c("logical", "integer", "double") && !is.factor(v), logical(1))))
    stop("Non-numeric argument to mathematical function", call. = FALSE)
}

# d/p/q/r of one family. `first` is the evaluation argument, `values` the
# coefficients, `flags` log or lower.tail/log.p, `extra` a list with p0 or pi.
ml_distribution_evaluate <- function(name, type, first, values, flags = list(),
                                     zero = "none", truncate = NULL, extra = list()) {
  ml_distribution_check_modifier(name, zero, truncate, extra)
  if (!identical(zero, "none") || !is.null(truncate))
    return(ml_distribution_modified(name, type, first, c(values, extra), flags, zero, truncate))
  if (type == "r") return(ml_distribution_sample(name, first, values))
  ml_closed_evaluate(ml_kernel(name, type), name, type, c(list(first), values, flags), values)
}

ml_distribution_check_modifier <- function(name, zero, truncate, extra) {
  if (!is.character(zero) || length(zero) != 1L || is.na(zero) ||
      !zero %in% c("none", "truncated", "modified", "inflated"))
    stop("`zero` must be one of none, truncated, modified, inflated", call. = FALSE)
  needed <- switch(zero, modified = "p0", inflated = "pi", character())
  absent <- setdiff(needed, names(extra))
  if (length(absent)) stop('`zero = "', zero, '"` needs `', absent, "`", call. = FALSE)
  unused <- setdiff(names(extra), needed)
  if (length(unused)) stop("`", unused[1L], '` is not used with `zero = "', zero, '"`', call. = FALSE)
  modifiers <- ml_law_metadata(name)$modifiers
  if (zero != "none" && !is.null(truncate)) ml_modifier_error(name, "zero + truncate")
  if (zero != "none" && !identical(modifiers$zero[[zero]]$status, "implemented"))
    ml_modifier_error(name, paste0('`zero = "', zero, '"`'))
  if (!is.null(truncate) && !identical(modifiers$truncate$status, "implemented"))
    ml_modifier_error(name, "`truncate`")
  if (!is.null(truncate) && (!is.numeric(truncate) || length(truncate) != 2L || anyNA(truncate) ||
                            truncate[1L] > truncate[2L]))
    stop("`truncate` must be a closed window c(lower, upper)", call. = FALSE)
}

# The same sampler and random numbers as rml().
ml_distribution_sample <- function(name, n, values) {
  ml_check_numeric(values)
  sampler <- univariateML_samplers[[name]]
  parts <- strsplit(sampler, "::", fixed = TRUE)[[1L]]
  fun <- if (length(parts) == 2L) getExportedValue(parts[1L], parts[2L]) else get(sampler, mode = "function")
  # The size-zero law is a point mass at zero.
  if (name == "mlnbinom" && any(zero <- values$size %in% 0)) {
    valid <- !is.na(values$prob) & values$prob > 0 & values$prob <= 1
    if (all(zero) && all(valid)) return(numeric(univariateML_rng_length(n)))
    size <- rep_len(zero, univariateML_rng_length(n))
    values$size[zero] <- 1
    draws <- fun(n, size = values$size, prob = values$prob)
    draws[size & !is.na(draws)] <- 0
    return(draws)
  }
  map <- univariateML_args[[name]]
  if (!is.null(map)) values <- lapply(map, function(e) eval(parse(text = e), values))
  do.call(fun, c(list(n), values))
}

# One fixed modified model, or NULL for invalid coefficients.
ml_distribution_object <- function(name, values, zero, truncate) {
  if (!all(is.finite(unlist(values)))) return(NULL)
  tryCatch(
    ml_modified_call(name, NULL, TRUE, FALSE, values, zero, truncate, quote(ml_distributions)),
    univariateML_domain_error = function(e) NULL,
    univariateML_evaluation_error = function(e) {
      base <- values[ml_law_metadata(name)$names]
      middle <- suppressWarnings(do.call(ml_kernel(name, "q"), c(list(0.5), base)))
      if (is.nan(middle)) NULL else stop(e)
    })
}

ml_distribution_modified <- function(name, type, first, values, flags, zero, truncate) {
  ml_check_numeric(c(if (type != "r") list(first), values))
  if (type == "r") {
    n <- univariateML_rng_length(first)
    if (n && any(lengths(values) == 0L)) {
      warning("NAs produced", call. = FALSE)
      return(rep(NA_real_, n))
    }
  } else {
    sizes <- c(length(first), lengths(values))
    n <- if (any(sizes == 0L)) 0L else max(sizes)
    x <- rep_len(as.numeric(first), n)
  }
  if (!n) return(numeric())
  out <- rep(NA_real_, n)
  invalid <- FALSE
  groups <- ml_coefficient_groups(values, n)
  for (g in seq_along(groups$rows)) {
    row <- groups$rows[[g]]
    at <- which(groups$id == g)
    missing <- vapply(row, function(v) is.na(v) && !is.nan(v), logical(1))
    if (any(missing)) next
    if (any(vapply(row, is.nan, logical(1)))) {
      out[at] <- NaN
      next
    }
    obj <- ml_distribution_object(name, row, zero, truncate)
    if (is.null(obj)) {
      out[at] <- NaN
      invalid <- TRUE
      next
    }
    fun <- univariateML_to_function(obj, type)
    out[at] <- if (type == "r") fun(length(at)) else do.call(fun, c(list(x[at]), flags))
  }
  if (invalid) warning(if (type == "r") "NAs produced" else "NaNs produced", call. = FALSE)
  if (type != "r") {
    all_values <- c(list(first), values)
    attributes(out) <- attributes(all_values[[which.max(lengths(all_values))]])
  }
  out
}

# A lattice law can put all its mass on one point inside its usual support,
# for example binom(size, prob = 0). Only `support` reports this: as in stats,
# quantiles at probabilities 0 and 1 keep the ends of the usual support.
ml_degenerate_bounds <- function(bounds, median, log_density) {
  if (length(median) != 1L || !is.finite(median)) return(bounds)
  if (identical(as.numeric(log_density(median - 1)), -Inf) &&
      identical(as.numeric(log_density(median + 1)), -Inf)) c(median, median) else bounds
}

ml_distribution_modified_support <- function(name, obj, zero) {
  bounds <- as.numeric(attr(obj, "support"))
  if (isTRUE(attr(obj, "continuous"))) return(bounds)
  log_density <- function(x) suppressWarnings(univariateML_to_function(obj, "d")(x, log = TRUE))
  # A zero probability of exactly nothing moves the lower endpoint.
  if (zero == "modified" && obj[["p0"]] == 0 && bounds[1L] == 0) bounds[1L] <- 1
  ml_degenerate_bounds(bounds, suppressWarnings(univariateML_to_function(obj, "q")(0.5)), log_density)
}

ml_distribution_support <- function(name, values, zero = "none", truncate = NULL, extra = list()) {
  ml_distribution_check_modifier(name, zero, truncate, extra)
  modified <- zero != "none" || !is.null(truncate)
  s <- ml_law_metadata(name)$support
  if (is.null(values)) {
    if (modified || ml_support_varies(name))
      stop("This support depends on the parameters; supply them", call. = FALSE)
    return(as.numeric(s$bounds))
  }
  values <- c(values, extra)
  ml_check_numeric(values)
  if (any(lengths(values) != 1L)) stop("`support` takes one value per parameter", call. = FALSE)
  values <- lapply(values, as.numeric)
  if (anyNA(values)) return(c(NA_real_, NA_real_))
  nan <- function() {
    warning("NaNs produced", call. = FALSE)
    c(NaN, NaN)
  }
  if (modified) {
    obj <- ml_distribution_object(name, values, zero, truncate)
    return(if (is.null(obj)) nan() else ml_distribution_modified_support(name, obj, zero))
  }
  middle <- suppressWarnings(do.call(ml_kernel(name, "q"), c(list(0.5), values)))
  if (is.nan(middle)) return(nan())
  bounds <- ml_law_bounds(lapply(s$expressions, function(e)
    if (is.character(e)) parse(text = e)[[1L]] else e), values)
  bounds <- as.numeric(bounds)
  if (s$type == "R") return(bounds)
  ml_degenerate_bounds(bounds, middle, function(x)
    suppressWarnings(do.call(ml_kernel(name, "d"), c(list(x), values, list(log = TRUE)))))
}

# Is the base fit with exactly these parameters held implemented, and can it
# exist for some sample? The dossier lists the exceptions. The other
# parameters, required ones included, are estimated.
ml_can_fit <- function(name, hold = character()) {
  meta <- ml_law_metadata(name)
  if (!is.character(hold) || anyNA(hold))
    stop("`hold` must be a character vector of parameter names", call. = FALSE)
  unknown <- setdiff(hold, meta$names)
  if (length(unknown)) stop("Unknown parameter `", unknown[1L], "`", call. = FALSE)
  !any(vapply(meta$holds, function(h) setequal(unlist(h$held), hold), logical(1)))
}

# Build the public functions with ordinary formals, such as
# function(x, shape, scale, log = FALSE, truncate = NULL).
ml_distribution_entry <- function(name) {
  meta <- univariateML_metadata[[name]]
  coefficients <- meta$names
  symbols <- stats::setNames(lapply(coefficients, as.name), coefficients)
  blank <- stats::setNames(rep(list(quote(expr = )), length(coefficients)), coefficients)
  zero <- isTRUE(meta$modifier_eligibility$zero)
  truncate <- isTRUE(meta$modifier_eligibility$truncate)
  modifier_formals <- c(
    if (zero) alist(zero = "none", p0 = , pi = ),
    if (truncate) alist(truncate = NULL))
  modifier_args <- c(
    if (zero) list(zero = quote(zero), extra = quote(c(
      if (!missing(p0)) list(p0 = p0), if (!missing(pi)) list(pi = pi)))),
    if (truncate) list(truncate = quote(truncate)))
  values <- as.call(c(quote(list), symbols))
  build <- function(formals, body) {
    fun <- as.function(c(formals, body))
    environment(fun) <- topenv(environment(ml_distribution_entry))
    fun
  }
  evaluate <- function(type) {
    first <- switch(type, d = "x", p = "q", q = "p", r = if ("n" %in% coefficients) "nn" else "n")
    flags <- switch(type, d = alist(log = FALSE), r = list(), alist(lower.tail = TRUE, log.p = FALSE))
    flag_call <- as.call(c(quote(list), stats::setNames(lapply(names(flags), as.name), names(flags))))
    build(c(stats::setNames(list(quote(expr = )), first), blank, flags, modifier_formals),
          as.call(c(quote(ml_distribution_evaluate), name, type, as.name(first), values, flag_call, modifier_args)))
  }
  none <- Reduce(function(a, b) call("&&", a, b), lapply(unname(symbols), function(s) call("missing", s)))
  ends <- meta$support$expressions
  moving <- unlist(lapply(ends, function(e) if (is.character(e)) all.vars(parse(text = e))))
  structure(list(
    name = meta$model,
    type = if (meta$support$type == "Z") "discrete" else "continuous",
    parameters = coefficients,
    required = as.character(meta$required),
    default = meta$select_default,
    can_fit = build(alist(hold = character()), call("ml_can_fit", name, quote(hold))),
    d = evaluate("d"), p = evaluate("p"), q = evaluate("q"), r = evaluate("r"),
    support = build(c(blank, modifier_formals),
      as.call(c(quote(ml_distribution_support), name, call("if", none, NULL, values), modifier_args))),
    support_parameters = as.character(intersect(coefficients, moving))
  ), class = "ml_distribution")
}

#' Density, distribution, quantile and random functions of every family
#'
#' `ml_distributions` holds the distributions of the package, one entry per
#' `ml***` function. Each entry has the density, distribution function, quantile
#' function and sampler at parameters that you choose. Nothing is fitted.
#' For a fitted model use [dml()], [pml()], [qml()] and [rml()].
#'
#' The entries are named as in [univariateML_models]: `ml_distributions$gamma`
#' belongs to [mlgamma()]. An unknown name is an error. Each entry has these
#' fields:
#'
#' * `name`: The full name of the distribution.
#' * `type`: `"continuous"` or `"discrete"`.
#' * `parameters`: The parameter names, in the order that the functions take them.
#' * `required`: The parameters that the `ml***` function must be given when it
#'   fits data, as a value to hold or as `NULL`. Use `can_fit` to see which
#'   of them can be estimated.
#' * `default`: Does [model_select()] try the family unless told otherwise? It is
#'   `FALSE` for the teaching counterexamples.
#' * `can_fit(hold = character())`: Can the `ml***` function find a maximum
#'   likelihood estimate when exactly the parameters named in `hold` are held?
#'   All others are estimated. `FALSE` means that no sample has one, or that
#'   the fit is not implemented. `TRUE` is no promise for your data: a sample
#'   or a held value can still rule out an estimate. It does not cover
#'   modified, truncated or censored fits.
#' * `d(x, ..., log = FALSE)`: The density or probability mass function.
#' * `p(q, ..., lower.tail = TRUE, log.p = FALSE)`: The distribution function.
#' * `q(p, ..., lower.tail = TRUE, log.p = FALSE)`: The quantile function.
#' * `r(n, ...)`: The random generator. It gives the same draws as [rml()].
#' * `support(...)`: The lower and upper end of the smallest closed interval that
#'   holds the distribution. It takes one value per parameter. Without parameters
#'   it gives the usual support, if that does not depend on them.
#' * `support_parameters`: The names of the parameters that move an end of the
#'   support. When they are all held, the support is the same for every sample.
#'
#' The dots stand for the parameters. They have no defaults. As in the
#' [stats][stats::Distributions] functions, the arguments are recycled and
#' invalid parameters give `NaN` with a warning.
#'
#' @section Zero-modified and truncated distributions:
#' The functions also take the modifier arguments of the `ml***` functions.
#' `truncate = c(lower, upper)` conditions on a closed window. For families on
#' the nonnegative integers, `zero` is `"none"`, `"truncated"`, `"modified"`
#' (with the probability of zero `p0`) or `"inflated"` (with the weight `pi` of
#' the extra zeros). A modification that is not implemented for the family
#' is an error, and so is a window whose probability cannot be computed
#' accurately.
#'
#' @format A list of class `ml_distributions`. Its entries are lists of class
#'   `ml_distribution`.
#' @seealso [dml()] for fitted models, [univariateML_models] for the names.
#' @examples
#' ml_distributions$gamma
#' ml_distributions$gamma$d(1:3, shape = 2, scale = 1)
#' ml_distributions$gumbel$q(c(0.1, 0.9), mu = 0, sigma = 1:2)
#'
#' # The support can depend on the parameters
#' ml_distributions$gpd$support(mu = 0, sigma = 1, xi = -0.5)
#'
#' # Zero-inflated Poisson and truncated normal
#' ml_distributions$pois$d(0:3, lambda = 2, zero = "inflated", pi = 0.3)
#' ml_distributions$norm$q(0.9, mean = 0, sd = 1, truncate = c(-2, 2))
#'
#' # The g-and-k likelihood is unbounded with nothing held
#' ml_distributions$gk$can_fit()
#' ml_distributions$gk$can_fit("k")
#'
#' # Continuous families that can be fitted on a fixed support, holding nothing
#' names(Filter(function(d) {
#'   d$type == "continuous" && d$default && d$can_fit() &&
#'     length(d$support_parameters) == 0
#' }, ml_distributions))
#' @export
ml_distributions <- structure(
  stats::setNames(lapply(names(univariateML_metadata), ml_distribution_entry),
                  substring(names(univariateML_metadata), 3L)),
  class = "ml_distributions")

ml_strict_element <- function(x, i, what) {
  if (is.character(i) && length(i) == 1L && !i %in% names(x))
    stop("Unknown ", what, " `", i, "`", call. = FALSE)
  .subset2(x, i)
}

#' @export
`$.ml_distributions` <- function(x, name) ml_strict_element(x, name, "distribution")
#' @export
`[[.ml_distributions` <- function(x, i, ...) ml_strict_element(x, i, "distribution")
#' @export
`$.ml_distribution` <- function(x, name) ml_strict_element(x, name, "field")
#' @export
`[[.ml_distribution` <- function(x, i, ...) ml_strict_element(x, i, "field")

#' @export
print.ml_distributions <- function(x, ...) {
  cat(length(x), " distributions. See ?ml_distributions.\n", sep = "")
  cat(strwrap(paste(names(x), collapse = ", "), indent = 2, exdent = 2), sep = "\n")
  invisible(x)
}

#' @export
print.ml_distribution <- function(x, ...) {
  cat(x$name, " (", x$type, ")\n", sep = "")
  cat("  Parameters: ", paste(x$parameters, collapse = ", "), "\n", sep = "")
  support <- if (length(x$support_parameters))
    paste("depends on", paste(x$support_parameters, collapse = ", ")) else
    paste0("[", paste(format(x$support(), trim = TRUE), collapse = ", "), "]")
  cat("  Support:    ", support, "\n", sep = "")
  for (type in c("d", "p", "q", "r"))
    cat("  ", type, "(", paste(c(names(formals(x[[type]]))[1L], x$parameters), collapse = ", "), ", ...)\n", sep = "")
  invisible(x)
}
