#' assertthat
#'
#' Light replacement for assert_that.
#'
#' @param ... conditions to be tested.
#' @param env optional environment
#' @param msg custom error message.

assert_that <- function(..., env = parent.frame(), msg = NULL) {
  conds <- as.list(substitute(list(...)))[-1L]
  for (cond in conds) {
    ok <- tryCatch(eval(cond, env), error = function(e) e)
    if (!isTRUE(ok)) {
      m <- if (!is.null(msg)) {
        msg
      } else if (inherits(ok, "error")) {
        ok$message
      } else {
        paste("Assertion failed:", deparse(cond))
      }
      stop(m, call. = FALSE)
    }
  }
  TRUE
}


#' Decorate estimator
#'
#' The decorator constructs an `ml***`. It first checks the input arguments,
#'    then call the defined estimator (with elements `estimates` and `logLik`),
#'    and the optional parameter `support`, then adds the required attributes.
#'
#' @param name Name of the `ml***` function.
#' @return The proper `ml***` function.
#' @keywords internal
decorator <- function(name) {
  force(name)
  fun <- function(x, na.rm = FALSE, ...) {
    x <- ml_check_modify(x, na.rm = na.rm, name = name)
    n <- length(x)
    out <- do.call(paste0(name, "_"), c(list(x = x), list(...)))

    if (inherits(out, "univariateML_stop")) stop(out)

    params <- list(logLik = unname(out$logLik), call = deparse(match.call()), n = n)
    univariateML_construct(out$estimates, name = name, params = params, fixed = out$fixed,
                           restricted = out$restricted, data = x)
  }
  meta <- ml_law_metadata(name)
  meta$parameters <- meta$names
  meta$names <- NULL
  attributes(fun) <- c(meta, attributes(fun))
  fun
}

#' Construct `univariateML` object.
#'
#' @param estimates The estimated parameters
#' @param name Name of the `ml***` function.
#' @param params List of `loglik`, `call`, and `n`.
#' @param fixed Names of the parameters held fixed rather than estimated.
#' @param restricted Named character vector of coefficients at lower/upper fitting restrictions.
#' @param data Checked observations retained for inference, or `NULL`.
#' @return Object of class `univariateML`

univariateML_construct <- function(estimates, name, params, fixed = NULL, restricted = NULL, data = NULL) {
  rendered_names <- attr(estimates, "rendered_names")
  estimates <- unname(estimates)
  class <- "univariateML"
  metadata <- ml_law_metadata(name)
  if (!is.null(rendered_names)) metadata$names <- rendered_names
  args <- c(.Data = list(estimates), params, metadata, class = class)
  object <- do.call(structure, args)
  attr(object, "call") <- if (length(attr(object, "call")) == 1) {
    str2lang(attr(object, "call"))
  } else {
    NULL
  }

  if (!is.null(rendered_names)) names(object) <- rendered_names
  attr(object, "continuous") <- (ml_law_metadata(name)$support$type == "R")
  attr(object, "support") <- ml_law_metadata(name)$support$bounds
  attr(object, "fixed") <- as.character(fixed)
  if (!is.null(data)) {
    attr(object, "inference_data") <- data
    attr(object, "inference_free") <- stats::setNames(!names(object) %in% as.character(fixed), names(object))
  }
  if (!is.null(restricted)) attr(object, "restricted") <- restricted
  if (length(restricted)) univariateML_warn_restricted(name, restricted)
  object
}

# Emit one structured warning per fit, using the README-derived metadata.
univariateML_warn_restricted <- function(name, restricted) {
  params <- ml_law_metadata(name)$params
  declared <- vapply(params, function(p) !is.null(p$fit_domain), logical(1))
  coefs <- intersect(names(restricted), vapply(params[declared], `[[`, "", "name"))
  if (!length(coefs)) return(invisible(NULL))
  messages <- vapply(coefs, function(coef) {
    p <- Filter(function(p) identical(p$name, coef), params)[[1L]]
    domains <- p$fit_domain
    if (!is.null(domains$restriction)) domains <- list(domains)
    side <- restricted[[coef]]
    matches <- Filter(function(d) !is.null(d[[side]]), domains)
    d <- matches[[1L]]
    sprintf("`%s` = %s (%s bound): %s", coef, format(d[[side]]), side,
            d$restriction$reason)
  }, character(1))
  warning(structure(list(message = paste0(name, " reached a fitting restriction: ",
                                         paste(messages, collapse = "; ")),
                         call = NULL, restricted = restricted),
                    class = c("univariateML_restricted", "warning", "condition")))
}

#' Names of the parameters a univariateML object held fixed.
#'
#' @param obj A univariateML object.
#' @return A character vector, empty when every parameter was estimated.
#' @keywords internal
univariateML_fixed <- function(obj) {
  fixed <- attr(obj, "fixed")
  if (is.null(fixed)) character(0) else fixed
}

#' Number of estimated (free) parameters of a univariateML object.
#'
#' @param obj A univariateML object.
#' @return An integer.
#' @keywords internal
univariateML_df <- function(obj) {
  length(obj) - length(univariateML_fixed(obj)) + sum(attr(obj,"truncate_estimated"))
}


ml_check_modify <- function(x, na.rm, name) {
  tryCatch(ml_check_modify_impl(x, na.rm, name), error = function(e) ml_classify_fit_error(e, "invalid-input"))
}

ml_check_modify_impl <- function(x, na.rm, name) {
  assert_that(is.numeric(x))
  msg <- paste0("x is not a numeric vector (NCOL(x) = ", NCOL(x), ")")
  assert_that(NCOL(x) == 1, msg = msg)
  msg <- "NA in input when na.rm = FALSE"
  if (na.rm) x <- x[!is.na(x)] else assert_that(!anyNA(x), msg = msg)
  # Without this, min/max of an empty vector pass the support checks and
  # the fitters return NaN estimates.
  if (!length(x)) stop("x must have positive length")

  support <- ml_law_metadata(name)$support

  msg <- "x not in the support of the data"
  if (support$closed[1]) {
    assert_that(min(x) >= support$bounds[[1]], msg = msg)
  } else {
    assert_that(min(x) > support$bounds[[1]], msg = msg)
  }

  if (support$closed[2]) {
    assert_that(max(x) <= support$bounds[[2]], msg = msg)
  } else {
    assert_that(max(x) < support$bounds[[2]], msg = msg)
  }

  if (support$type == "Z") {
    if (sum(abs(x - floor(x)) != 0)) {
      stop("Non-integral inputs for discrete density.")
    }
    # The count fitters take integer vectors; larger values would become
    # NA_integer_ (the most negative int) and give silent nonsense.
    if (max(abs(x)) > .Machine$integer.max) {
      stop("Counts must not exceed .Machine$integer.max in absolute value.")
    }
  }

  x
}

#' Name of the `ml***` function that produced a univariateML object.
#'
#' @param obj A univariateML object.
#' @return A string such as `"mlnorm"`, or `NULL` if the model is unknown.
#' @keywords internal

univariateML_name <- function(obj) {
  model <- attr(obj, "model")
  models <- vapply(c(univariateML_metadata,modifier_law_metadata), function(m) m$model, character(1))
  hit <- names(models)[models == model]
  if (length(hit) == 1L) hit else NULL
}

#' Map estimates onto evaluation or sampler arguments.
#'
#' Most models pass their coefficients by name. A model whose reference
#' functions use other argument names declares `r.args` in its `README.md`
#' (argument name to coefficient expression, collected in `univariateML_args`),
#' e.g. the stats hypergeometric sampler maps `n` to `N - m`.
#' Generated core d/p/q use coefficient names directly.
#' The resolver also supports `r.shift` for references without a location coefficient.
#'
#' @param estimates Named numeric vector of coefficients.
#' @param name Name of the `ml***` function, or `NULL`.
#' @param type Evaluation kind: d, p, q or r (the default).
#' @return A named list of argument values.
#' @keywords internal

univariateML_dpqr_args <- function(estimates, name, type = "r") {
  map <- if (is.null(name)) NULL else univariateML_args[[name]]
  density <- if (is.null(name)) NULL else ml_kernel_name(name)
  if (type != "r" && !is.null(density) && startsWith(density, "core_")) map <- NULL
  values <- stats::setNames(as.list(as.numeric(estimates)), names(estimates))
  if (is.null(map)) {
    shift <- if (is.null(name)) NULL else univariateML_shifts[[name]]
    if (!is.null(shift)) values[[shift]] <- NULL
    return(values)
  }
  stats::setNames(lapply(unname(map), function(expr) eval(parse(text = expr), values)), names(map))
}

#' Transform a univariateML object to a string specifying quantile, CDF,
#'     density or random variate generation.
#'
#' @param obj A univariateML object.
#' @param type A type.
#' @return A string
#' @keywords internal

univariateML_to_string <- function(obj, type = c("d", "p", "q", "r", "ml")) {
  type <- match.arg(type)
  if (type == "r") {
    name <- univariateML_name(obj)
    sampler <- if (is.null(name) || !name %in% names(univariateML_samplers)) NULL else univariateML_samplers[[name]]
    if (!is.null(sampler) && !is.na(sampler)) return(sampler)
  }
  name <- univariateML_name(obj)
  density <- if (is.null(name)) NULL else ml_kernel_name(name)
  if (is.null(density)) density <- attr(obj, "density")
  parts <- strsplit(density, "::", fixed = TRUE)[[1]]
  # Density may be either "pkg::dfoo" (external function) or just "dfoo"
  # (lives in our namespace).
  if (length(parts) == 2L) {
    fname <- parts[2]
    pkg <- parts[1]
  } else {
    fname <- parts[1]
    pkg <- NULL
  }
  if (type %in% c("d", "p", "q", "r")) {
    if (startsWith(fname, "core_")) substring(fname, first = 6, last = 6) <- type
    else substring(fname, first = 1, last = 1) <- type
    if (is.null(pkg)) fname else paste0(pkg, "::", fname)
  } else {
    name <- univariateML_name(obj)
    if (is.null(name)) paste0(type, substring(fname, 2)) else name
  }
}

#' Transform a univariateML object to a quantile, CDF, density or random
#'    variate generation.
#'
#' @param obj A univariateML object.
#' @param type A type.
#' @return A string
#' @keywords internal

univariateML_to_function <- function(obj, type = c("d", "p", "q", "r", "ml")) {
  type <- match.arg(type)
  if (type %in% c("d", "p", "q", "r") &&
      (!is.null(attr(obj,"modifier_variant")) || !is.null(attr(obj,"truncate"))))
    return(ml_modifier_function(obj,type))
  if (type == "r" && identical(univariateML_name(obj), "mlnbinom") && obj[["size"]] == 0)
    return(function(n) numeric(univariateML_rng_length(n)))
  string <- univariateML_to_string(obj, type = type)
  fun <- eval(parse(text = string))
  if (type %in% c("d", "p", "q", "r")) {
    values <- univariateML_dpqr_args(obj, univariateML_name(obj), type)
    for (arg in names(values)) formals(fun)[[arg]] <- values[[arg]]
    model_name <- univariateML_name(obj)
    shift_name <- if (is.null(model_name)) NULL else univariateML_shifts[[model_name]]
    if (!is.null(shift_name)) {
      shift <- unname(obj[[shift_name]])
      base_fun <- fun
      # Retain reference formals so dml/pml/qml recognize log/tail options,
      # and endpoint closure receives their defaults and explicit overrides.
      fun <- function() {
        call_args <- as.list(environment())
        if (type %in% c("d", "p")) call_args[[1L]] <- call_args[[1L]] - shift
        value <- do.call(base_fun, call_args)
        if (type %in% c("q", "r")) value + shift else value
      }
      formals(fun) <- formals(base_fun)
    }
  }
  if (type %in% c("d", "p", "q"))
    fun <- univariateML_close_function(fun, obj, type)
  fun
}

#' Data and function to 'univariateML'
#' @param y Data to transform.
#' @param obj Function to apply.
#' @keywords internal

to_univariateML <- function(y, obj) {
  if (inherits(obj, "univariateML")) {
    obj <- obj
  } else {
    msg <- paste0(
      "obj must be either a function returning a univariateML ",
      "object or an univariateML object."
    )
    tryCatch(
      {
        obj <- obj(y)
      },
      error = function(cond) stop(msg)
    )
    stopifnot(inherits(obj, "univariateML"))
  }

  obj
}


#' Reject argument names that are not exact adapter arguments
#'
#' The generated `ml***` wrappers pass `...` to their adapters, and R
#' matches argument names partially: `mlweibull(x, shape = 2)` would match
#' the start value `shape0` and estimate the shape the user meant to hold.
#' Every named argument must therefore be an exact adapter argument.
#'
#' @param adapter The adapter function `ml***_`.
#' @param dots `list(...)` from the wrapper.
#' @param name Name of the `ml***` function.
#' @return Invisible `NULL`; stops on an unknown name.
#' @keywords internal
ml_check_args <- function(adapter, dots, name) {
  given <- names(dots)
  if (is.null(given)) return(invisible(NULL))
  given <- given[nzchar(given)]
  allowed <- setdiff(names(formals(adapter)), "x")
  bad <- setdiff(given, allowed)
  if (!length(bad)) return(invisible(NULL))
  coefs <- ml_law_metadata(name)$names
  held <- intersect(bad, coefs)
  why <- if (length(held)) {
    paste0("`", name, "` cannot hold ", paste0("`", held, "`", collapse = ", "),
           " (not supported yet)")
  } else {
    paste0("`", name, "` has no argument ", paste0("`", bad, "`", collapse = ", "))
  }
  stop(why, "; its arguments are ", paste0("`", allowed, "`", collapse = ", "),
       ". Argument names must match exactly.", call. = FALSE)
}

# Resolve support in original data coordinates, independently of r.args/r.shift.
# The numeric metadata bounds remain the envelope used before fitting.
univariateML_support <- function(obj) {
  name <- univariateML_name(obj)
  s <- if (is.null(name)) NULL else ml_law_metadata(name)$support
  if (is.null(s)) return(NULL)
  values <- stats::setNames(as.list(as.numeric(obj)), names(obj))
  expressions <- s$expressions
  if (is.null(expressions) || !all(ml_law_metadata(name)$names %in% names(obj))) return(s)
  s$bounds <- vapply(expressions, function(e)
    if (is.character(e)) eval(parse(text = e), values) else e, numeric(1))
  s$closed <- s$endpoint_closed
  s
}

# Internal density of a law, such as "dgumbel" or "core_dgamma". The public
# metadata field `density` holds the exported expression instead.
ml_kernel_name <- function(name) {
  if (startsWith(name, ".modifier_")) return(ml_law_metadata(name)$density)
  if (name %in% names(univariateML_kernels)) univariateML_kernels[[name]]
}
ml_kernel <- function(name, type) {
  kernel <- ml_kernel_name(name)
  at <- if (startsWith(kernel, "core_")) 6L else 1L
  substring(kernel, at, at) <- type
  get(kernel, mode = "function")
}

# Close only coefficient-dependent endpoints. Discrete support
# expressions already describe actual included lattice points (count-window kernels: a+1).
ml_support_varies <- function(name)
  any(vapply(ml_law_metadata(name)$support$expressions, is.character, logical(1)))

univariateML_close_function <- function(fun, obj, type) {
  force(fun)
  name <- univariateML_name(obj)
  if (is.null(name) || !ml_support_varies(name) ||
      !all(ml_law_metadata(name)$names %in% names(obj))) return(fun)
  wrapper <- function() {
    args <- as.list(environment())
    values <- stats::setNames(as.list(as.numeric(obj)), names(obj))
    for (p in intersect(names(values), names(args))) values[[p]] <- args[[p]]
    ml_closed_evaluate(fun, name, type, args, values)
  }
  formals(wrapper) <- formals(fun)
  wrapper
}

# Group the recycled rows that share every coefficient. `id` has length n and
# `rows` gives one representative coefficient list per group.
ml_coefficient_groups <- function(values, n) {
  values <- lapply(values, as.numeric)
  if (all(lengths(values) == 1L)) return(list(id = rep.int(1L, n), rows = list(values)))
  values <- lapply(values, rep_len, n)
  key <- do.call(paste, lapply(values, function(v) sprintf("%a", v)))
  first <- which(!duplicated(key))
  list(id = match(key, key[first]),
       rows = lapply(first, function(i) lapply(values, `[`, i)))
}

ml_law_bounds <- function(expressions, values) {
  vapply(expressions, function(e) as.numeric(if (is.language(e)) eval(e, values) else e), numeric(1))
}

# A lattice law can put all its mass on one point inside its usual support,
# for example binom(size, prob = 0). `log_density` must take one point.
ml_degenerate_bounds <- function(bounds, median, log_density) {
  if (length(median) != 1L || !is.finite(median)) return(bounds)
  if (identical(as.numeric(log_density(median - 1)), -Inf) &&
      identical(as.numeric(log_density(median + 1)), -Inf)) c(median, median) else bounds
}

# Evaluate d, p or q with exact behaviour at and beyond moving endpoints.
# Shared by dml/pml/qml and `ml_distributions`. Coefficients recycle.
ml_closed_evaluate <- function(fun, name, type, args, values) {
  ans <- do.call(fun, args)
  n <- length(ans)
  s <- ml_law_metadata(name)$support
  if (!n || !ml_support_varies(name)) return(ans)
  x <- rep_len(as.numeric(args[[1L]]), n)
  flag <- function(v) isTRUE(as.logical(v)[1L])
  groups <- ml_coefficient_groups(values, n)
  id <- groups$id
  expressions <- lapply(s$expressions, function(e) if (is.character(e)) parse(text = e)[[1L]] else e)
  # Invalid coefficients keep the reference's NaN.
  valid <- rep(TRUE, length(groups$rows))
  for (g in unique(id[is.nan(ans) & !is.na(x)])) {
    middle <- suppressWarnings(do.call(ml_kernel(name, "q"), c(list(0.5), groups$rows[[g]])))
    valid[g] <- !is.nan(middle)
  }
  bounds <- vapply(groups$rows, function(v) ml_law_bounds(expressions, v), numeric(2))
  if (type == "q" && s$type == "Z") for (g in which(valid)) {
    v <- groups$rows[[g]]
    if (anyNA(v)) next
    bounds[, g] <- ml_degenerate_bounds(bounds[, g],
      suppressWarnings(do.call(ml_kernel(name, "q"), c(list(0.5), v))),
      function(at) suppressWarnings(do.call(ml_kernel(name, "d"), c(list(at), v, list(log = TRUE)))))
  }
  bounds[, !valid] <- NA_real_
  lower <- bounds[1L, id]
  upper <- bounds[2L, id]
  if (type == "d") {
    log <- flag(args$log)
    ans[which(x < lower | x > upper)] <- if (log) -Inf else 0
    if (s$type != "R") return(ans)
    dynamic <- vapply(expressions, is.language, logical(1))
    for (i in which(dynamic & s$endpoint_closed)) {
      end <- bounds[i, id]
      hits <- which(x == end & is.finite(end))
      for (g in unique(id[hits])) {
        ld <- ml_endpoint_log_density(name, i, bounds[, g], groups$rows[[g]], function(at) {
          call_args <- args
          call_args[[1L]] <- at
          for (p in intersect(names(values), names(args))) call_args[[p]] <- groups$rows[[g]][[p]]
          call_args$log <- TRUE
          as.numeric(do.call(fun, call_args))
        })
        ans[hits[id[hits] == g]] <- if (log) ld else exp(ld)
      }
    }
    return(ans)
  }
  lower.tail <- flag(args$lower.tail)
  log.p <- flag(args$log.p)
  if (type == "p") {
    # Equality at the upper endpoint always includes all mass; equality at
    # a continuous lower endpoint has zero mass.
    low <- which(x < lower | (s$type == "R" & x == lower))
    high <- which(x >= upper)
    ans[low] <- if (log.p) { if (lower.tail) -Inf else 0 } else as.numeric(!lower.tail)
    ans[high] <- if (log.p) { if (lower.tail) 0 else -Inf } else as.numeric(lower.tail)
    return(ans)
  }
  low <- which(x == (if (log.p) -Inf else 0) & valid[id])
  high <- which(x == (if (log.p) 0 else 1) & valid[id])
  ans[low] <- (if (lower.tail) lower else upper)[low]
  ans[high] <- (if (lower.tail) upper else lower)[high]
  ans
}

# Log density at an attained moving endpoint (`side` 1 or 2) of a continuous law.
ml_endpoint_log_density <- function(name, side, bounds, values, at) {
  end <- bounds[side]
  expr <- ml_law_metadata(name)$support$endpoint_log_density[[c("lower", "upper")[side]]]
  if (!is.null(expr))
    return(if (is.character(expr)) eval(parse(text = expr), c(values, list(x = end))) else expr)
  ld <- at(end)
  if (is.finite(ld)) return(ld)
  # Smooth undeclared limits: extrapolate two nearby reference log
  # densities to remove the first-order displacement error.
  scale <- min(abs(bounds[2]-bounds[1]),
               max(1, abs(unlist(values[names(values) %in% c("sd", "sigma", "scale")]))))
  step <- max(scale * 1e-7, abs(end) * .Machine$double.eps * 2, .Machine$double.xmin)
  direction <- if (side == 1L) 1 else -1
  z <- end + direction * step
  zz <- end + direction * step * 2
  if (!(z > bounds[1] && z < bounds[2] && zz > bounds[1] && zz < bounds[2]))
    stop("Cannot resolve the endpoint density within double precision.")
  l1 <- at(z); l2 <- at(zz)
  if (is.finite(l1) && is.finite(l2)) 2*l1-l2 else l1
}

# Inference requires an identified maximizer.
ml_require_unique <- function(object) {
  if (identical(attr(object, "unique"), NA))
    stop(structure(list(message = "Inference requires a unique maximizer. Uniqueness is undetermined.",
                        call = NULL, kind = "unsupported", reason = "uniqueness-undetermined"),
                   class = c("univariateML_unsupported", "univariateML_stop", "error", "condition")))
  if (identical(attr(object, "unique"), FALSE))
    stop(structure(list(message = "Inference requires a unique maximizer; this fit has multiple maximizers.",
                        call = NULL, kind = "unsupported", reason = "non-unique"),
                   class = c("univariateML_unsupported", "univariateML_stop", "error", "condition")))
}

ml_print_outcome <- function(object) {
  if (identical(attr(object, "certified"), FALSE)) cat("Global maximum is not certified.\n")
  if (identical(attr(object, "unique"), FALSE)) {
    set <- attr(object, "maximizer_set")
    description <- if (is.null(set)) "Maximum is not unique." else attr(object, "outcome_message")
    cat(description, "\n", sep = "")
    if (!is.null(set) && any(vapply(set$pieces, function(piece) {
      !is.null(piece$axes) && any(vapply(piece$axes, function(axis) axis$lower != axis$upper, logical(1)))
    }, logical(1)))) {
      rows <- attr(object, "maximizers")
      if (nrow(rows) > 0L) {
        cat("Representative maximizers\n")
        print(rows[set$coordinates], row.names = FALSE)
      }
    }
  }
  if (identical(attr(object, "unique"), NA)) cat("Uniqueness is undetermined.\n")
}

# Preserve established diagnostics when R validation precedes the core call.
ml_classify_fit_error <- function(e, reason = "invalid-argument") {
  if (inherits(e, "univariateML_stop")) stop(e)
  if (inherits(e, "univariateML_evaluation_error")) reason <- "evaluation"
  kind <- if (reason == "evaluation") "numerical" else if (reason == "unsupported") "unsupported" else "invalid"
  e$kind <- kind
  e$reason <- reason
  class(e) <- c(if (inherits(e,"univariateML_evaluation_error")) "univariateML_evaluation_error",
                paste0("univariateML_", kind), "univariateML_stop", "error", "condition")
  stop(e)
}

ml_fit_stop <- function(..., call. = FALSE) {
  ml_classify_fit_error(simpleError(paste0(...), call = NULL), "unsupported")
}
