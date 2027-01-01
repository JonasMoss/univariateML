# Shared constructor for README-defined fully specified distributions.
ml_fit_controls <- c("tol", "iterlim")
# The remaining base adapters still validate their own pre-2.0 controls.
ml_legacy_fit_controls <- c("reltol", "abstol", "gradtol")

ml_require_data <- function(object) {
  if (isTRUE(attr(object, "frozen")))
    stop("This model was built from fixed coefficients; it has no data", call. = FALSE)
  invisible(object)
}

ml_check_frozen_call <- function(call) {
  args <- as.list(call)[-1L]
  if (length(args) && (is.null(names(args)) || any(!nzchar(names(args)))))
    stop("Without data every argument must be named", call. = FALSE)
  invisible(NULL)
}

ml_fixed_model <- function(name, supplied, call, frozen = FALSE, x = numeric()) {
  if (frozen) return(ml_build_fixed_model(name, supplied, call, TRUE, x))
  force(x)
  # Preserve established fitter diagnostics for invalid holds, observations
  # and controls. Successful models always use the density path below; the
  # legacy all-held adapter is consulted only to diagnose rejected input.
  diagnose <- function() tryCatch(
    do.call(get(paste0(if(startsWith(name,".modifier_"))sub("^\\.","",name) else name, "_"), mode = "function"), c(list(x = x), supplied)),
    error = identity)
  controls <- intersect(names(supplied), c(ml_fit_controls, ml_legacy_fit_controls))
  invalid <- vapply(supplied[controls], function(v)
    !is.numeric(v) || length(v) != 1L || !is.finite(v) || v <= 0, logical(1))
  if (any(invalid)) {
    old <- diagnose()
    if (inherits(old, "error")) stop(old)
  }
  tryCatch(ml_build_fixed_model(name, supplied, call, FALSE, x), error = function(e) {
    if (inherits(e, "univariateML_evaluation_error") && identical(e$stage, "likelihood")) {
      # Only the signed squared normal promises a pole diagnostic even
      # on direct evaluation. Other held densities keep their evaluation error.
      if (identical(name, "mlssqnorm")) {
        old <- diagnose()
        if (inherits(old, "univariateML_nomle") && identical(old$reason, "unbounded")) stop(old)
      }
      stop(e)
    }
    old <- diagnose()
    if (inherits(old, "error")) {
      if (inherits(e, "univariateML_evaluation_error") &&
          inherits(old, "univariateML_numerical")) {
        old$message <- paste(conditionMessage(e), conditionMessage(old), sep = "; ")
        class(old) <- unique(c("univariateML_evaluation_error", class(old)))
      }
      stop(old)
    }
    stop(e)
  })
}

ml_build_fixed_model <- function(name, supplied, call, frozen, x) {
  display_name <- if(startsWith(name,".modifier_")) "conditional law" else name
  evaluation_error <- function(detail, stage = "median") {
    stop(structure(list(message = paste0("`", display_name, "`: ", detail), call = NULL, stage = stage),
      class = c("univariateML_evaluation_error", "error", "condition")))
  }
  meta <- ml_law_metadata(name)
  if (frozen && length(supplied) &&
      (is.null(names(supplied)) || any(!nzchar(names(supplied)))))
    stop("Without data every argument must be named", call. = FALSE)
  if (anyDuplicated(names(supplied))) stop("Duplicate coefficient arguments", call. = FALSE)
  if (frozen && length(setdiff(names(supplied), meta$names)))
    stop("Without data supply only named coefficients", call. = FALSE)
  values <- stats::setNames(as.list(meta$simulate), meta$names)
  for (p in intersect(names(supplied), meta$names)) values[p] <- supplied[p]
  for (p in meta$params) {
    v <- values[[p$name]]
    if (!is.numeric(v) || length(v) != 1L || is.na(v))
      stop("`", display_name, "`: held `", p$name, "` must be in ", p$domain, call. = FALSE)
  }
  env <- c(values, list(inf = Inf))
  for (p in meta$params) {
    v <- values[[p$name]]
    domain <- p$domain
    if (frozen && name == "mllgser" && p$name == "theta") domain <- "[0, 1)"
    ends <- strsplit(substr(domain, 2, nchar(domain)-1), ",", fixed = TRUE)[[1]]
    bounds <- vapply(ends, function(e) eval(parse(text = e), env), numeric(1))
    valid <- (if (substr(domain, 1, 1) == "[") v >= bounds[1] else v > bounds[1]) &&
      (if (substr(domain, nchar(domain), nchar(domain)) == "]") v <= bounds[2] else v < bounds[2])
    if (!isTRUE(valid)) stop(structure(
      list(message = paste0("`", display_name, "`: held `", p$name, "` must be in ", domain), call = NULL),
      class = c("univariateML_domain_error", "simpleError", "error", "condition")))
  }
  coefficients <- unlist(values)
  if (frozen) {
    attr(coefficients,"certified") <- TRUE
    attr(coefficients,"unique") <- TRUE
  }
  obj <- univariateML_construct(coefficients, name,
    list(n = length(x), call = deparse(call)), fixed = meta$names,
    data = if (frozen) NULL else x)
  # A median evaluation also checks joint parameter constraints and lattice
  # parameters in the reference evaluator, without imposing fit_domain.
  # Quantile evaluators signal failure with NaN; an infinite median from
  # overflow (for example lnorm with a huge meanlog) is a valid answer.
  q <- suppressWarnings(qml(0.5, obj))
  if (length(q) != 1L || is.na(q))
    evaluation_error("median quantile evaluation failed: invalid held coefficients or numerical failure")
  if (frozen) {
    attr(obj, "frozen") <- TRUE
  } else {
    density <- ml_kernel(name, "d")
    ld <- do.call(density, c(list(x), values, list(log = TRUE)))
    if (anyNA(ld) || any(ld == -Inf))
      stop("`", display_name, "`: observations incompatible with held coefficients", call. = FALSE)
    ll <- sum(ld)
    if (!is.finite(ll))
      evaluation_error("nonfinite log likelihood for held coefficients", "likelihood")
    rendered <- ml_evaluated_result_(coefficients,ll)
    attr(obj, "logLik") <- ll
    attr(obj, "certified") <- attr(rendered$estimates,"certified")
    attr(obj, "unique") <- attr(rendered$estimates,"unique")
  }
  obj
}
