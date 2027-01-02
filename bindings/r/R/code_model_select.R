#' Fit multiple models and select the best fit
#'
#' Selects the best model by log-likelihood, aic, or bic.
#'
#' @param x a (non-empty) numeric vector of data values.
#' @param models a character vector containing the distribution models to
#'   select from; see `print(univariateML_models)`. The default is every family
#'   except the teaching counterexamples and those that can never be fitted with
#'   the coefficients held in `...`. For example, the g-and-k likelihood is
#'   unbounded with nothing held, but the family is tried when you hold `k`. See `default` and `can_fit` in
#'   [ml_distributions]. Families that you name are always tried.
#' @param criterion the model selection criterion. Must be one of `"AIC"`,
#'   `"BIC"`, and `"logLik"`, ignoring case. Defaults to `"AIC"`.
#' @param na.rm logical. Should missing values be removed?
#' @param type Either `"both"`, `"discrete"`, or `"continuous"`. The supplied `models`
#'   vector is restricted to the desired class.
#' @param return character length 1. "univariateML" (default) if the function
#'   should return the single best model; "all" if a data.frame
#'   of all results should be returned, sorted by decreasing model performance.
#' @param ... Additional fitting arguments, such as a required size. Numerical
#'   controls are passed only to fitters that accept them.
#' @section Selection failures:
#' If no candidate can be fitted, an `univariateML_select_failed` error
#' inherits from `univariateML_stop`. Its `failures` list is named by fitter
#' (such as `mlnorm`) and contains the original condition for each failed
#' fit and a diagnostic string for each candidate skipped before fitting.
#' The `kind` is `"select_failed"`. The `reason` is `"all-fits-failed"` when
#' at least one fit was attempted and `"no-eligible-models"` otherwise.
#' See [univariateML_outcomes].
#' @return A `skipped` attribute lists families skipped for missing required
#'   coefficients, with their reasons. The return value depends on the `return` argument.
#'    For `return = "best"` (default), `model_select` returns
#'    an object of [class][base::class] `univariateML`
#'
#'    For `return = "all"`, `model_select` returns a data.frame
#'    with the following columns:
#'     \item{`model`}{The name of the model.}
#'     \item{`d_loglik, d_aic, d_bic`}{See `loglik, aic, bic`.}
#'     \item{`p`}{Number of parameters fitted.}
#'     \item{`loglik, aic, bic`}{The negative log-likelihood at the maximum,
#'     the aic, and the bic, respectively. The minimum of each of these is noted
#'     and then subtracted from each value to give their delta versions
#'     `d_loglik, d_aic, d_bic`}. So, the model with the lowest aic will
#'     have `d_aic` of 0; the `d_aic` of all the other models shows how much higher
#'     their aics are from the minimum. The same goes with `d_loglik` and `d_bic`.
#'     \item{`certified`, `unique`}{Logical outcome flags for each estimate. `unique` may be `NA`.}
#'     \item{`ml`}{The internal code name for the model.}
#'     \item{`univariateML`}{The `univariateML` object for the model. This is
#'     `return = "all"`, this object is returned for all tested models.}
#' @examples
#' # Select among all possible continuous models.
#' model_select(precip, type = "continuous")
#'
#' # View possible models to fit.
#' print(univariateML_models)
#'
#' # Try out only gamma, Weibull, and exponential.
#' model_select(precip, c("gamma", "weibull", "exp"))
#'
#' # Fit the discrete `corbet` data to all available discrete models
#' model_select(corbet, type = "discrete", return = "all")
#'
#' @seealso
#' Johnson, N. L., Kotz, S. and Balakrishnan, N. (1995) Continuous Univariate
#' Distributions, Volume 1, Chapter 17. Wiley, New York.
#'
#' @export

model_select <- function(
    x, models = univariateML_models,
    criterion = c("AIC", "BIC", "logLik"),
    na.rm = FALSE, type = c("both", "discrete", "continuous"),
    return = c("best", "all"), ...) {
  return <- match.arg(return)
  type <- match.arg(type)

  if (missing(criterion)) criterion <- "aic"
  criterion <- match.arg(tolower(criterion[1]), choices = c("aic", "bic", "loglik"))
  criterion <- toupper(criterion)

  dots <- list(...)
  supplied <- names(dots)
  held <- names(Filter(Negate(is.null), dots))
  # The declared exceptions concern exact, unmodified samples.
  zero <- if ("zero" %in% supplied) dots[["zero"]] else "none"
  window <- !is.null(dots[["truncate"]])
  base <- !window && identical(zero, "none") && !is.matrix(x) && !inherits(x, "Surv")
  never <- function(name) {
    meta <- univariateML_metadata[[name]]
    # A missing required coefficient is reported below instead.
    base && !length(setdiff(meta$required, supplied)) &&
      !ml_can_fit(name, as.character(intersect(held, meta$names)))
  }
  default <- function(name) !identical(univariateML_metadata[[name]]$select_default, FALSE)
  if (missing(models)) models <- Filter(function(id) {
    name <- paste0("ml", id)
    default(name) && !never(name)
  }, univariateML_models)
  check_models(models)
  models <- filter_models(models, type)

  if(is.matrix(x) && NCOL(x)==2L || inherits(x,"Surv")) {
    x <- ml_interval_data(x,na.rm)
    if(all(x[,1]==x[,2]))x<-x[,1]
  }
  reasons <- lapply(models, function(id) {
    meta <- univariateML_metadata[[paste0("ml", id)]]
    if ((is.matrix(x) || inherits(x,"Surv")) &&
        !identical(meta$modifiers$censor$right$status,"certified"))
      return(paste0("censoring is not implemented for `ml",id,"`; see TASK-191 or its successor"))
    absent <- setdiff(meta$required, supplied)
    if (!length(absent)) return(NULL)
    paste(vapply(absent, function(p) {
      info <- Filter(function(q) identical(q$name, p), meta$params)[[1]]
      paste0("Missing required `", p, "` (", info$kind,
             "). Hold a value or use NULL to estimate where supported.",
             if (!is.null(info$advice)) paste0(" ", info$advice))
    }, ""), collapse=" ")
  })
  names(reasons) <- sprintf("ml%s", models)
  eligible <- vapply(reasons, is.null, logical(1))
  skipped <- unlist(reasons[!eligible])
  if (!any(eligible)) {
    heading <- "Couldn't fit any model."
    if (any(startsWith(as.character(skipped), "Missing required `"))) {
      heading <- paste(heading, "Missing required coefficients:")
    }
    details <- if (length(skipped)) paste(names(skipped), skipped, collapse = "\n")
    ml_select_stop(paste(c(heading, details), collapse = "\n"),
                   "no-eligible-models", reasons)
  }
  fit_names <- names(reasons)[eligible]
  arg_names <- if (is.null(supplied)) rep.int("", length(dots)) else supplied
  controls <- arg_names %in% c(ml_fit_controls, ml_legacy_fit_controls)
  censored <- is.matrix(x) || inherits(x, "Surv")
  fits <- lapply(stats::setNames(fit_names, fit_names), function(name) {
    f <- get(name, mode = "function")
    allowed <- if (window || censored || !identical(zero, "none")) {
      if (is.character(zero) && length(zero) == 1L && !is.na(zero))
        ml_modifier_controls(sub("^ml", "", name), zero, window, censored)
    } else {
      names(formals(get(paste0(name, "_"), mode = "function")))
    }
    args <- dots[!controls | arg_names %in% allowed]
    try(do.call(f, c(list(x, na.rm = na.rm), args)), silent = TRUE)
  })

  error_inds <- sapply(fits, function(fit) inherits(fit, "try-error"))
  if (all(error_inds)) {
    error_msgs <- vapply(fits, as.character, "")
    details <- paste0("(", names(error_msgs), ") ", error_msgs)
    if (length(skipped)) {
      details <- c(details, paste0("(", names(skipped), ") ", skipped, "\n"))
    }
    reasons[eligible] <- lapply(fits, attr, "condition")
    ml_select_stop(paste0("Couldn't fit any model.\n", paste0(details, collapse = "")),
                   "all-fits-failed", reasons)
  }

  reported <- error_inds & vapply(names(fits), function(name)
    is.matrix(x) || inherits(x, "Surv") ||
      !default(name) || never(name), logical(1))
  if (any(reported)) skipped <- c(skipped, vapply(fits[reported], as.character, ""))
  fits <- fits[!error_inds]

  if (return == "best") {
    crits <- switch(criterion,
      "LOGLIK" = -sapply(fits, stats::logLik),
      "AIC"    = sapply(fits, stats::AIC),
      "BIC"    = sapply(fits, stats::BIC)
    )
    best <- fits[[which.min(crits)]]
    attr(best, "skipped") <- skipped
    return(best)
  }

  p_vec <- sapply(fits, univariateML_df)
  fits <- data.frame(
    model = unname(sapply(fits, function(x) attr(x, "model"))),
    LOGLIK = unname(-sapply(fits, stats::logLik)),
    AIC = unname(sapply(fits, stats::AIC)),
    BIC = unname(sapply(fits, stats::BIC)),
    p = unname(p_vec),
    certified = unname(vapply(fits, function(x) isTRUE(attr(x,"certified")), logical(1))),
    unique = unname(vapply(fits, function(x) {
      flag <- attr(x, "unique", exact = TRUE)
      if (is.null(flag)) NA else flag
    }, logical(1))),
    ml = gsub("^ml", "", names(fits)),
    univariateML = I(fits),
    stringsAsFactors = FALSE
  )


  fits <- fits[order(fits[[criterion]]), , drop = FALSE]

  fits$d_logLik <- fits$LOGLIK - min(fits$LOGLIK, na.rm = TRUE)
  fits$d_AIC <- fits$AIC - min(fits$AIC, na.rm = TRUE)
  fits$d_BIC <- fits$BIC - min(fits$BIC, na.rm = TRUE)
  fits$logLik <- -fits$LOGLIK

  fits <- fits[, c(
    "model", "d_logLik", "d_AIC", "d_BIC", "logLik", "p", "AIC", "BIC", "ml", "certified", "unique", "univariateML"
  ), drop = FALSE]

  attr(fits, "skipped") <- skipped
  fits
}

ml_select_stop <- function(message, reason, failures) {
  stop(structure(
    list(message = message, call = NULL, kind = "select_failed",
         reason = reason, failures = failures),
    class = c("univariateML_select_failed", "univariateML_stop", "error", "condition")
  ))
}

filter_models <- function(models, type) {
  if (type == "both") {
    return(models)
  }
  type_ <- if (type == "continuous") "R" else "Z"
  Filter(function(model) univariateML_metadata[[paste0("ml", model)]]$support$type == type_, models)
}

check_models <- function(models) {
  is_implemented <- models %in% univariateML_models
  if (any(!is_implemented)) {
    stop(
      "The following families are not implemented: ",
      paste0(models[!is_implemented], collapse = ", "),
      ".\n See `print(univariateML_models)` for allowed values."
    )
  }
}
