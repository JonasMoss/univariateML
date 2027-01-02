#' Covariance matrix of fitted coefficients
#'
#' The default sandwich covariance uses individual score contributions and
#' observed information. Under appropriate regularity conditions it estimates
#' uncertainty for the best-fitting member even when the model is misspecified;
#' it generally needs a larger sample. Observed covariance is the inverse
#' observed information and assumes the model is correctly specified.
#' Both describe the free coefficients in their natural parameter coordinates,
#' conditional on held coefficients. Availability and conditions depend on the
#' family and parameter regime; each family's dossier (`README.md` of its
#' distribution folder in the package's C++ source) lists them under
#' `inference_numeric`.
#' A condition number is scale dependent. Large values indicate sensitivity
#' to numerical error, and covariance can also be unreliable near singular
#' members or for heavy-tailed data even when no warning is issued.
#' Robust inference additionally needs independent observations, a well-defined
#' pseudo-true parameter, finite score variance, nonsingular sensitivity and
#' suitable large-sample estimator asymptotics; the method does not establish
#' those assumptions or finite-sample coverage.
#'
#' @param object A fitted `univariateML` object.
#' @param type Either `"sandwich"` (default) or `"observed"`.
#' @param ... Unused.
#' @return A named covariance matrix with attributes `type`, `held`,
#'   `condition` (the observed-information eigenvalue condition number in
#'   natural coordinates), and `validity_conditions`.
#' @examples
#' fit <- mlnorm(c(-1, 0, 0.4, 1, 2))
#' vcov(fit)
#' vcov(fit, type = "observed")
#' @export
vcov.univariateML <- function(object, type = c("sandwich", "observed"), ...) {
  ml_require_unique(object)
  type <- match.arg(type)
  result <- ml_inference(object, type, "Covariance")
  ans <- result$matrix
  attr(ans, "type") <- type
  attr(ans, "held") <- univariateML_fixed(object)
  attr(ans, "condition") <- result$condition
  attr(ans, "validity_conditions") <- result$validity
  ans
}

# Covariance, and on request the score of each observation, in the free
# coefficients. `what` names the quantity in errors. vcov and dfbeta share
# these checks, so they are available for the same fits.
ml_inference <- function(object, type, what, scores = FALSE) {
  if (isTRUE(attr(object,"censored")) || !is.null(attr(object,"truncate")) ||
      (!is.null(attr(object,"zero")) && attr(object,"zero")!="none"))
    stop(what, " for modified or censored fits is not implemented", call. = FALSE)
  data <- attr(object, "inference_data")
  if (is.null(data)) stop(what, " requires the observations from a fitted model", call. = FALSE)
  free <- attr(object, "inference_free")
  if (is.null(free) || !identical(names(free), names(object)))
    stop(what, " requires the original coefficient order and free mask", call. = FALSE)
  if (length(attr(object, "restricted")))
    stop(what, " unavailable at a fitting restriction", call. = FALSE)
  result <- univariateML_inference_cpp(data, substring(univariateML_name(object), 3L),
                                      as.numeric(object), free, type == "sandwich", scores)
  reasons <- c("ok", "invalid parameters", "invalid observation", "empty sample",
               "unavailable coefficient subset", "nonfinite or numerical failure", "singular information",
               "ill-conditioned information", "too many coefficients", "indefinite information",
               "family unavailable", "regime unavailable", "boundary or limit fit")
  if (result$status != 0L) {
    reason <- reasons[result$status + 1L]
    stop(what, " unavailable: ", reason, if (nzchar(result$validity)) paste0("; ", result$validity), call. = FALSE)
  }
  if (result$condition > 1e6)
    warning("Observed information is poorly conditioned in natural coordinates; ", tolower(what),
            " may be numerically sensitive", call. = FALSE)
  coefficients <- names(object)[free]
  dimnames(result$matrix) <- list(coefficients, coefficients)
  if (scores) dimnames(result$scores) <- list(NULL, coefficients)
  result
}
