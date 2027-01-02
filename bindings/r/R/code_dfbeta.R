#' Influence of each observation on the fitted coefficients
#'
#' `dfbeta()` gives the change in the estimates when one observation is left
#' out: the full estimate minus the estimate without that observation, as
#' [stats::dfbeta()] does for linear models.
#'
#' The infinitesimal type uses one fit. Row \eqn{i} is \eqn{H^{-1} s_i}, where
#' \eqn{s_i} is the score of observation \eqn{i} and \eqn{H} is the observed
#' information of the sample. This is the infinitesimal jackknife. Its error is
#' of order \eqn{n^{-2}}, while the change itself is of order \eqn{n^{-1}}. In small
#' samples the error can be as large as the change, above all for extreme
#' observations and heavy tails. Near a singular member, such as [mlsn()] near
#' symmetry, it can stay large with thousands of observations. Compare with
#' the exact type when the individual values matter.
#'
#' The infinitesimal type is available for the same fits as
#' [vcov()][vcov.univariateML] and stops otherwise. Its cross-product is the
#' sandwich covariance.
#'
#' The exact type refits the model once for each distinct observation, with the
#' same coefficients held and the same modification or truncation. It needs
#' no derivatives. It therefore also works for some fits that the infinitesimal type
#' refuses, such as those with a moving support.
#'
#' @param model A fitted `univariateML` object with a unique maximizer.
#' @param type Either `"infinitesimal"` (default) or `"exact"`.
#' @param ... Unused.
#' @return A matrix with one row per observation used in the fit, in their
#'   original order, and one named column per free coefficient.
#' @section Failures of exact refits:
#' If the sample without some observation has no estimate, the error keeps the class of
#' the fitter's error and its message names the observation. A single warning
#' tells how many refits reached a fitting restriction, are not
#' certified or are not known to have a unique maximizer.
#' @seealso [vcov.univariateML()], [bootstrapml()]
#' @examples
#' fit <- mlgamma(precip)
#' head(dfbeta(fit))
#'
#' # The cross-product is the sandwich covariance
#' crossprod(dfbeta(fit))
#' vcov(fit)
#'
#' # The observation that moves the shape the most
#' names(precip)[which.max(abs(dfbeta(fit)[, "shape"]))]
#' \donttest{
#' # Estimates without each observation
#' change <- dfbeta(fit, type = "exact")
#' head(rep(coef(fit), each = nrow(change)) - change)
#' }
#' @importFrom stats dfbeta
#' @export
dfbeta.univariateML <- function(model, type = c("infinitesimal", "exact"), ...) {
  type <- match.arg(type)
  ml_require_unique(model)
  if (type == "exact") return(ml_dfbeta_exact(model))
  result <- ml_inference(model, "observed", "Influence", scores = TRUE)
  result$scores %*% result$matrix
}

ml_dfbeta_exact <- function(model) {
  data <- attr(model, "inference_data")
  if (is.null(data)) stop("Influence requires the observations from a fitted model", call. = FALSE)
  free <- !names(model) %in% univariateML_fixed(model)
  estimate <- as.numeric(model)[free]
  columns <- names(model)[free]
  matrix_data <- is.matrix(data)
  n <- if (matrix_data) nrow(data) else length(data)
  ans <- matrix(0, n, length(columns), dimnames = list(NULL, columns))
  if (!length(columns)) return(ans)
  # Equal observations give the same refit.
  key <- if (matrix_data) paste(sprintf("%a", data[, 1L]), sprintf("%a", data[, 2L])) else data
  first <- which(!duplicated(key))
  fitter <- univariateML_to_function(model, type = "ml")
  held <- ml_refit_arguments(model)
  restricted <- uncertified <- ambiguous <- 0L
  for (i in first) {
    rest <- if (matrix_data) data[-i, , drop = FALSE] else data[-i]
    refit <- withCallingHandlers(
      tryCatch(do.call(fitter, c(list(rest), held)), error = function(e) {
        e$message <- paste0("Without observation ", i, ": ", conditionMessage(e))
        stop(e)
      }),
      univariateML_restricted = function(w) invokeRestart("muffleWarning"))
    same <- key == key[i]
    ans[same, ] <- rep(estimate - as.numeric(refit)[free], each = sum(same))
    restricted <- restricted + sum(same) * (length(attr(refit, "restricted")) > 0L)
    uncertified <- uncertified + sum(same) * !isTRUE(attr(refit, "certified"))
    ambiguous <- ambiguous + sum(same) * !isTRUE(attr(refit, "unique"))
  }
  notes <- c(
    if (restricted) paste(restricted, "reached a fitting restriction"),
    if (uncertified) paste(uncertified, "are not certified"),
    if (ambiguous) paste(ambiguous, "are not known to have a unique maximizer"))
  if (length(notes))
    warning("Of the ", n, " leave-one-out fits, ", paste(notes, collapse = ", "), call. = FALSE)
  ans
}
