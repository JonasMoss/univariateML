# Adapter for dev/tools/recent_families.py. Use the already built DLL.
args <- commandArgs(trailingOnly = TRUE)
suppressMessages(pkgload::load_all("univariateML-r", quiet = TRUE, compile = FALSE))
cases <- jsonlite::read_json(args[[1L]], simplifyVector = FALSE)
evaluate <- function(case) {
  fit <- tryCatch(
    do.call(paste0("ml", case$id), c(list(x = unlist(case$x)), case$held)),
    univariateML_stop = identity
  )
  if (inherits(fit, "univariateML_limit")) {
    return(list(kind = "limit", model = fit$model, estimates = as.list(fit$estimates),
                certified = fit$certified, logLik = fit$limit_loglik))
  }
  if (inherits(fit, "univariateML_nomle")) {
    return(list(kind = "nomle", reason = fit$reason, upper = fit$loglik_upper))
  }
  if (inherits(fit, "condition")) stop(case$key, " ", conditionMessage(fit))
  for (name in names(case$held)) {
    if (fit[[name]] != case$held[[name]]) stop(case$key, " changed ", name)
  }
  list(kind = "estimate", estimates = as.list(setNames(as.numeric(fit), names(fit))),
       fixed = as.list(attr(fit, "fixed")), certified = attr(fit, "certified"),
       unique = attr(fit, "unique"), logLik = as.numeric(logLik(fit)),
       density_sum = sum(dml(unlist(case$x), fit, log = TRUE)))
}
jsonlite::write_json(lapply(cases, evaluate), args[[2L]], auto_unbox = TRUE,
                     digits = NA, na = "null", null = "null")
