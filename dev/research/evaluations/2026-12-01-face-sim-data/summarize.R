# Run after both simulation groups, from the repository root.
args <- commandArgs(TRUE)
data_dir <- args[1]
figure_dir <- args[2]
data <- do.call(rbind, lapply(list.files(data_dir, "^(counts|normal)-.*[.]csv[.]gz$",
                                        full.names = TRUE), read.csv,
                             colClasses = c(message = "character", warnings = "character",
                                            kind = "character", reason = "character")))
checks <- read.csv(file.path(data_dir, "student-stops.csv"))
other <- subset(checks, t2)
keys <- function(d) paste(d$family, d$n, d$seed)
i <- match(keys(other), keys(data))
stopifnot(!anyNA(i))
data$outcome[i] <- "other escape"
data$lr[i] <- other$stop_lr
data$density_lr[i] <- other$stop_density_lr
data$loc[i] <- other$stop_loc
data$scale[i] <- other$stop_scale
data$tau[i] <- other$stop_tau
cells <- split(data, list(data$family, data$truth, data$n), drop = TRUE)
families <- c("nbinom", "lst", "std")
cells <- cells[order(match(vapply(cells, function(d) d$family[1], ""), families),
                     vapply(cells, function(d) d$truth[1], 0),
                     vapply(cells, function(d) d$n[1], 0))]
p_tail <- c(.90, .95, .99)
q_bar <- function(p) pmax(qnorm(p), 0)^2
half_normal_mean <- 1 / sqrt(2 * pi)
lst_limit_sd <- sqrt(.5 + (.5 - half_normal_mean^2) / 1.5)
lst_lr_correlation <- -(1.5 * half_normal_mean) / (sqrt(1.5 * 1.25) * lst_limit_sd)
write.csv(data.frame(escape = .5, maximum_mcse = .5 / sqrt(3000),
                     lr90 = q_bar(.9), lr95 = q_bar(.95), lr99 = q_bar(.99),
                     location_mean = 0, location_sd = 1,
                     lst_scale_mean = -half_normal_mean / sqrt(1.5),
                     lst_scale_sd = lst_limit_sd, lst_lr_correlation = lst_lr_correlation,
                     std_scale_mean = 0, std_scale_sd = sqrt(.5), std_lr_correlation = 0,
                     t_edgeworth_coefficient = dnorm(0) * 3 * sqrt(6) / 2),
          file.path(data_dir, "limits.csv"), row.names = FALSE)
q_scale <- function(p) {
  cdf <- function(x) {
    pnorm(sqrt(2) * x) / 2 +
      integrate(function(z) pnorm(sqrt(2) * (x + z / sqrt(1.5))) * dnorm(z),
                0, Inf, rel.tol = 1e-10)$value
  }
  vapply(p, function(prob) uniroot(function(x) cdf(x) - prob, c(-12, 12))$root, 0)
}
loc_scale <- function(d) {
  location <- if (d$family[1] == "nbinom") (d$loc - d$truth) / sqrt(d$truth) else d$loc
  cbind(location = sqrt(d$n) * location, scale = sqrt(d$n) * (d$scale - 1))
}
summaries <- lapply(cells, function(d) {
  stopifnot(nrow(d) == 3000, !anyDuplicated(d$seed))
  escape <- d$outcome == "escape"
  estimate <- d$outcome == "estimate"
  missing <- is.na(d$lr)
  tail <- vapply(q_bar(p_tail), function(cut) sum(d$lr > cut, na.rm = TRUE), 0)
  p <- mean(escape)
  scaled <- loc_scale(d)
  loc <- scaled[, "location"]
  scale <- scaled[, "scale"]
  scale[!is.finite(scale)] <- NA_real_
  correction <- .5 + dnorm(0) * (6 / sqrt(24) + 1728 / (6 * 24^(3/2))) / sqrt(d$n[1])
  data.frame(family = d$family[1], truth = d$truth[1], n = d$n[1], B = nrow(d),
             escapes = sum(escape), estimates = sum(estimate), other_escape = sum(d$outcome == "other escape"),
             failures = sum(missing),
             uncertified_escape = sum(escape & !d$certified, na.rm = TRUE),
             uncertified_estimate = sum(estimate & !d$certified, na.rm = TRUE),
             frequency = p, mcse = sqrt(p * (1-p) / nrow(d)),
             local_face = sum(d$face), escape_positive = sum(escape & !d$face),
             estimate_nonpositive = sum(estimate & d$face),
             edgeworth = if (d$family[1] == "nbinom") NA else correction,
             tail90 = tail[1], tail95 = tail[2], tail99 = tail[3],
             loc_mean = mean(loc, na.rm = TRUE), loc_sd = sd(loc, na.rm = TRUE),
             scale_mean = mean(scale, na.rm = TRUE), scale_sd = sd(scale, na.rm = TRUE),
             scale_lr_correlation = if (all(is.na(scale))) NA else
               cor(scale, d$lr, use = "complete.obs"),
             negative = sum(d$lr < -1e-8, na.rm = TRUE),
             ll_disagreement = sum(abs(d$lr - d$density_lr) > 1e-7, na.rm = TRUE),
             max_ll_disagreement = max(abs(d$lr - d$density_lr), na.rm = TRUE),
             warnings = sum(nzchar(d$warnings)),
             max_nbinom_mean_difference = if (d$family[1] == "nbinom")
               max(abs(d$loc - d$loc0), na.rm = TRUE) else NA)
})
summary <- do.call(rbind, summaries)
write.csv(summary, file.path(data_dir, "summary.csv"), row.names = FALSE)
failures <- data[data$outcome == "failure", ]
write.csv(failures, file.path(data_dir, "failures.csv"), row.names = FALSE)
write.csv(subset(data, outcome == "other escape"), file.path(data_dir, "other-escapes.csv"),
          row.names = FALSE)
anomalies <- subset(data, outcome != "failure" &
  ((outcome == "escape" & !face) | (outcome == "estimate" & face) |
     (!is.na(lr) & lr < -1e-8) | (!is.na(density_lr) & abs(lr-density_lr) > 1e-7)))
write.csv(anomalies, file.path(data_dir, "diagnostics.csv"), row.names = FALSE)
normal <- subset(data, group == "normal")
pair <- merge(subset(normal, family == "lst"), subset(normal, family == "std"),
              by = c("n", "seed"), suffixes = c(".lst", ".std"))
write.csv(subset(pair, outcome.lst != outcome.std |
                   (!is.na(lr.lst) & !is.na(lr.std) & abs(lr.lst-lr.std) > 1e-7)),
          file.path(data_dir, "student-disagreements.csv"), row.names = FALSE)

# Quantiles of the available observations, with all mass at zero retained.
# Crop the far right tail so the target quantiles remain visible.
p <- seq(.01, .995, length.out = 180)
png(file.path(figure_dir, "lr-qq.png"), width = 1300, height = 650, res = 120)
par(mfrow = c(2, 3), mar = c(3.7, 3.7, 2.4, 0.7), mgp = c(2.3, .7, 0))
palette <- hcl.colors(5, "Dark 3")
sizes <- sort(unique(data$n))
for (description in c("Poisson 0.5", "Poisson 2", "Poisson 10", "lst", "std")) {
  chosen <- if (startsWith(description, "Poisson"))
    subset(data, family == "nbinom" & truth == as.numeric(sub("Poisson ", "", description)))
  else subset(data, family == description)
  plot(0:7, 0:7, type = "n", xlab = "Chi-bar quantile", ylab = "Observed LR quantile",
       main = description)
  abline(0, 1, lty = 2, col = "grey45")
  for (n in sort(unique(chosen$n))) {
    lr <- chosen$lr[chosen$n == n]
    lines(q_bar(p), quantile(lr, p, na.rm = TRUE, type = 1),
          col = palette[match(n, sizes)], lwd = 1.5)
  }
}
plot.new()
legend("center", legend = paste("n =", sizes), col = palette, lty = 1, lwd = 2, bty = "n")
invisible(dev.off())

png(file.path(figure_dir, "nuisance-qq.png"), width = 1300, height = 830, res = 120)
par(mfrow = c(2, 3), mar = c(4.2, 4.0, 2.4, 0.7), mgp = c(2.4, .7, 0))
for (mu in c(.5, 2, 10)) {
  ref <- qnorm(p)
  plot(c(-3.2, 3.2), c(-3.2, 3.2), type = "n", xlab = "Standard normal quantile",
       ylab = "Observed scaled-error quantile", main = paste("Poisson mean", mu))
  abline(0, 1, lty = 2, col = "grey45")
  for (n in sizes) {
    d <- subset(data, data$n == n & family == "nbinom" & truth == mu)
    if (!nrow(d)) next
    v <- loc_scale(d)[, "location"]
    lines(ref, quantile(v, p, na.rm = TRUE, type = 1), col = palette[match(n, sizes)], lwd = 1.5)
  }
}
lst_scale <- q_scale(p)
for (quantity in c("location", "lst scale", "std scale")) {
  ref <- switch(quantity, location = qnorm(p), "lst scale" = lst_scale,
                "std scale" = qnorm(p) / sqrt(2))
  plot(c(-3.2, 2.8), c(-3.2, 2.8), type = "n", xlab = "Limit quantile",
       ylab = "Observed scaled-error quantile", main = quantity)
  abline(0, 1, lty = 2, col = "grey45")
  for (n in sizes) {
    fitter <- if (quantity == "std scale") "std" else "lst"
    d <- subset(data, data$n == n & family == fitter)
    if (!nrow(d)) next
    v <- loc_scale(d)[, if (quantity == "location") "location" else "scale"]
    v <- v[is.finite(v)]
    lines(ref, quantile(v, p, na.rm = TRUE, type = 1), col = palette[match(n, sizes)], lwd = 1.5)
  }
}
invisible(dev.off())

table_lines <- function(frame, columns, labels, formats) {
  cat("|", paste(labels, collapse = " | "), "|\n")
  cat("|", paste(rep("---", length(labels)), collapse = " | "), "|\n")
  for (i in seq_len(nrow(frame))) {
    values <- mapply(function(column, format) {
      value <- frame[[column]][i]
      if (is.na(value)) "—" else sprintf(format, value)
    }, columns, formats)
    cat("|", paste(values, collapse = " | "), "|\n")
  }
}
sink(file.path(data_dir, "tables.md"))
cat("## Escape outcomes\n\n")
table_lines(summary, c("family","truth","n","escapes","estimates","other_escape","failures","frequency","mcse",
                       "local_face","edgeworth"),
            c("Fitter","Truth","n","Normal/Poisson escape","Estimate","Other escape","Failure","Face frequency","MCSE",
              "Nonpositive score","t correction"),
            c("%s","%g","%d","%d","%d","%d","%d","%.4f","%.4f","%d","%.4f"))
cat("\n## Likelihood-ratio tails\n\n")
tails <- summary
for (label in c("tail90", "tail95", "tail99")) {
  lo <- tails[[label]] / tails$B
  hi <- (tails[[label]] + tails$failures) / tails$B
  tails[[label]] <- ifelse(lo == hi, sprintf("%.4f", lo), sprintf("%.4f–%.4f", lo, hi))
}
table_lines(tails, c("family","truth","n","tail90","tail95","tail99"),
            c("Fitter","Truth","n",sprintf("LR > %.4f", q_bar(p_tail))),
            c("%s","%g","%d","%s","%s","%s"))
cat("\n## Scaled nuisance errors\n\n")
table_lines(summary, c("family","truth","n","loc_mean","loc_sd","scale_mean","scale_sd",
                       "scale_lr_correlation"),
            c("Fitter","Truth","n","Location mean","Location SD","Scale mean","Scale SD",
              "Scale/LR correlation"),
            c("%s","%g","%d","%.4f","%.4f","%.4f","%.4f","%.4f"))
sink()
