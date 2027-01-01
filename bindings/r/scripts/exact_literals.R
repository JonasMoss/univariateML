# R without long double (ARM Macs) rounds more than once when it parses a
# decimal of over 15 significant digits or a large exponent. The value is then
# often off in the last place, which changes a test on a concentrated sample by
# far more than its tolerance. Hexadecimal literals are exact on every R, so the
# assembled tests use them and the sources keep their decimals.
#
# jsonlite parses with the C library, which rounds once.

exact_literals <- function(path) {
  tokens <- utils::getParseData(parse(path, keep.source = TRUE, encoding = "UTF-8"))
  tokens <- tokens[tokens$token == "NUM_CONST" & grepl("^[0-9.]+([eE][-+]?[0-9]+)?$", tokens$text), ]
  if (!nrow(tokens)) return(invisible(0L))
  parts <- regmatches(tokens$text, regexec("^([0-9]*)\\.?([0-9]*)([eE]([-+]?[0-9]+))?$", tokens$text))
  digits <- vapply(parts, function(p) nchar(sub("^0+", "", paste0(p[2L], p[3L]))), 0L)
  exponent <- vapply(parts, function(p) {
    (if (nzchar(p[5L])) as.integer(p[5L]) else 0L) - nchar(p[3L])
  }, 0L)
  # At most 15 digits and a power of ten up to 22 are exact: one rounding.
  tokens <- tokens[digits > 15L | abs(exponent) > 22L, ]
  if (!nrow(tokens)) return(invisible(0L))
  # JSON needs a digit on both sides of the point and no leading zeros.
  json <- sub("^0+([0-9])", "\\1", tokens$text)
  json <- sub("^\\.", "0.", sub("\\.([eE]|$)", ".0\\1", json))
  value <- jsonlite::fromJSON(paste0("[", paste(json, collapse = ","), "]"))
  stopifnot(is.double(value), length(value) == nrow(tokens))
  # R scales a hexadecimal by 2^n, which overflows for the very smallest values.
  keep <- is.finite(value) & value >= 2^-1020
  tokens <- tokens[keep, ]
  hex <- sprintf("%a", value[keep])
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  for (i in order(tokens$line1, tokens$col1, decreasing = TRUE)) {
    at <- tokens$line1[i]
    from <- tokens$col1[i]
    to <- tokens$col2[i]
    stopifnot(substr(lines[at], from, to) == tokens$text[i])
    lines[at] <- paste0(substr(lines[at], 1L, from - 1L), hex[i], substring(lines[at], to + 1L))
  }
  writeLines(lines, path, useBytes = TRUE)
  invisible(nrow(tokens))
}
