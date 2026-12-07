# SMDs use nonmissing observations and a fixed reference distribution.
balance_smd <- function(x, group, ref, ref_group, options, binary = FALSE) {
  lev <- levels(group)
  a <- x[which(group == lev[1] & !is.na(x))]
  b <- x[which(group == lev[2] & !is.na(x))]
  ra <- ref[which(ref_group == lev[1] & !is.na(ref))]
  rb <- ref[which(ref_group == lev[2] & !is.na(ref))]
  if (!length(a) || !length(b)) return(NA_real_)
  variance <- function(z) {
    if (!length(z)) return(NA_real_)
    if (binary) mean(z) * (1 - mean(z)) else stats::var(z)
  }
  v <- switch(options$smd_denom,
    pooled = (variance(ra) + variance(rb)) / 2,
    treated = variance(rb),
    control = variance(ra))
  d <- mean(b) - mean(a)
  if (is.na(v)) return(NA_real_)
  ans <- if (v == 0 && d == 0) 0 else d / sqrt(v)
  if (options$smd_absolute) abs(ans) else ans
}

format_balance_smd <- function(x, group, ref, ref_group, displayed_levels, options) {
  fmt <- function(z) {
    if (is.na(z)) return(options$na_text)
    if (is.infinite(z)) return(as.character(z))
    formatC(z, format = "f", digits = options$smd_digits)
  }
  if (inherits(x, "Surv") || is.matrix(x) || is.list(x)) {
    return(rep("", length(displayed_levels)))
  }
  if (is.numeric(x) && !is.factor(x)) {
    return(c(fmt(balance_smd(x, group, ref, ref_group, options)),
             rep("", length(displayed_levels) - 1L)))
  }
  if (!(is.factor(x) || is.character(x) || is.logical(x))) {
    return(rep("", length(displayed_levels)))
  }
  lev <- as.character(displayed_levels)
  if (length(lev) == 1L && lev == "") {
    candidates <- if (is.logical(x)) "TRUE" else levels(as.factor(x))
    if (length(candidates) == 1L) lev <- candidates
    else if (length(candidates) == 2L) lev <- candidates[2L]
    else return("")
  }
  vapply(lev, function(l) {
    fmt(balance_smd(as.numeric(as.character(x) == l), group,
                    as.numeric(as.character(ref) == l), ref_group,
                    options, binary = TRUE))
  }, character(1), USE.NAMES = FALSE)
}
