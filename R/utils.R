# Internal helpers. Nothing in this file is exported.

clip <- function(x, lo, hi) pmin(pmax(x, lo), hi)

# Cumulative sum inside groups. `g` must be contiguous (data sorted by group).
grp_cumsum <- function(x, g) {
  cs <- cumsum(x)
  first <- !duplicated(g)
  start <- which(first)
  offset <- c(0, cs)[start]
  cs - offset[cumsum(first)]
}

# Number of earlier rows in the same group (data sorted by group).
grp_prior_n <- function(g) grp_cumsum(rep(1, length(g)), g) - 1

# Percentile rank on a 0 to 100 scale (average ties), NA kept.
pct_rank <- function(x) {
  ok <- !is.na(x)
  out <- rep(NA_real_, length(x))
  if (any(ok)) out[ok] <- rank(x[ok], ties.method = "average") / sum(ok) * 100
  out
}

# Robust scaling used by the drift index: distance above the median in robust
# standard deviations, clipped to 0..6 and rescaled to 0..1.
robust_unit <- function(x) {
  med <- stats::median(x, na.rm = TRUE)
  mad <- 1.4826 * stats::median(abs(x - med), na.rm = TRUE)
  clip((x - med) / (mad + 1e-9), 0, 6) / 6
}

flag01 <- function(x, na = 0) {
  x <- as.numeric(x)
  x[is.na(x)] <- na
  x
}

parse_timestamp <- function(x) {
  if (inherits(x, "POSIXct")) return(x)
  if (inherits(x, "Date")) return(as.POSIXct(x, tz = "UTC"))
  x <- as.character(x)
  fmts <- c("%Y-%m-%d %H:%M:%S", "%Y-%m-%dT%H:%M:%S", "%Y-%m-%d %H:%M",
            "%m/%d/%Y %H:%M", "%m/%d/%Y %H:%M:%S", "%d/%m/%Y %H:%M",
            "%Y-%m-%d")
  for (f in fmts) {
    out <- as.POSIXct(x, format = f, tz = "UTC")
    if (!anyNA(out)) return(out)
  }
  stop("Could not parse the transaction timestamps. Use POSIXct or ",
       "'YYYY-MM-DD HH:MM:SS'.", call. = FALSE)
}

require_cols <- function(data, cols, what = "data") {
  miss <- setdiff(cols, names(data))
  if (length(miss)) {
    stop(what, " is missing required column(s): ",
         paste(miss, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

fmt_pct <- function(x, digits = 1) sprintf("%.*f%%", digits, 100 * x)
