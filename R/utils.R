`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Safe scalar extraction from nested lists returned by jsonlite (simplifyVector = FALSE).
pluck1 <- function(x, ..., default = NA) {
  keys <- c(...)
  for (k in keys) {
    if (is.null(x) || !is.list(x) || is.null(x[[k]])) return(default)
    x <- x[[k]]
  }
  if (length(x) == 0) default else x
}

as_num <- function(x) suppressWarnings(as.numeric(x %||% NA))

# Percentile rank in [0, 1] (ties get their average rank). NA stays NA.
# With one non-missing value the rank is defined as 1.
pct_rank <- function(x) {
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x)
  n <- sum(ok)
  if (n == 0) return(out)
  if (n == 1) { out[ok] <- 1; return(out) }
  out[ok] <- (rank(x[ok], ties.method = "average") - 1) / (n - 1)
  out
}

parse_time <- function(x) {
  x <- as.character(x)
  x[is.na(x) | x == ""] <- NA
  as.POSIXct(substr(x, 1, 19), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}

fmt_count <- function(x) {
  vapply(x, function(v) {
    if (is.na(v)) return("\u2013")
    if (v >= 1e9) return(sprintf("%.1fB", v / 1e9))
    if (v >= 1e6) return(sprintf("%.1fM", v / 1e6))
    if (v >= 1e3) return(sprintf("%.1fk", v / 1e3))
    format(round(v), big.mark = ",")
  }, character(1))
}

fmt_params <- function(b) {
  vapply(b, function(v) {
    if (is.na(v)) return("unknown")
    if (v >= 1) sprintf("%.1fB", v) else if (v >= 0.001) sprintf("%.0fM", v * 1000) else sprintf("%.0fK", v * 1e6)
  }, character(1))
}

fmt_pct <- function(x, digits = 0) ifelse(is.na(x), "\u2013", paste0(formatC(100 * x, format = "f", digits = digits), "%"))

# Ordinal phrasing of a percentile, e.g. 0.93 -> "93rd percentile".
ordinal_pct <- function(p) {
  n <- round(100 * p)
  suf <- if (n %% 100 %in% 11:13) "th" else switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  paste0(n, suf, " percentile")
}

collapse_and <- function(x) {
  x <- x[nzchar(x)]
  if (length(x) <= 1) return(paste(x, collapse = ""))
  paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
}

app_dir <- function() getOption("hfmf.app_dir", getwd())

format_bytes <- function(b) {
  if (is.na(b)) return("unknown")
  u <- c("B", "KB", "MB", "GB"); i <- 1
  while (b >= 1024 && i < length(u)) { b <- b / 1024; i <- i + 1 }
  sprintf(if (i == 1) "%.0f %s" else "%.1f %s", b, u[i])
}
