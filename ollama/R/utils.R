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

app_dir <- function() getOption("omf.app_dir", getwd())

format_bytes <- function(b) {
  if (is.na(b)) return("unknown")
  u <- c("B", "KB", "MB", "GB"); i <- 1
  while (b >= 1024 && i < length(u)) { b <- b / 1024; i <- i + 1 }
  sprintf(if (i == 1) "%.0f %s" else "%.1f %s", b, u[i])
}

# ---- Ollama page values ------------------------------------------------------

# "46.4M" pulls, "58" tags -> numbers. Ollama rounds pulls to one decimal.
parse_count <- function(x) {
  x <- toupper(gsub("[,[:space:]]", "", as.character(x)))
  mult <- ifelse(grepl("K$", x), 1e3, ifelse(grepl("M$", x), 1e6, ifelse(grepl("B$", x), 1e9, 1)))
  suppressWarnings(as.numeric(sub("[KMB]$", "", x)) * mult)
}

# "5.2GB", "523MB" -> gigabytes, as the page prints them (decimal units). "-" -> NA.
# Some tags list a range ("6.6GB - 9.5GB": the same tag has several builds);
# the upper bound is used, so a memory check errs on the safe side.
parse_size_gb <- function(x) {
  one <- function(v) {
    v <- toupper(gsub("[[:space:]]", "", v))
    num <- suppressWarnings(as.numeric(sub("[KMGT]?B$", "", v)))
    div <- if (grepl("TB$", v)) 1e-3 else if (grepl("GB$", v)) 1 else if (grepl("MB$", v)) 1e3 else if (grepl("KB$", v)) 1e6 else NA
    num / div
  }
  vapply(as.character(x), function(v) {
    if (is.na(v)) return(NA_real_)
    parts <- strsplit(v, "-", fixed = TRUE)[[1]]
    vals <- vapply(parts, one, numeric(1))
    if (!length(vals) || all(is.na(vals))) NA_real_ else max(vals, na.rm = TRUE)
  }, numeric(1), USE.NAMES = FALSE)
}

# Context-window labels ("40K", "1M", "2K") -> tokens. K and M are read as
# 1024 and 1024^2; only the order matters for ranking and filtering, which
# compare labels on the same scale.
parse_context <- function(x) {
  x <- toupper(gsub("[[:space:]]", "", as.character(x)))
  mult <- ifelse(grepl("K$", x), 1024, ifelse(grepl("M$", x), 1024^2, 1))
  suppressWarnings(as.numeric(sub("[KM]$", "", x)) * mult)
}

fmt_context <- function(tokens) {
  vapply(tokens, function(t) {
    if (is.na(t)) return("–")
    if (t >= 1024^2) return(sprintf("%gM", round(t / 1024^2, 1)))
    if (t >= 1024) return(sprintf("%gK", round(t / 1024, 1)))
    format(t)
  }, character(1))
}

fmt_gb <- function(gb) {
  vapply(gb, function(v) {
    if (is.na(v)) return("–")
    if (v < 1) sprintf("%.0f MB", v * 1000) else sprintf("%.1f GB", v)
  }, character(1))
}

# "Oct 10, 2025 8:18 PM UTC" (library list) or "October 17, 2026" (search cards).
parse_page_time <- function(x) {
  x <- trimws(sub("^Updated\\s+", "", as.character(x)))
  old <- Sys.getlocale("LC_TIME")
  on.exit(Sys.setlocale("LC_TIME", old), add = TRUE)
  suppressWarnings(Sys.setlocale("LC_TIME", "C"))
  out <- as.POSIXct(x, format = "%b %d, %Y %I:%M %p UTC", tz = "UTC")
  miss <- is.na(out)
  out[miss] <- as.POSIXct(x[miss], format = "%B %d, %Y", tz = "UTC")
  out
}

# Model and tag names as the library uses them (e.g. "qwen3", "qwen3:8b-q8_0").
# Anything else is dropped by the parsers, so names are safe in URLs and markup.
valid_name <- function(x) !is.na(x) & grepl("^[A-Za-z0-9][A-Za-z0-9._-]*(:[A-Za-z0-9._-]+)?$", x)

model_url <- function(name) paste0(OLLAMA_SITE, "/library/", name)
