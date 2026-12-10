# HTTP layer. The pipeline talks to a "client" (list with $get_many) so that the
# live transport, the offline demo transport and test doubles are interchangeable.
#
# A request spec is list(url, query = list(), type = "text" | "json", headers = list()).
# client$get_many(specs) returns, per spec:
#   list(ok = TRUE,  status = 200, value = <character | parsed JSON list>, cached = <lgl>)
#   list(ok = FALSE, status = <int>, value = NULL, error = <chr>)
# It never throws for HTTP errors, so one failed enrichment call cannot abort a search.
#
# Requests for catalog pages and the registry carry no credentials: everything
# fetched there is public, so it can go into the shared cache.

USER_AGENT <- paste0("ollama-model-finder/", OMF_VERSION, " (R Shiny)")

TRANSIENT_STATUS <- c(429L, 500L, 502L, 503L, 504L)

build_request <- function(url, query = list(), headers = list(), retry = TRUE, timeout = HTTP$timeout) {
  req <- httr2::request(url)
  if (length(query)) req <- httr2::req_url_query(req, !!!query, .multi = "explode")
  if (length(headers)) req <- httr2::req_headers(req, !!!headers)
  req <- req |>
    httr2::req_user_agent(USER_AGENT) |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (retry) {
    req <- httr2::req_retry(req, max_tries = 3, max_seconds = 45,
                            is_transient = function(resp) httr2::resp_status(resp) %in% TRANSIENT_STATUS)
  }
  req
}

handle_response <- function(resp, type = "text") {
  if (inherits(resp, "error")) {
    msg <- trimws(gsub("\\s+", " ", conditionMessage(resp)))
    return(list(ok = FALSE, status = NA_integer_, value = NULL, error = paste("network error:", msg)))
  }
  status <- httr2::resp_status(resp)
  if (status >= 400) {
    msg <- switch(as.character(status),
      "401" = "authentication required (check the API key)",
      "403" = "access forbidden",
      "404" = "not found",
      "429" = "rate limit reached - try again in a few minutes",
      paste("HTTP", status))
    return(list(ok = FALSE, status = status, value = NULL, error = msg))
  }
  value <- tryCatch(
    if (type == "json") jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE)
    else httr2::resp_body_string(resp),
    error = function(e) e)
  if (inherits(value, "error")) {
    return(list(ok = FALSE, status = status, value = NULL, error = paste("unreadable response:", conditionMessage(value))))
  }
  list(ok = TRUE, status = status, value = value)
}

live_transport <- function(s) {
  resp <- tryCatch(httr2::req_perform(build_request(s$url, s$query %||% list(), s$headers %||% list())),
                   error = function(e) e)
  handle_response(resp, s$type %||% "text")
}

# Concurrent requests, compatible across httr2 versions (see the HF app's
# R/http_client.R for why the total is capped at the per-host limit).
perform_parallel <- function(reqs, per_host) {
  if ("max_active" %in% names(formals(httr2::req_perform_parallel))) {
    httr2::req_perform_parallel(reqs, on_error = "continue", progress = FALSE, max_active = per_host)
  } else {
    httr2::req_perform_parallel(reqs, pool = curl::new_pool(host_con = per_host, total_con = per_host),
                                on_error = "continue", progress = FALSE)
  }
}

# Batch of requests performed concurrently; transient failures are retried one
# by one with back-off.
live_transport_many <- function(specs) {
  reqs <- lapply(specs, function(s) build_request(s$url, s$query %||% list(), s$headers %||% list(), retry = FALSE))
  resps <- perform_parallel(reqs, per_host = HTTP$per_host)
  Map(function(resp, s) {
    res <- handle_response(resp, s$type %||% "text")
    if (!isTRUE(res$ok) && (is.na(res$status) || res$status %in% TRANSIENT_STATUS)) res <- live_transport(s)
    res
  }, resps, specs)
}

# Key of a request in the demo snapshot and the cache: URL + query + headers.
request_key <- function(s) {
  q <- s$query %||% list()
  qs <- if (length(q)) paste0("?", paste(names(q), unlist(q), sep = "=", collapse = "&")) else ""
  h <- s$headers %||% list()
  hs <- if (length(h)) paste0(" [", paste(names(h), unlist(h), sep = ": ", collapse = "; "), "]") else ""
  paste0(s$url, qs, hs)
}

# Offline transport backed by demo/fixtures.json.gz (see demo/PROVENANCE.md):
# a recorded response for every request the demo searches make.
demo_transport_factory <- function(path = file.path(app_dir(), "demo", "fixtures.json.gz")) {
  con <- gzfile(path, "rb")  # bytes as stored (UTF-8); no re-encoding through the locale
  on.exit(close(con))
  fx <- jsonlite::fromJSON(paste(readLines(con, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), simplifyVector = FALSE)$responses
  function(specs) lapply(specs, function(s) {
    hit <- fx[[request_key(s)]]
    if (is.null(hit)) return(list(ok = FALSE, status = 404L, value = NULL, error = "not available in demo data"))
    list(ok = TRUE, status = 200L, value = hit)
  })
}

# Shared disk cache: survives across user sessions and R worker processes.
make_cache <- function(dir = Sys.getenv("OMF_CACHE_DIR", file.path(tempdir(), "omf-cache"))) {
  cachem::cache_disk(dir = dir, max_age = cache_ttl_hours() * 3600, max_size = 256 * 1024^2)
}

make_client <- function(mode = c("live", "demo"), cache = NULL, transport_many = NULL) {
  mode <- match.arg(mode)
  if (is.null(transport_many)) {
    transport_many <- if (mode == "live") live_transport_many else demo_transport_factory()
  }
  stats <- new.env()
  stats$requests <- 0L
  stats$cache_hits <- 0L
  stats$errors <- character()

  key_of <- function(s) rlang::hash(list(request_key(s), s$type %||% "text"))

  remember <- function(s, res) {
    # Cache successes and definitive "not found" answers; never cache transient
    # failures (rate limits, timeouts) so a later attempt can succeed.
    if (!is.null(cache) && (isTRUE(res$ok) || identical(as.integer(res$status), 404L))) cache$set(key_of(s), res)
    if (!isTRUE(res$ok) && !identical(as.integer(res$status), 404L)) {
      stats$errors <- c(stats$errors, paste0(s$url, ": ", res$error))
    }
    c(res, cached = FALSE)
  }

  lookup <- function(s) {
    if (is.null(cache)) return(NULL)
    hit <- cache$get(key_of(s))
    if (cachem::is.key_missing(hit)) return(NULL)
    stats$cache_hits <- stats$cache_hits + 1L
    c(hit, cached = TRUE)
  }

  get_many <- function(specs) {
    out <- vector("list", length(specs))
    todo <- integer()
    for (i in seq_along(specs)) {
      hit <- lookup(specs[[i]])
      if (is.null(hit)) todo <- c(todo, i) else out[[i]] <- hit
    }
    if (length(todo)) {
      stats$requests <- stats$requests + length(todo)
      fresh <- transport_many(specs[todo])
      for (j in seq_along(todo)) out[[todo[j]]] <- remember(specs[[todo[j]]], fresh[[j]])
    }
    out
  }

  get <- function(url, query = list(), type = "text", headers = list()) {
    get_many(list(list(url = url, query = query, type = type, headers = headers)))[[1]]
  }

  list(get = get, get_many = get_many, stats = stats, mode = mode)
}
