# HTTP layer. The pipeline talks to a "client" (list with $get) so that the live
# transport, the offline demo transport and test doubles are interchangeable.
#
# client$get(url, query, type) returns:
#   list(ok = TRUE,  status = 200, value = <parsed JSON list | character>, cached = <lgl>)
#   list(ok = FALSE, status = <int>, value = NULL, error = <chr>)
# It never throws for HTTP errors, so one failed enrichment call cannot abort a search.

USER_AGENT <- paste0("hf-model-finder/", HFMF_VERSION, " (R Shiny; +https://huggingface.co)")

# `hf_token`: NULL means the server's HF_TOKEN (if set); a string is used as is,
# so a visitor's token (R/visitor_token.R) never falls back to the server's.
resolve_hf_token <- function(hf_token = NULL) if (is.null(hf_token)) Sys.getenv("HF_TOKEN") else hf_token

auth_headers <- function(url, hf_token = NULL) {
  if (startsWith(url, HF_ENDPOINT)) {
    tok <- resolve_hf_token(hf_token)
    if (nzchar(tok)) return(list(Authorization = paste("Bearer", tok)))
  } else if (startsWith(url, GH_ENDPOINT)) {
    tok <- Sys.getenv("GITHUB_PAT", Sys.getenv("GITHUB_TOKEN"))
    h <- list(Accept = "application/vnd.github+json", `X-GitHub-Api-Version` = "2022-11-28")
    if (nzchar(tok)) h$Authorization <- paste("Bearer", tok)
    return(h)
  }
  list()
}

# Query values: logicals become "true"/"false"; vectors are sent as repeated keys
# (expand=a&expand=b), which is how huggingface_hub encodes list parameters.
normalise_query <- function(query) {
  lapply(query, function(v) if (is.logical(v)) tolower(as.character(v)) else v)
}

TRANSIENT_STATUS <- c(429L, 500L, 502L, 503L, 504L)

build_request <- function(url, query = list(), retry = TRUE, hf_token = NULL) {
  req <- httr2::request(url)
  if (length(query)) req <- httr2::req_url_query(req, !!!normalise_query(query), .multi = "explode")
  hdr <- auth_headers(url, hf_token)
  if (length(hdr)) req <- httr2::req_headers(req, !!!hdr)
  req <- req |>
    httr2::req_user_agent(USER_AGENT) |>
    httr2::req_timeout(30) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (retry) {
    req <- httr2::req_retry(req, max_tries = 3, max_seconds = 45,
                            is_transient = function(resp) httr2::resp_status(resp) %in% TRANSIENT_STATUS)
  }
  req
}

live_transport <- function(url, query = list(), type = "json", hf_token = NULL) {
  resp <- tryCatch(httr2::req_perform(build_request(url, query, hf_token = hf_token)), error = function(e) e)
  handle_response(resp, type)
}

# Concurrent requests, compatible across httr2 versions. httr2 1.0.x takes a curl
# `pool` (per-host and total limits); later versions replaced it with
# `max_active` (total limit only), so there the total is capped at the per-host
# limit, which keeps "at most `per_host` requests per host" true for both.
perform_parallel <- function(reqs, per_host) {
  if ("max_active" %in% names(formals(httr2::req_perform_parallel))) {
    httr2::req_perform_parallel(reqs, on_error = "continue", progress = FALSE, max_active = per_host)
  } else {
    httr2::req_perform_parallel(reqs, pool = curl::new_pool(host_con = per_host, total_con = 2L * per_host),
                                on_error = "continue", progress = FALSE)
  }
}

# Batch of requests performed concurrently (at most 6 per host). Requests that
# fail transiently are retried one by one with back-off via live_transport().
live_transport_many <- function(specs, hf_token = NULL) {
  reqs <- lapply(specs, function(s) build_request(s$url, s$query %||% list(), retry = FALSE, hf_token = hf_token))
  resps <- perform_parallel(reqs, per_host = 6L)
  Map(function(resp, s) {
    res <- handle_response(resp, s$type %||% "json")
    if (!isTRUE(res$ok) && (is.na(res$status) || res$status %in% TRANSIENT_STATUS)) {
      res <- live_transport(s$url, s$query %||% list(), s$type %||% "json", hf_token = hf_token)
    }
    res
  }, resps, specs)
}

handle_response <- function(resp, type = "json") {
  if (inherits(resp, "error")) {
    msg <- trimws(gsub("\\s+", " ", conditionMessage(resp)))
    return(list(ok = FALSE, status = NA_integer_, value = NULL, error = paste("network error:", msg)))
  }
  status <- httr2::resp_status(resp)
  if (status >= 400) {
    msg <- switch(as.character(status),
      "401" = "authentication required (gated or private repo)",
      "403" = "access forbidden (gated repo or rate limit)",
      "404" = "not found",
      "429" = "rate limit reached - try again in a few minutes, or use a Hugging Face token",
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

# Offline transport backed by demo/fixtures.json (see demo/PROVENANCE.md).
demo_transport_factory <- function(path = file.path(app_dir(), "demo", "fixtures.json")) {
  fx <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  function(url, query = list(), type = "json") {
    key <- demo_key(url, query)
    if (is.null(key) || is.null(fx[[key]])) {
      return(list(ok = FALSE, status = 404L, value = NULL, error = "not available in demo data"))
    }
    list(ok = TRUE, status = 200L, value = fx[[key]])
  }
}

demo_key <- function(url, query) {
  path <- sub(paste0("^", HF_ENDPOINT), "", url)
  if (path == "/api/models") {
    if (!is.null(query$filter)) return(paste0("list:filter:", query$filter))
    return(paste0("list:", query$pipeline_tag %||% "", ":", query$sort %||% ""))
  }
  m <- regmatches(path, regexec("^/api/datasets/(.+)/leaderboard$", path))[[1]]
  if (length(m) == 2) return(paste0("leaderboard:", m[2]))
  m <- regmatches(path, regexec("^/api/models/(.+)$", path))[[1]]
  if (length(m) == 2) return(paste0("detail:", m[2]))
  m <- regmatches(path, regexec("^/(.+?/[^/]+)/resolve/main/(.+)$", path))[[1]]
  if (length(m) == 3) return(paste0("file:", m[2], "/", m[3]))
  if (startsWith(url, GH_ENDPOINT)) return(paste0("github:", sub(paste0("^", GH_ENDPOINT, "/repos/"), "", url)))
  NULL
}

# Shared disk cache: survives across user sessions and R worker processes, which
# is what keeps a multi-user deployment inside Hugging Face's per-IP quota.
make_cache <- function(dir = Sys.getenv("HFMF_CACHE_DIR", file.path(tempdir(), "hfmf-cache"))) {
  cachem::cache_disk(dir = dir, max_age = cache_ttl_hours() * 3600, max_size = 512 * 1024^2)
}

# `hf_token`: see resolve_hf_token(). A client built with a visitor's token must
# not be given the shared cache (see job_client_spec()).
make_client <- function(mode = c("live", "demo"), cache = NULL, transport = NULL,
                        transport_many = NULL, hf_token = NULL) {
  mode <- match.arg(mode)
  if (is.null(transport)) {
    if (mode == "live") {
      transport <- function(url, query = list(), type = "json") live_transport(url, query, type, hf_token = hf_token)
      if (is.null(transport_many)) transport_many <- function(specs) live_transport_many(specs, hf_token = hf_token)
    } else {
      transport <- demo_transport_factory()
    }
  }
  if (is.null(transport_many)) {
    transport_many <- function(specs) lapply(specs, function(s) transport(s$url, s$query %||% list(), s$type %||% "json"))
  }
  stats <- new.env()
  stats$requests <- 0L
  stats$cache_hits <- 0L
  stats$errors <- character()

  key_of <- function(s) rlang::hash(list(s$url, s$query %||% list(), s$type %||% "json"))

  remember <- function(s, res) {
    # Cache successes and definitive "not found" answers; never cache transient
    # failures (rate limits, timeouts) so a later attempt can succeed.
    if (!is.null(cache) && (isTRUE(res$ok) || identical(as.integer(res$status), 404L))) {
      cache$set(key_of(s), res)
    }
    if (!isTRUE(res$ok) && !identical(as.integer(res$status), 404L)) {
      stats$errors <- c(stats$errors, paste0(sub(HF_ENDPOINT, "", s$url, fixed = TRUE), ": ", res$error))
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

  get <- function(url, query = list(), type = "json") {
    get_many(list(list(url = url, query = query, type = type)))[[1]]
  }

  list(get = get, get_many = get_many, stats = stats, mode = mode)
}
