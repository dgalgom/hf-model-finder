# Data pipeline: library -> pool filters -> per-model enrichment (tags, cloud
# usage tier, licence) -> post-enrichment filters -> raw signals.
# Scoring (weights) is applied afterwards, so moving a weight slider never
# triggers network calls.

library_spec <- function() list(url = paste0(OLLAMA_SITE, "/library"), type = "text")
tags_spec <- function(name) list(url = paste0(model_url(name), "/tags"), type = "text")
manifest_spec <- function(name, ref) list(url = sprintf("%s/v2/library/%s/manifests/%s", OLLAMA_REGISTRY, name, ref), type = "json")
blob_spec <- function(name, digest) list(url = sprintf("%s/v2/library/%s/blobs/%s", OLLAMA_REGISTRY, name, digest), type = "text")
cloud_search_spec <- function(page = 1L) {
  if (page == 1L) list(url = paste0(OLLAMA_SITE, "/search"), query = list(c = "cloud"), type = "text")
  else list(url = paste0(OLLAMA_SITE, "/search"), query = list(page = page, c = "cloud"), type = "text",
            headers = list(`HX-Request` = "true"))  # later pages load through htmx
}

fetch_library <- function(client) {
  r <- client$get_many(list(library_spec()))[[1]]
  if (!isTRUE(r$ok)) stop("Could not read the Ollama library (ollama.com/library): ", r$error, call. = FALSE)
  parse_library(r$value)
}

# Usage tier and context of every cloud model, from the cloud search pages.
fetch_cloud_cards <- function(client, max_pages = 10L) {
  out <- list(); page <- 1L
  while (!is.na(page) && page <= max_pages) {
    r <- client$get_many(list(cloud_search_spec(page)))[[1]]
    if (!isTRUE(r$ok)) break
    p <- parse_search_cards(r$value)
    out[[length(out) + 1]] <- p$cards
    page <- p$next_page
  }
  cards <- do.call(rbind, out)
  if (is.null(cards)) cards <- data.frame(name = character(), usage = character(), context_label = character())
  cards$price_tier <- unname(PRICE_TIERS[cards$usage])
  cards[!duplicated(cards$name), , drop = FALSE]
}

# ---- tag choice -------------------------------------------------------------

# Tag-name tokens that mark a quantization or a platform-specific build
# (checked against the tags of the library's most pulled models, Dec 2026):
# q4_K_M, q8_0, iq2_xs, fp16, bf16, int4, mxfp8, nvfp4, qat, mlx (Apple silicon).
QUANT_RE <- "(^|[-_])(i?q[1-8](_[0-9a-z]+)*|(mx|nv)?fp[0-9]+|b?f16|int[0-9]+|qat|mlx)($|[-_])"

tag_suffix <- function(tag) sub("^[^:]*:", "", tag)
is_quant_tag <- function(tag) grepl(QUANT_RE, tag_suffix(tag), ignore.case = TRUE)

# Name for direct calls to https://ollama.com/api. The app, CLI and local API
# use the ":cloud" tag (e.g. gemma4:cloud); direct API calls use the names that
# GET https://ollama.com/api/tags lists (e.g. gemma4:31b), per
# docs.ollama.com/cloud/models. A cloud tag is matched to that list by its
# size suffix ("gpt-oss:20b-cloud" -> "gpt-oss:20b"), else by being the only
# listed name of that model, else by the bare model name. NA if none matches.
cloud_api_name <- function(tag, api_names) {
  vapply(tag, function(t) {
    if (is.na(t)) return(NA_character_)
    base <- sub(":.*$", "", t)
    suf <- sub("-?cloud$", "", tag_suffix(t))
    cand <- api_names[sub(":.*$", "", api_names) == base]
    want <- if (nzchar(suf)) paste0(base, ":", suf) else base
    if (want %in% cand) return(want)
    if (length(cand) == 1) return(cand)
    if (base %in% cand) return(base)
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

cloud_api_tags_spec <- function() list(url = paste0(OLLAMA_SITE, "/api/tags"), type = "json")

# Names of the models the cloud API serves (no key needed to list them).
fetch_cloud_api_names <- function(client) {
  r <- client$get_many(list(cloud_api_tags_spec()))[[1]]
  if (!isTRUE(r$ok)) return(character())
  n <- vapply(r$value[["models"]] %||% list(), function(m) as.character(m[["name"]] %||% NA), "")
  n[valid_name(n)]
}

# Picks the tag a model is ranked on. Returns list(row, note, reason); `row`
# is NULL (and `reason` says why) when no tag satisfies the constraints.
choose_tag <- function(tags, run_on, memory_gb = NA_real_, min_context = 0) {
  none <- function(reason) list(row = NULL, note = "", reason = reason)
  ctx_ok <- function(d) is.na(min_context) || min_context <= 0 | (!is.na(d$context) & d$context >= min_context)
  ctx_txt <- if (!is.na(min_context) && min_context > 0) sprintf(" with a context window of at least %s", fmt_context(min_context)) else ""
  if (run_on == "cloud") {
    cl <- tags[tags$cloud, , drop = FALSE]
    if (!nrow(cl)) return(none("no cloud tag listed"))
    ok <- cl[ctx_ok(cl), , drop = FALSE]
    if (!nrow(ok)) return(none(paste0("no cloud tag", ctx_txt)))
    return(list(row = ok[1, ], note = "first cloud tag listed", reason = ""))
  }
  local <- tags[!tags$cloud & !is.na(tags$size_gb), , drop = FALSE]
  if (!nrow(local)) return(none(if (any(tags$cloud)) "only available on Ollama Cloud" else "no downloadable tag listed"))
  # "name:latest" duplicates the tag that carries the "latest" badge.
  if (any(local$latest)) local <- local[!endsWith(local$tag, ":latest"), , drop = FALSE]
  fits <- local[(is.na(memory_gb) | local$size_gb <= memory_gb) & ctx_ok(local), , drop = FALSE]
  if (!nrow(fits)) {
    mem_txt <- if (!is.na(memory_gb)) sprintf(" fits in %s", fmt_gb(memory_gb)) else ""
    return(none(sprintf("no downloadable tag%s%s (smallest download: %s)", mem_txt, ctx_txt, fmt_gb(min(local$size_gb)))))
  }
  default <- fits[fits$latest | endsWith(fits$tag, ":latest"), , drop = FALSE]
  if (is.na(memory_gb) && nrow(default)) return(list(row = default[1, ], note = "default tag", reason = ""))
  std <- fits[!is_quant_tag(fits$tag), , drop = FALSE]
  pool <- if (nrow(std)) std else fits
  kind <- if (nrow(std)) "standard" else "quantized"
  if (is.na(memory_gb)) {
    # No memory limit, but the default tag fails the context minimum: take the
    # smallest tag that meets it rather than the largest (which can be 100+ GB).
    pick <- pool[order(pool$size_gb, -pool$context), , drop = FALSE][1, ]
    return(list(row = pick, note = sprintf("smallest %s tag%s", kind, ctx_txt), reason = ""))
  }
  pick <- pool[order(-pool$size_gb, -pool$context), , drop = FALSE][1, ]
  list(row = pick, note = sprintf("largest %s tag within %s%s", kind, fmt_gb(memory_gb), ctx_txt), reason = "")
}

# ---- filters ------------------------------------------------------------------

# Filters that only need the library listing. Returns list(kept, excluded).
apply_pool_filters <- function(lib, opts, tasks) {
  reason <- rep(NA_character_, nrow(lib))
  set <- function(cond, msg) {
    idx <- is.na(reason) & cond
    reason[idx] <<- rep_len(msg, nrow(lib))[idx]
  }
  label <- tasks$label[match(opts$task, tasks$id)]
  set(!has_task(lib$capabilities, opts$task, tasks),
      if (opts$task == "chat") "embedding or decision model, not a chat model" else paste0("no '", label, "' capability"))
  if (opts$run_on == "cloud") set(!lib$cloud, "not offered on Ollama Cloud")
  set(is.na(lib$pulls) | lib$pulls < opts$min_pulls, paste0("fewer than ", fmt_count(opts$min_pulls), " pulls"))
  lib$exclusion_reason <- reason
  list(kept = lib[is.na(reason), , drop = FALSE], excluded = lib[!is.na(reason), , drop = FALSE])
}

# ---- enrichment -------------------------------------------------------------

enrich <- function(df, client, opts, cards, patterns, api_names = character()) {
  n <- nrow(df)
  df$tags <- I(vector("list", n))
  for (col in c("tag", "tag_note", "tag_size_label", "tag_context_label", "tag_input", "licence_class",
                "licence_label", "licence_note", "licence_source", "usage", "api_name", "exclusion_reason")) df[[col]] <- rep(NA_character_, n)
  for (col in c("tag_size_gb", "tag_context", "price_tier")) df[[col]] <- rep(NA_real_, n)
  df$tags_ok <- rep(FALSE, n)
  if (!n) return(df)

  # 1. Tag lists
  tg <- client$get_many(lapply(df$name, tags_spec))
  for (i in seq_len(n)) {
    if (!isTRUE(tg[[i]]$ok)) next
    df$tags[[i]] <- parse_tags(tg[[i]]$value, df$name[i])
    df$tags_ok[i] <- TRUE
  }

  # 2. Tag choice (and the cloud usage tier from the search cards)
  for (i in seq_len(n)) {
    if (opts$run_on == "cloud") {
      k <- match(df$name[i], cards$name)
      if (!is.na(k)) { df$usage[i] <- cards$usage[k]; df$price_tier[i] <- cards$price_tier[k] }
    }
    if (!df$tags_ok[i]) {
      if (opts$run_on == "cloud" && !is.na(k) && !is.na(cards$context_label[k])) {
        df$tag_context_label[i] <- cards$context_label[k]
        df$tag_context[i] <- parse_context(cards$context_label[k])
      }
      if (opts$run_on == "local" && !is.na(opts$memory_gb)) df$exclusion_reason[i] <- "tag list could not be read, so the download size is unknown"
      next
    }
    ch <- choose_tag(df$tags[[i]], opts$run_on, opts$memory_gb, opts$min_context)
    if (is.null(ch$row)) { df$exclusion_reason[i] <- ch$reason; next }
    df$tag[i] <- ch$row$tag; df$tag_note[i] <- ch$note
    df$tag_size_label[i] <- ch$row$size_label; df$tag_size_gb[i] <- ch$row$size_gb
    df$tag_context_label[i] <- ch$row$context_label; df$tag_context[i] <- ch$row$context
    df$tag_input[i] <- ch$row$input
    if (opts$run_on == "cloud") df$api_name[i] <- cloud_api_name(ch$row$tag, api_names)
  }

  # 3. Licence files from the registry. Cloud tags carry none, so cloud models
  #    use the licence of their default downloadable tag, when there is one.
  lic_ref <- vapply(seq_len(n), function(i) {
    if (!is.na(df$exclusion_reason[i]) || !df$tags_ok[i]) return(NA_character_)
    if (opts$run_on == "local") return(df$tag[i])
    t <- df$tags[[i]]; loc <- t[!t$cloud & !is.na(t$size_gb), , drop = FALSE]
    if (!nrow(loc)) return(NA_character_)
    d <- loc[loc$latest, , drop = FALSE]
    if (nrow(d)) d$tag[1] else loc$tag[1]
  }, "")
  need <- which(!is.na(lic_ref))
  texts <- vector("list", n)
  if (length(need)) {
    mf <- client$get_many(lapply(need, function(i) manifest_spec(df$name[i], tag_suffix(lic_ref[i]))))
    dig <- lapply(mf, function(r) if (isTRUE(r$ok)) licence_digests(r$value) else NA)
    blob_specs <- list(); owner <- integer()
    for (j in seq_along(need)) {
      if (identical(dig[[j]], NA)) next
      texts[[need[j]]] <- character()
      for (d in dig[[j]]) { blob_specs[[length(blob_specs) + 1]] <- blob_spec(df$name[need[j]], d); owner <- c(owner, need[j]) }
    }
    if (length(blob_specs)) {
      bl <- client$get_many(blob_specs)
      for (k in seq_along(bl)) if (isTRUE(bl[[k]]$ok)) texts[[owner[k]]] <- c(texts[[owner[k]]], substr(bl[[k]]$value, 1, HTTP$licence_chars))
    }
  }
  for (i in seq_len(n)) {
    if (!is.na(df$exclusion_reason[i]) || !df$tags_ok[i]) next
    if (is.na(lic_ref[i])) {
      lic <- list(class = "review", label = "No licence published",
                  note = "Cloud-only model: no downloadable tag, so no licence file is published on Ollama - check the provider's terms")
    } else if (is.null(texts[[i]])) {
      lic <- list(class = "review", label = "Licence not retrieved", note = "The licence file could not be read from the registry - check the model page")
    } else {
      lic <- classify_model_licence(texts[[i]], patterns)
      df$licence_source[i] <- lic_ref[i]
    }
    df$licence_class[i] <- lic$class; df$licence_label[i] <- lic$label; df$licence_note[i] <- lic$note
  }
  df$licence_class[is.na(df$licence_class)] <- "review"
  df
}

# Filters that need the enrichment (licence). Tag constraints were applied by
# choose_tag(); their reasons are already in `exclusion_reason`.
apply_licence_filter <- function(df, opts) {
  r <- df$exclusion_reason
  nc <- is.na(r) & df$licence_class == "non-commercial"
  r[nc] <- paste0("non-commercial licence (", df$licence_label[nc], ")")
  off <- is.na(r) & !df$licence_class %in% opts$licence_classes
  r[off] <- paste0("licence class not selected (", df$licence_class[off], ": ", df$licence_label[off], ")")
  df$exclusion_reason <- r
  list(kept = df[is.na(r), , drop = FALSE], excluded = df[!is.na(r), , drop = FALSE])
}

# ---- full run -------------------------------------------------------------------

run_pipeline <- function(opts, client, tasks, patterns, now = Sys.time()) {
  t0 <- Sys.time()
  opts <- utils::modifyList(DEFAULT_OPTIONS, opts)
  lib <- fetch_library(client)
  if (nzchar(opts$keyword)) lib <- lib[grepl(tolower(opts$keyword), tolower(lib$name), fixed = TRUE), , drop = FALSE]
  f <- apply_pool_filters(lib, opts, tasks)
  kept <- f$kept[order(-f$kept$pulls), , drop = FALSE]
  n_enrich <- min(nrow(kept), opts$enrich_n)
  analysed <- kept[seq_len(n_enrich), , drop = FALSE]
  not_analysed <- kept[setdiff(seq_len(nrow(kept)), seq_len(n_enrich)), , drop = FALSE]
  if (nrow(not_analysed)) {
    not_analysed$exclusion_reason <- paste0("outside the top ", n_enrich, " by pulls (raise 'Models to analyse in depth')")
  }
  cards <- if (opts$run_on == "cloud") fetch_cloud_cards(client) else NULL
  api_names <- if (opts$run_on == "cloud") fetch_cloud_api_names(client) else character()
  e <- enrich(analysed, client, opts, cards, patterns, api_names)
  lf <- apply_licence_filter(e, opts)
  m <- lf$kept
  m$days_since_update <- as.numeric(difftime(now, m$updated, units = "days"))
  m$task_match <- if (length(opts$prefer)) vapply(m$capabilities, function(c) mean(opts$prefer %in% c), numeric(1)) else rep(NA_real_, nrow(m))

  list(
    opts = opts, task = opts$task, run_on = opts$run_on, models = m,
    excluded = rbind_fill(rbind_fill(f$excluded, lf$excluded), not_analysed),
    applicable = applicable_signals(opts),
    pool_size = nrow(lib), kept_size = nrow(f$kept),
    meta = list(
      retrieved_at = now, seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")),
      requests = client$stats$requests, cache_hits = client$stats$cache_hits,
      errors = unique(client$stats$errors), mode = client$mode)
  )
}

# Signals that take part in a search: price only for cloud models (downloaded
# models have no usage price), task match only when capabilities are preferred.
applicable_signals <- function(opts) {
  c("downloads", if (length(opts$prefer)) "tasks", "context", if (identical(opts$run_on, "cloud")) "price")
}

rbind_fill <- function(a, b) {
  cols <- union(names(a), names(b))
  for (cn in setdiff(cols, names(a))) a[[cn]] <- if (nrow(a)) NA else logical()
  for (cn in setdiff(cols, names(b))) b[[cn]] <- if (nrow(b)) NA else logical()
  rbind(a[, cols, drop = FALSE], b[, cols, drop = FALSE])
}
