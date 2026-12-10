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

# Tags a model can be ranked on, in order of preference, each with the note
# that explains the choice. The pipeline takes the first one that also passes
# the memory estimate and the mixture-of-experts filter (see choose_tags()).
# Returns list(cands = data.frame or NULL, reason).
#   No memory limit: the default tag (the one `ollama run <model>` pulls), then
#     the smallest standard tags, then the smallest quantized ones.
#   Memory limit: the largest standard tags whose download fits, then the
#     largest quantized ones.
tag_candidates <- function(tags, memory_gb = NA_real_, min_context = 0, moe_only = FALSE) {
  none <- function(reason) list(cands = NULL, reason = reason)
  ctx_ok <- function(d) is.na(min_context) || min_context <= 0 | (!is.na(d$context) & d$context >= min_context)
  ctx_txt <- if (!is.na(min_context) && min_context > 0) sprintf(" with a context window of at least %s", fmt_context(min_context)) else ""
  local <- tags[!tags$cloud & !is.na(tags$size_gb), , drop = FALSE]
  if (!nrow(local)) return(none(if (any(tags$cloud)) "only available on Ollama Cloud" else "no downloadable tag listed"))
  # "name:latest" duplicates the tag that carries the "latest" badge.
  if (any(local$latest)) local <- local[!endsWith(local$tag, ":latest"), , drop = FALSE]
  fits <- local[(is.na(memory_gb) | local$size_gb <= memory_gb) & ctx_ok(local), , drop = FALSE]
  if (!nrow(fits)) {
    mem_txt <- if (!is.na(memory_gb)) sprintf(" fits in %s", fmt_gb(memory_gb)) else ""
    return(none(sprintf("no downloadable tag%s%s (smallest download: %s)", mem_txt, ctx_txt, fmt_gb(min(local$size_gb)))))
  }
  quant <- is_quant_tag(fits$tag)
  moe_txt <- if (moe_only) " mixture-of-experts" else ""
  part <- function(d, kind, decreasing) {
    if (!nrow(d)) return(NULL)
    d <- d[order(if (decreasing) -d$size_gb else d$size_gb, -d$context), , drop = FALSE]
    d$note <- if (is.na(memory_gb)) sprintf("smallest %s%s tag%s", kind, moe_txt, ctx_txt)
              else sprintf("largest %s%s tag within %s%s", kind, moe_txt, fmt_gb(memory_gb), ctx_txt)
    d
  }
  if (is.na(memory_gb)) {
    default <- fits[fits$latest | endsWith(fits$tag, ":latest"), , drop = FALSE]
    if (nrow(default)) default$note <- "default tag"
    out <- rbind(if (nrow(default)) default, part(fits[!quant, , drop = FALSE], "standard", FALSE), part(fits[quant, , drop = FALSE], "quantized", FALSE))
  } else {
    out <- rbind(part(fits[!quant, , drop = FALSE], "standard", TRUE), part(fits[quant, , drop = FALSE], "quantized", TRUE))
  }
  list(cands = out[!duplicated(out$tag), , drop = FALSE], reason = "")
}

# Picks the tag a model is ranked on from its tag list alone (download sizes).
# Returns list(row, note, reason); `row` is NULL (and `reason` says why) when
# no tag satisfies the constraints.
choose_tag <- function(tags, run_on, memory_gb = NA_real_, min_context = 0) {
  if (run_on == "cloud") {
    ctx_txt <- if (!is.na(min_context) && min_context > 0) sprintf(" with a context window of at least %s", fmt_context(min_context)) else ""
    cl <- tags[tags$cloud, , drop = FALSE]
    if (!nrow(cl)) return(list(row = NULL, note = "", reason = "no cloud tag listed"))
    ok <- cl[is.na(min_context) | min_context <= 0 | (!is.na(cl$context) & cl$context >= min_context), , drop = FALSE]
    if (!nrow(ok)) return(list(row = NULL, note = "", reason = paste0("no cloud tag", ctx_txt)))
    return(list(row = ok[1, ], note = "first cloud tag listed", reason = ""))
  }
  tc <- tag_candidates(tags, memory_gb, min_context)
  if (is.null(tc$cands)) return(list(row = NULL, note = "", reason = tc$reason))
  list(row = tc$cands[1, ], note = tc$cands$note[1], reason = "")
}

# Tags of one size share an architecture ("30b", "30b-a3b-q4_K_M" -> "30b"),
# so one model file page per size is enough to know whether it is a mixture
# of experts and how large its KV cache is.
tag_group <- function(tag) sub("-.*$", "", tag_suffix(tag))

# Memory budget for the tag choice: VRAM + system RAM (either may be blank).
memory_budget <- function(opts) {
  v <- c(opts$vram_gb %||% NA_real_, opts$ram_gb %||% NA_real_)
  if (all(is.na(v))) opts$memory_gb %||% NA_real_ else sum(v, na.rm = TRUE)
}

# Context the memory estimate plans for: the user's choice ("auto" = what
# Ollama uses for the given VRAM), at least the minimum context window.
planned_context <- function(opts) {
  ctx <- if (identical(as.character(opts$run_ctx %||% "auto"), "auto")) ollama_default_ctx(opts$vram_gb %||% NA_real_) else as.numeric(opts$run_ctx)
  max(ctx, opts$min_context %||% 0, na.rm = TRUE)
}

# Architecture facts for model file pages, keyed "name|group". Value: the
# facts list, or FALSE when the page could not be read.
fetch_facts <- function(client, need, manifests) {
  keys <- names(need)
  tags <- unlist(need, use.names = FALSE)
  mf <- client$get_many(lapply(tags, function(t) manifest_spec(sub(":.*$", "", t), tag_suffix(t))))
  for (j in seq_along(tags)) if (isTRUE(mf[[j]]$ok)) manifests[[tags[j]]] <- mf[[j]]$value
  dig <- vapply(mf, function(r) if (isTRUE(r$ok)) model_digest(r$value) else NA_character_, "")
  out <- setNames(rep(list(FALSE), length(keys)), keys)
  have <- which(!is.na(dig))
  if (length(have)) {
    specs <- lapply(have, function(j) weights_page_spec(tags[j], dig[j]))
    pages <- client$get_many(specs)
    for (k in seq_along(have)) {
      if (!isTRUE(pages[[k]]$ok)) next
      f <- tryCatch(model_facts(parse_weights_page(pages[[k]]$value)), error = function(e) e)
      if (inherits(f, "error")) {
        client$stats$errors <- c(client$stats$errors, paste0(specs[[k]]$url, ": ", conditionMessage(f)))
      } else out[[keys[have[k]]]] <- f
    }
  }
  out
}

# Local tag choice with architecture facts: walks each model's candidates in
# order of preference and takes the first that passes the mixture-of-experts
# filter and whose estimated memory (high end) fits. A mixture of experts may
# use VRAM + system RAM: it computes only its active parameters per token, so
# the part in system RAM slows it down much less than a dense model. When the
# VRAM is given, a dense tag must fit in VRAM alone unless opts$spill_dense. Model file pages
# are fetched one size at a time, for all models in parallel, only as needed.
# Returns per model list(row, note, reason, facts, est).
choose_tags <- function(df, client, opts, manifests, max_rounds = 10L) {
  n <- nrow(df)
  budget <- opts$memory_gb; ctx <- opts$ctx_plan; moe_only <- isTRUE(opts$moe_only)
  vram <- opts$vram_gb %||% NA_real_
  dense_budget <- if (!is.na(vram) && !isTRUE(opts$spill_dense)) vram else budget
  res <- vector("list", n)
  cands <- vector("list", n); pos <- rep(1L, n)
  seen_moe <- rep(FALSE, n); low_est <- rep(NA_real_, n); unread <- rep(0L, n); dense_vram <- rep(FALSE, n)
  for (i in seq_len(n)) {
    if (!df$tags_ok[i]) { res[[i]] <- list(row = NULL, reason = NA_character_); next }
    tc <- tag_candidates(df$tags[[i]], budget, opts$min_context, moe_only)
    if (is.null(tc$cands)) res[[i]] <- list(row = NULL, reason = tc$reason) else cands[[i]] <- tc$cands
  }
  facts <- list()
  for (round in seq_len(max_rounds)) {
    need <- list()
    for (i in which(vapply(res, is.null, logical(1)))) {
      cd <- cands[[i]]
      repeat {
        if (pos[i] > nrow(cd)) {
          reason <- if (moe_only && !seen_moe[i]) {
            if (unread[i] > 0) "no mixture-of-experts tag found (some model file pages could not be read)" else "no mixture-of-experts tag"
          } else if (dense_vram[i]) {
            sprintf("dense model larger than your %s of VRAM (smallest estimate: %s at %s context)%s",
                    fmt_gb(vram), fmt_gb(low_est[i]), fmt_context(ctx),
                    if (seen_moe[i]) " and no mixture-of-experts tag fits in VRAM + RAM" else "; allow dense models in system RAM to include it")
          } else sprintf("estimated memory above %s for every tag whose download fits (lowest: %s at %s context)",
                         fmt_gb(budget), fmt_gb(low_est[i]), fmt_context(ctx))
          res[[i]] <- list(row = NULL, reason = reason); break
        }
        t <- cd[pos[i], ]
        key <- paste0(df$name[i], "|", tag_group(t$tag))
        if (!key %in% names(facts)) { if (!key %in% names(need)) need[[key]] <- t$tag; break }
        f <- facts[[key]]
        if (isFALSE(f)) unread[i] <- unread[i] + 1L
        if (moe_only && !(is.list(f) && f$moe)) { pos[i] <- pos[i] + 1L; next }
        if (is.list(f) && f$moe) seen_moe[i] <- TRUE
        est <- if (is.list(f)) estimate_memory_gb(t$size_gb, f, ctx) else c(NA_real_, NA_real_)
        lim <- if (is.list(f) && f$moe) budget else dense_budget
        if (!is.na(lim) && !is.na(est[2]) && est[2] > lim) {
          if (!identical(lim, budget)) dense_vram[i] <- TRUE
          low_est[i] <- min(low_est[i], est[2], na.rm = TRUE); pos[i] <- pos[i] + 1L; next
        }
        res[[i]] <- list(row = t, note = t$note, reason = "", facts = if (is.list(f)) f else NULL, est = est)
        break
      }
    }
    if (!length(need)) break
    facts <- c(facts, fetch_facts(client, need, manifests))
  }
  for (i in which(vapply(res, is.null, logical(1)))) {
    res[[i]] <- list(row = NULL, reason = sprintf("more than %d sizes to check; set a memory limit or narrow the search", max_rounds))
  }
  res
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

  # 2. Tag choice (and the cloud usage tier from the search cards). Local
  #    searches also read each chosen tag's architecture (model file page).
  for (col in c("arch")) df[[col]] <- rep(NA_character_, n)
  for (col in c("total_b", "active_b", "experts", "experts_used", "mem_low_gb", "mem_gb", "vram_share")) df[[col]] <- rep(NA_real_, n)
  df$moe <- rep(NA, n)
  df$kv_exact <- rep(NA, n)
  manifests <- new.env()
  picks <- if (opts$run_on == "local") choose_tags(df, client, opts, manifests) else NULL
  for (i in seq_len(n)) {
    k <- NA_integer_
    if (opts$run_on == "cloud") {
      k <- match(df$name[i], cards$name)
      if (!is.na(k)) { df$usage[i] <- cards$usage[k]; df$price_tier[i] <- cards$price_tier[k] }
    }
    if (!df$tags_ok[i]) {
      if (opts$run_on == "cloud" && !is.na(k) && !is.na(cards$context_label[k])) {
        df$tag_context_label[i] <- cards$context_label[k]
        df$tag_context[i] <- parse_context(cards$context_label[k])
      }
      if (opts$run_on == "local" && (!is.na(opts$memory_gb) || isTRUE(opts$moe_only))) {
        df$exclusion_reason[i] <- "tag list could not be read, so its size and architecture are unknown"
      }
      next
    }
    ch <- if (opts$run_on == "local") picks[[i]] else choose_tag(df$tags[[i]], opts$run_on, opts$memory_gb, opts$min_context)
    if (is.null(ch$row)) { df$exclusion_reason[i] <- ch$reason; next }
    df$tag[i] <- ch$row$tag; df$tag_note[i] <- ch$note
    df$tag_size_label[i] <- ch$row$size_label; df$tag_size_gb[i] <- ch$row$size_gb
    df$tag_context_label[i] <- ch$row$context_label; df$tag_context[i] <- ch$row$context
    df$tag_input[i] <- ch$row$input
    if (opts$run_on == "cloud") df$api_name[i] <- cloud_api_name(ch$row$tag, api_names)
    f <- ch$facts
    if (!is.null(f)) {
      df$arch[i] <- f$arch; df$moe[i] <- f$moe; df$total_b[i] <- f$total_b; df$active_b[i] <- f$active_b
      df$experts[i] <- f$experts; df$experts_used[i] <- f$experts_used
      df$mem_low_gb[i] <- ch$est[1]; df$mem_gb[i] <- ch$est[2]
      df$kv_exact[i] <- isTRUE(all.equal(ch$est[1], ch$est[2])) && !isTRUE(f$kv_partial)
      if (!is.na(opts$vram_gb %||% NA) && !is.na(ch$est[2])) df$vram_share[i] <- min(1, opts$vram_gb / ch$est[2])
    }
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
    # Manifests read during the tag choice are reused.
    mf <- lapply(need, function(i) if (!is.null(manifests[[lic_ref[i]]])) list(ok = TRUE, value = manifests[[lic_ref[i]]]) else NULL)
    todo <- which(vapply(mf, is.null, logical(1)))
    if (length(todo)) mf[todo] <- client$get_many(lapply(need[todo], function(i) manifest_spec(df$name[i], tag_suffix(lic_ref[i]))))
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
  opts$memory_gb <- if (opts$run_on == "local") memory_budget(opts) else NA_real_
  opts$ctx_plan <- planned_context(opts)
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
# models have no usage price), speed only for downloaded ones (it needs the
# model file's tensors), task match only when capabilities are preferred.
applicable_signals <- function(opts) {
  c("downloads", if (length(opts$prefer)) "tasks", "context", if (identical(opts$run_on, "cloud")) "price",
    if (identical(opts$run_on, "local")) "speed")
}

rbind_fill <- function(a, b) {
  cols <- union(names(a), names(b))
  for (cn in setdiff(cols, names(a))) a[[cn]] <- if (nrow(a)) NA else logical()
  for (cn in setdiff(cols, names(b))) b[[cn]] <- if (nrow(b)) NA else logical()
  rbind(a[, cols, drop = FALSE], b[, cols, drop = FALSE])
}
