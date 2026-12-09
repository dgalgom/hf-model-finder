# Data pipeline: candidate pool -> filters -> enrichment -> raw signals.
# Scoring (weights) is applied afterwards, so moving a weight slider never
# triggers network calls.

fetch_pool <- function(client, task, keyword = "") {
  specs <- lapply(names(POOL_SORTS), function(s) {
    q <- list(pipeline_tag = task, sort = s, limit = POOL_SORTS[[s]], expand = LIST_EXPAND)
    if (nzchar(keyword)) q$search <- keyword
    list(url = paste0(HF_ENDPOINT, "/api/models"), query = q)
  })
  res <- client$get_many(specs)
  ok <- vapply(res, function(r) isTRUE(r$ok), logical(1))
  if (!any(ok)) {
    stop("Could not retrieve models from the Hugging Face Hub: ",
         paste(unique(vapply(res, function(r) r$error %||% "unknown error", "")), collapse = "; "),
         call. = FALSE)
  }
  pool <- parse_models(unlist(lapply(res[ok], `[[`, "value"), recursive = FALSE))
  # Defensive: keep only the requested task (models without a tag are dropped).
  pool[!is.na(pool$pipeline_tag) & pool$pipeline_tag == task, , drop = FALSE]
}

language_status <- function(lang) {
  vapply(lang, function(l) {
    if ("en" %in% l) "english"
    else if ("multilingual" %in% l) "multilingual"
    else if (!length(l)) "undeclared"
    else "other"
  }, character(1))
}

annotate_pool <- function(pool, licences) {
  pool$licence_class <- classify_licence(pool$licence, licences)
  pool$licence_note <- licence_note(pool$licence, licences)
  pool$language_status <- language_status(pool$language)
  pool$likes_per_m <- ifelse(pool$downloads > 0, pool$likes / (pool$downloads / 1e6), NA)
  pool$download_anomaly <- !is.na(pool$downloads) & pool$downloads >= THRESHOLDS$anomaly_min_downloads &
    !is.na(pool$likes_per_m) & pool$likes_per_m < THRESHOLDS$anomaly_likes_per_m
  pool
}

# Returns list(kept, excluded); `excluded$reason` explains the first failed rule.
apply_filters <- function(pool, opts, language_relevant) {
  reason <- rep(NA_character_, nrow(pool))
  set <- function(cond, msg) {
    idx <- is.na(reason) & cond
    reason[idx] <<- rep_len(msg, nrow(pool))[idx]
  }

  # This app ranks public models; a visitor's token can surface private ones.
  set(pool$private, rep("private repo", nrow(pool)))
  set(pool$licence_class == "non-commercial",
      rep("non-commercial licence", nrow(pool)))
  set(!pool$licence_class %in% opts$licence_classes,
      paste0("licence class not selected (", pool$licence_class, ": ", pool$licence, ")"))
  if (language_relevant) {
    allowed <- switch(opts$language_mode,
      en_only = "english",
      en_or_multi = c("english", "multilingual"),
      c("english", "multilingual", "undeclared"))
    set(!pool$language_status %in% allowed,
        paste0("language: ", vapply(pool$language, function(l) if (length(l)) paste(l, collapse = "/") else "not declared", "")))
  }
  rel_hit <- vapply(strsplit(pool$relation, ","), function(r) any(r %in% opts$exclude_relations), logical(1))
  set(rel_hit, paste0("derivative repo (", pool$relation, " of ", pool$base_model, ")"))
  if (isTRUE(opts$exclude_gated)) set(pool$gated, rep("gated (requires accepting terms)", nrow(pool)))
  if (!is.na(opts$max_params_b)) {
    set(!is.na(pool$params_b) & pool$params_b > opts$max_params_b,
        paste0("larger than ", opts$max_params_b, "B parameters (", fmt_params(pool$params_b), ")"))
  }
  set(is.na(pool$downloads) | pool$downloads < opts$min_downloads,
      paste0("fewer than ", opts$min_downloads, " downloads in 30 days"))

  pool$exclusion_reason <- reason
  list(kept = pool[is.na(reason), , drop = FALSE],
       excluded = pool[!is.na(reason), , drop = FALSE])
}

# Cheap popularity pre-score used only to choose which models to analyse in depth.
preliminary_rank <- function(df) {
  s <- rowMeans(cbind(pct_rank(log1p(df$downloads)), pct_rank(log1p(df$likes)),
                      pct_rank(df$trending)), na.rm = TRUE)
  order(-s)
}

enrich <- function(df, client, language_relevant) {
  n <- nrow(df)
  df$n_evals <- 0L
  if (n == 0) return(list(models = df, evals = empty_evals()))
  ids <- df$id

  # 1. Per-model evaluation results (community evals / .eval_results)
  det <- client$get_many(lapply(ids, function(id) list(
    url = paste0(HF_ENDPOINT, "/api/models/", id), query = list(expand = DETAIL_EXPAND))))
  evals <- do.call(rbind, Map(function(r, id) {
    e <- if (isTRUE(r$ok)) parse_eval_results(r$value[["evalResults"]]) else parse_eval_results(NULL)
    if (nrow(e)) e$model_id <- id else e$model_id <- character()
    e
  }, det, ids))
  df$n_evals <- vapply(ids, function(id) sum(evals$model_id == id), integer(1))
  # Provider/task mapping (decides hosted snippets and own-data evaluation)
  df$providers <- I(Map(function(r, prev) {
    if (!isTRUE(r$ok)) return(prev)
    parse_provider_mapping(r$value[["inferenceProviderMapping"]])
  }, det, df$providers))
  # GGUF file names (needed for an exact llama.cpp file in the code snippet)
  df$gguf_files <- I(lapply(det, function(r) {
    if (!isTRUE(r$ok)) return(character())
    f <- vapply(r$value[["siblings"]] %||% list(), function(x) as.character(x[["rfilename"]] %||% ""), "")
    f[grepl("\\.gguf$", f, ignore.case = TRUE)]
  }))

  # 2. Model cards (README) for documentation checks and the GitHub link
  rd <- client$get_many(lapply(ids, function(id) list(
    url = paste0(HF_ENDPOINT, "/", id, "/resolve/main/README.md"), type = "text")))
  readmes <- lapply(rd, function(r) if (isTRUE(r$ok)) r$value else NA_character_)

  # 3. GitHub repository + stars
  df$github_repo <- mapply(extract_github_repo, readmes, ids, USE.NAMES = FALSE)
  repos <- unique(stats::na.omit(df$github_repo))
  stars <- setNames(rep(NA_real_, length(repos)), repos)
  if (length(repos)) {
    gh <- client$get_many(lapply(repos, function(r) list(url = paste0(GH_ENDPOINT, "/repos/", r))))
    stars[] <- vapply(gh, function(r) if (isTRUE(r$ok)) as_num(r$value[["stargazers_count"]]) else NA_real_, numeric(1))
  }
  df$github_stars <- unname(stars[df$github_repo])

  # 4. Documentation score
  checks <- t(vapply(seq_len(n), function(i) doc_checks(df[i, ], readmes[[i]], language_relevant), logical(7)))
  df$doc_score <- apply(checks, 1, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE))
  df$doc_checks <- I(lapply(seq_len(n), function(i) checks[i, ]))
  df$readme_available <- !is.na(unlist(readmes))

  list(models = df, evals = evals)
}

empty_evals <- function() {
  data.frame(dataset_id = character(), task_id = character(), value = numeric(),
             verified = logical(), model_id = character(), stringsAsFactors = FALSE)
}

# Benchmark signal: position of each model on the Hub's official benchmark
# leaderboards. Using the Hub's own rank (not the raw score) means the
# direction of each metric (higher- vs lower-is-better) is handled by the Hub.
benchmark_signal <- function(models, evals, client) {
  ids <- models$id
  datasets <- names(sort(table(evals$dataset_id), decreasing = TRUE))
  datasets <- utils::head(datasets, THRESHOLDS$max_leaderboards)
  detail <- data.frame(model_id = character(), dataset_id = character(), rank = numeric(),
                       n = numeric(), pct = numeric(), value = numeric(), verified = logical(),
                       stringsAsFactors = FALSE)
  if (length(datasets)) {
    lbs <- client$get_many(lapply(datasets, function(d) list(
      url = paste0(HF_ENDPOINT, "/api/datasets/", d, "/leaderboard"), query = list(base_model = FALSE))))
    for (k in seq_along(datasets)) {
      if (!isTRUE(lbs[[k]]$ok)) next
      lb <- parse_leaderboard(lbs[[k]]$value)
      n <- max(nrow(lb), suppressWarnings(max(lb$rank, na.rm = TRUE)), 0)
      if (n < THRESHOLDS$min_leaderboard_size) next
      hit <- lb[lb$model_id %in% ids, , drop = FALSE]
      if (!nrow(hit)) next
      hit <- hit[order(hit$rank), , drop = FALSE]
      hit <- hit[!duplicated(hit$model_id), , drop = FALSE]  # best entry per model
      detail <- rbind(detail, data.frame(
        model_id = hit$model_id, dataset_id = datasets[k], rank = hit$rank, n = n,
        pct = 1 - (hit$rank - 1) / (n - 1), value = hit$value, verified = hit$verified,
        stringsAsFactors = FALSE))
    }
  }
  w <- ifelse(detail$verified, 1, THRESHOLDS$unverified_weight)
  score <- vapply(ids, function(id) {
    i <- detail$model_id == id
    if (!any(i)) NA_real_ else stats::weighted.mean(detail$pct[i], w[i])
  }, numeric(1))
  list(score = unname(score), n_benchmarks = unname(vapply(ids, function(id) sum(detail$model_id == id), integer(1))),
       detail = detail)
}

# Full run. Returns everything the UI needs; no weights involved.
run_pipeline <- function(task, opts, client, tasks, licences, now = Sys.time()) {
  t0 <- Sys.time()
  opts <- utils::modifyList(DEFAULT_OPTIONS, opts)
  language_relevant <- isTRUE(tasks$language_relevant[match(task, tasks$id)])

  pool <- annotate_pool(fetch_pool(client, task, opts$keyword), licences)
  f <- apply_filters(pool, opts, language_relevant)
  kept <- f$kept[preliminary_rank(f$kept), , drop = FALSE]
  n_enrich <- min(nrow(kept), opts$enrich_n)
  analysed <- kept[seq_len(n_enrich), , drop = FALSE]
  not_analysed <- kept[setdiff(seq_len(nrow(kept)), seq_len(n_enrich)), , drop = FALSE]
  if (nrow(not_analysed)) {
    not_analysed$exclusion_reason <- paste0("outside the top ", n_enrich,
      " by preliminary popularity (raise 'Models to analyse in depth')")
  }

  e <- enrich(analysed, client, language_relevant)
  b <- benchmark_signal(e$models, e$evals, client)
  m <- e$models
  m$bench_score <- b$score
  m$n_benchmarks <- b$n_benchmarks
  m$days_since_update <- as.numeric(difftime(now, m$last_modified, units = "days"))

  list(
    task = task, language_relevant = language_relevant, opts = opts,
    models = m, bench_detail = b$detail, evals = e$evals,
    excluded = rbind_fill(f$excluded, not_analysed),
    pool_size = nrow(pool), kept_size = nrow(f$kept),
    meta = list(
      retrieved_at = now, seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")),
      requests = client$stats$requests, cache_hits = client$stats$cache_hits,
      errors = unique(client$stats$errors), mode = client$mode)
  )
}

rbind_fill <- function(a, b) {
  cols <- union(names(a), names(b))
  for (cn in setdiff(cols, names(a))) a[[cn]] <- if (nrow(a)) NA else logical()
  for (cn in setdiff(cols, names(b))) b[[cn]] <- if (nrow(b)) NA else logical()
  rbind(a[, cols, drop = FALSE], b[, cols, drop = FALSE])
}
