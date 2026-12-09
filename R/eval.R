# Own-data evaluation: run shortlisted models on the analyst's labelled examples
# through Hugging Face Inference Providers and score them.
#
# Routes (checked against huggingface_hub 2.6.0 and the Inference Providers docs):
#   chat        POST router.huggingface.co/v1/chat/completions      (text-generation, image-text-to-text)
#   embeddings  POST router.huggingface.co/v1/embeddings            (feature-extraction, sentence-similarity)
#   hf-inference POST router.huggingface.co/hf-inference/models/{id} (text-classification,
#               zero-shot-classification, summarization, translation; served only by hf-inference)

EVAL_TASKS <- list(
  "text-generation"          = list(route = "chat",  cols = c("input", "expected"), metric = "text"),
  "image-text-to-text"       = list(route = "chat",  cols = c("input", "expected"), metric = "text"),
  "text-classification"      = list(route = "hf",    cols = c("input", "expected"), metric = "label"),
  "zero-shot-classification" = list(route = "hf",    cols = c("input", "expected"), metric = "label"),
  "summarization"            = list(route = "hf",    cols = c("input", "expected"), metric = "text"),
  "translation"              = list(route = "hf",    cols = c("input", "expected"), metric = "text"),
  "feature-extraction"       = list(route = "embed", cols = c("text_a", "text_b", "score"), metric = "similarity"),
  "sentence-similarity"      = list(route = "embed", cols = c("text_a", "text_b", "score"), metric = "similarity")
)

eval_supported <- function(task) task %in% names(EVAL_TASKS)

# Can this model be called for this task? Uses the provider mapping when the Hub
# returned one, otherwise falls back to the coarse "served by a provider" flag.
eval_route <- function(row, task) {
  spec <- EVAL_TASKS[[task]]
  if (is.null(spec)) return(list(ok = FALSE, reason = "Own-data evaluation is not available for this task yet"))
  pm <- row$providers[[1]]
  live <- if (is.data.frame(pm) && nrow(pm)) pm[is.na(pm$status) | pm$status == "live", , drop = FALSE] else NULL
  if (is.null(live)) {
    if (isTRUE(row$inference_warm) && spec$route != "hf") return(list(ok = TRUE, route = spec$route, reason = ""))
    return(list(ok = FALSE, reason = "Not served by any Inference Provider"))
  }
  ok <- switch(spec$route,
    chat = any(live$task %in% c("conversational", "text-generation", "image-text-to-text")),
    embed = any(live$task %in% c("feature-extraction", "sentence-similarity")),
    hf = any(live$provider == "hf-inference" & live$task == task))
  if (ok) list(ok = TRUE, route = spec$route, reason = "")
  else list(ok = FALSE, reason = if (spec$route == "hf") "Not served by the hf-inference provider for this task"
                                 else "No live provider for this task")
}

eval_template <- function(task) {
  switch(EVAL_TASKS[[task]]$metric,
    text = data.frame(input = c("What is the capital of Portugal?", "Translate 'thank you' into French."),
                      expected = c("Lisbon", "merci")),
    label = data.frame(input = c("The delivery arrived two weeks late.", "Great value, works as described."),
                       expected = c("negative", "positive")),
    similarity = data.frame(text_a = c("A man is eating food.", "A man is eating food."),
                            text_b = c("Someone is having a meal.", "A man is riding a horse."),
                            score = c(4.6, 0.8)))
}

# Read and validate an uploaded CSV. Returns list(data, errors, warnings).
read_eval_csv <- function(path, task, max_rows = EVAL$max_rows_default) {
  spec <- EVAL_TASKS[[task]]
  d <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8",
                                na.strings = c("", "NA")),
                error = function(e) e)
  if (inherits(d, "error")) return(list(data = NULL, errors = paste("Could not read the CSV:", conditionMessage(d))))
  names(d) <- tolower(trimws(names(d)))
  miss <- setdiff(spec$cols, names(d))
  if (length(miss)) return(list(data = NULL, errors = sprintf("Missing column(s): %s. Expected: %s.",
                                                              paste(miss, collapse = ", "), paste(spec$cols, collapse = ", "))))
  d <- d[, spec$cols, drop = FALSE]
  warn <- character()
  complete <- stats::complete.cases(d)
  if (any(!complete)) { warn <- c(warn, sprintf("%d row(s) with empty cells were dropped.", sum(!complete))); d <- d[complete, , drop = FALSE] }
  if (spec$metric == "similarity") {
    d$score <- suppressWarnings(as.numeric(d$score))
    if (anyNA(d$score)) return(list(data = NULL, errors = "Column 'score' must be numeric."))
  } else {
    d$input <- as.character(d$input); d$expected <- as.character(d$expected)
  }
  if (!nrow(d)) return(list(data = NULL, errors = "No usable rows."))
  if (nrow(d) > max_rows) { warn <- c(warn, sprintf("Only the first %d of %d rows will be used (row limit).", max_rows, nrow(d))); d <- d[seq_len(max_rows), , drop = FALSE] }
  if (spec$metric == "label" && length(unique(d$expected)) < 2) warn <- c(warn, "Only one distinct label: accuracy will be uninformative.")
  list(data = d, errors = character(), warnings = warn)
}

# ---- metrics -------------------------------------------------------------------

normalise_answer <- function(x) {
  x <- tolower(x)
  x <- gsub("[[:punct:]]", " ", x)
  x <- gsub("\\b(a|an|the)\\b", " ", x)
  trimws(gsub("\\s+", " ", x))
}

tokens <- function(x) { t <- strsplit(normalise_answer(x), " ", fixed = TRUE)[[1]]; t[nzchar(t)] }

token_f1 <- function(pred, ref) {
  p <- tokens(pred); r <- tokens(ref)
  if (!length(p) && !length(r)) return(1)
  if (!length(p) || !length(r)) return(0)
  common <- sum(pmin(table(factor(p, levels = union(p, r))), table(factor(r, levels = union(p, r)))))
  if (common == 0) return(0)
  prec <- common / length(p); rec <- common / length(r)
  2 * prec * rec / (prec + rec)
}

lcs_length <- function(a, b) {
  if (!length(a) || !length(b)) return(0)
  prev <- integer(length(b) + 1)
  for (i in seq_along(a)) {
    cur <- integer(length(b) + 1)
    for (j in seq_along(b)) cur[j + 1] <- if (a[i] == b[j]) prev[j] + 1L else max(prev[j + 1], cur[j])
    prev <- cur
  }
  prev[length(b) + 1]
}

rouge_l <- function(pred, ref) {
  p <- tokens(pred); r <- tokens(ref)
  l <- lcs_length(p, r)
  if (l == 0) return(0)
  prec <- l / length(p); rec <- l / length(r)
  2 * prec * rec / (prec + rec)
}

macro_f1 <- function(pred, truth) {
  labs <- unique(truth)
  f <- vapply(labs, function(l) {
    tp <- sum(pred == l & truth == l); fp <- sum(pred == l & truth != l); fn <- sum(pred != l & truth == l)
    if (tp == 0) return(0)
    2 * tp / (2 * tp + fp + fn)
  }, numeric(1))
  mean(f)
}

# ---- requests ------------------------------------------------------------------

eval_request_spec <- function(model, task, d, i, opts) {
  spec <- EVAL_TASKS[[task]]
  switch(spec$route,
    chat = {
      content <- if (isTRUE(opts$answer_only)) paste0(d$input[i], "\n\nAnswer with only the final answer, no explanation.") else d$input[i]
      list(url = paste0(ROUTER, "/chat/completions"),
           body = list(model = model, messages = list(list(role = "user", content = content)),
                       max_tokens = as.integer(opts$max_new_tokens %||% EVAL$max_new_tokens), temperature = 0))
    },
    hf = {
      params <- if (task == "zero-shot-classification") list(candidate_labels = as.list(opts$labels)) else NULL
      body <- list(inputs = d$input[i])
      if (!is.null(params)) body$parameters <- params
      list(url = paste0("https://router.huggingface.co/hf-inference/models/", model), body = body)
    })
}

parse_eval_response <- function(task, v) {
  route <- EVAL_TASKS[[task]]$route
  if (route == "chat") return(as.character(v[["choices"]][[1]][["message"]][["content"]] %||% NA))
  if (task %in% c("text-classification", "zero-shot-classification")) {
    if (!is.null(v[["labels"]])) return(as.character(v[["labels"]][[1]]))           # older {labels, scores} shape
    items <- v
    while (length(items) && is.list(items[[1]]) && is.null(items[[1]][["label"]])) items <- items[[1]]  # [[...]] nesting
    if (!length(items)) return(NA_character_)
    sc <- vapply(items, function(x) as.numeric(x[["score"]] %||% -Inf), numeric(1))
    return(as.character(items[[which.max(sc)]][["label"]]))
  }
  key <- if (task == "summarization") "summary_text" else "translation_text"
  if (!is.null(v[[key]])) return(as.character(v[[key]]))
  if (length(v) && is.list(v[[1]])) return(as.character(v[[1]][[key]] %||% NA))
  NA_character_
}

# POST transport: list(url, body) specs -> list(ok, status, value, error, seconds).
# The app always passes `token` explicitly (the visitor's own in "byo" mode, the
# server's in "server" mode, see eval_access.R); an explicit NULL or "" sends no
# token and never falls back to HF_TOKEN. The default serves command-line use
# (tests/live/smoke_live.R). The token is never cached or returned.
live_post_many <- function(specs, token = Sys.getenv("HF_TOKEN")) {
  tok <- token %||% ""
  reqs <- lapply(specs, function(s) {
    r <- httr2::request(s$url) |>
      httr2::req_body_json(s$body, auto_unbox = TRUE, digits = NA) |>
      httr2::req_user_agent(USER_AGENT) |>
      httr2::req_timeout(180) |>
      httr2::req_error(is_error = function(resp) FALSE)
    if (nzchar(tok)) r <- httr2::req_auth_bearer_token(r, tok)
    r
  })
  t0 <- Sys.time()
  resps <- perform_parallel(reqs, per_host = 4L)
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  lapply(resps, function(resp) {
    r <- handle_response(resp, "json")
    if (!isTRUE(r$ok) && !inherits(resp, "error")) {
      detail <- tryCatch(substr(httr2::resp_body_string(resp), 1, 200), error = function(e) "")
      r$error <- paste(r$error, detail)
    }
    r$seconds <- secs / length(resps)
    r
  })
}

run_evaluation <- function(models, task, d, opts = list(), post_many = live_post_many) {
  spec <- EVAL_TASKS[[task]]
  if (spec$metric == "label" && task == "zero-shot-classification" && is.null(opts$labels)) opts$labels <- unique(d$expected)
  per_model <- lapply(models, function(m) {
    if (spec$route == "embed") {
      texts <- unique(c(d$text_a, d$text_b))
      chunks <- split(texts, ceiling(seq_along(texts) / EVAL$embed_batch))
      res <- post_many(lapply(chunks, function(ch) list(url = paste0(ROUTER, "/embeddings"),
                                                         body = list(model = m, input = as.list(ch)))))
      emb <- list(); err <- character()
      for (k in seq_along(res)) {
        if (!isTRUE(res[[k]]$ok)) { err <- c(err, res[[k]]$error); next }
        dat <- res[[k]]$value[["data"]]
        ord <- order(vapply(dat, function(x) as.numeric(x[["index"]] %||% NA), numeric(1)))
        if (!anyNA(ord)) dat <- dat[ord]
        for (j in seq_along(dat)) emb[[chunks[[k]][j]]] <- unlist(dat[[j]][["embedding"]])
      }
      cosv <- vapply(seq_len(nrow(d)), function(i) {
        a <- emb[[d$text_a[i]]]; b <- emb[[d$text_b[i]]]
        if (is.null(a) || is.null(b)) NA_real_ else cosine(a, b)
      }, numeric(1))
      ok <- !is.na(cosv)
      list(model = m, outputs = round(cosv, 4), errors = sum(!ok), error_text = unique(err),
           seconds = mean(vapply(res, function(r) r$seconds %||% NA_real_, numeric(1))),
           metrics = c(spearman = if (sum(ok) >= 3) stats::cor(cosv[ok], d$score[ok], method = "spearman") else NA,
                       pearson = if (sum(ok) >= 3) stats::cor(cosv[ok], d$score[ok]) else NA))
    } else {
      res <- post_many(lapply(seq_len(nrow(d)), function(i) eval_request_spec(m, task, d, i, opts)))
      out <- vapply(res, function(r) if (isTRUE(r$ok)) parse_eval_response(task, r$value) else NA_character_, "")
      ok <- !is.na(out)
      met <- if (spec$metric == "label") {
        pred <- tolower(trimws(out)); truth <- tolower(trimws(d$expected))
        c(accuracy = mean(pred[ok] == truth[ok]), macro_f1 = if (any(ok)) macro_f1(pred[ok], truth[ok]) else NA,
          label_overlap = mean(unique(pred[ok]) %in% unique(truth)))
      } else {
        c(exact_match = mean(normalise_answer(out[ok]) == normalise_answer(d$expected[ok])),
          token_f1 = mean(mapply(token_f1, out[ok], d$expected[ok])),
          rouge_l = mean(mapply(rouge_l, out[ok], d$expected[ok])))
      }
      list(model = m, outputs = out, errors = sum(!ok),
           error_text = unique(vapply(res[!ok], function(r) r$error %||% "", "")),
           seconds = stats::median(vapply(res, function(r) r$seconds %||% NA_real_, numeric(1))), metrics = met)
    }
  })
  summarise_evaluation(per_model, task, d)
}

EVAL_METRIC_LABELS <- c(accuracy = "Accuracy", macro_f1 = "Macro-F1", label_overlap = "Label overlap",
                        exact_match = "Exact match", token_f1 = "Token F1", rouge_l = "ROUGE-L",
                        spearman = "Spearman", pearson = "Pearson")
EVAL_PRIMARY <- c(label = "accuracy", text = "token_f1", similarity = "spearman")

summarise_evaluation <- function(per_model, task, d) {
  metric <- EVAL_TASKS[[task]]$metric
  primary <- EVAL_PRIMARY[[metric]]
  summary <- do.call(rbind, lapply(per_model, function(p) {
    data.frame(model = p$model, n = nrow(d), answered = nrow(d) - p$errors,
               t(p$metrics), seconds = p$seconds, check.names = FALSE, stringsAsFactors = FALSE)
  }))
  summary <- summary[order(-summary[[primary]], na.last = TRUE), , drop = FALSE]
  examples <- d
  for (p in per_model) examples[[p$model]] <- p$outputs
  errs <- unlist(lapply(per_model, function(p) if (length(p$error_text)) paste0(p$model, ": ", p$error_text)))
  list(task = task, metric = metric, primary = primary, summary = summary, examples = examples,
       errors = unique(errs[nzchar(errs)]), run_at = Sys.time(), n = nrow(d))
}

# One-sentence reading of an evaluation next to the composite recommendation.
eval_alignment <- function(ev, pick_id) {
  s <- ev$summary
  if (is.null(s) || !nrow(s) || all(is.na(s[[ev$primary]]))) return("")
  best <- s$model[1]
  lab <- EVAL_METRIC_LABELS[[ev$primary]]
  fmt <- function(i) sprintf("%s %.2f", lab, s[[ev$primary]][i])
  pick_row <- match(pick_id, s$model)
  base <- sprintf("On your %d examples, %s scored best (%s)", ev$n, best, fmt(1))
  if (nrow(s) > 1) base <- paste0(base, sprintf(", ahead of %s (%s)", s$model[2], fmt(2)))
  tail <- if (is.na(pick_row)) ". The recommended model was not part of this evaluation."
          else if (pick_row == 1) ". This agrees with the recommendation."
          else sprintf(". This differs from the recommendation (%s ranked #%d here): weigh your own data first if it represents your use case.", pick_id, pick_row)
  small <- if (ev$n < 30) " With fewer than 30 examples, differences of a few points are within noise." else ""
  paste0(base, tail, small)
}
