# Own-data evaluation: run shortlisted models on the user's labelled examples
# and score them. Two targets:
#   cloud  POST https://ollama.com/api/chat | /api/embed with the user's own
#          API key (Bearer; docs.ollama.com/api/authentication). The key is held
#          only in the session's memory and the background job; never cached,
#          stored or logged.
#   local  the operator's own Ollama server (OMF_LOCAL_OLLAMA=1, address in
#          OMF_OLLAMA_URL, default http://localhost:11434). Only meaningful when
#          the app runs on the same machine or network as that server.
# Requests: /api/chat {model, messages, stream: false, options: {temperature: 0,
# num_predict}} -> message.content; /api/embed {model, input: [...]} ->
# embeddings, in input order (docs.ollama.com/api/chat, /api/embed).

EVAL_KINDS <- list(
  chat  = list(cols = c("input", "expected"), metric = "text"),
  embed = list(cols = c("text_a", "text_b", "score"), metric = "similarity")
)

eval_kind <- function(task, tasks) {
  r <- tasks$eval_route[match(task, tasks$id)]
  if (is.na(r)) NA_character_ else r
}

local_eval_enabled <- function() identical(Sys.getenv("OMF_LOCAL_OLLAMA"), "1")
cloud_eval_enabled <- function() !identical(Sys.getenv("OMF_CLOUD_EVAL"), "0")
local_ollama_url <- function() sub("/+$", "", Sys.getenv("OMF_OLLAMA_URL", OLLAMA_LOCAL_DEFAULT))

# Ollama Cloud API keys are opaque; only obvious mistakes are refused locally.
looks_like_api_key <- function(x) {
  x <- trimws(x %||% "")
  nzchar(x) && nchar(x) >= 16 && nchar(x) <= 512 && !grepl("[[:space:]]", x)
}

eval_template <- function(kind) {
  if (kind == "embed") {
    return(data.frame(text_a = c("A man is eating food.", "A man is eating food."),
                      text_b = c("Someone is having a meal.", "A man is riding a horse."),
                      score = c(4.6, 0.8)))
  }
  data.frame(input = c("What is the capital of Portugal?", "Translate 'thank you' into French."),
             expected = c("Lisbon", "merci"))
}

# Read and validate an uploaded CSV. Returns list(data, errors, warnings).
read_eval_csv <- function(path, kind, max_rows = EVAL$max_rows_default) {
  spec <- EVAL_KINDS[[kind]]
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
    d$text_a <- as.character(d$text_a); d$text_b <- as.character(d$text_b)
  } else {
    d$input <- as.character(d$input); d$expected <- as.character(d$expected)
  }
  if (!nrow(d)) return(list(data = NULL, errors = "No usable rows."))
  if (nrow(d) > max_rows) { warn <- c(warn, sprintf("Only the first %d of %d rows will be used (row limit).", max_rows, nrow(d))); d <- d[seq_len(max_rows), , drop = FALSE] }
  list(data = d, errors = character(), warnings = warn)
}

# ---- metrics (same definitions as HF Model Finder's R/eval.R) ------------------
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

cosine <- function(a, b) sum(a * b) / (sqrt(sum(a^2)) * sqrt(sum(b^2)))

# ---- requests ------------------------------------------------------------------

eval_base_url <- function(target) if (target == "cloud") OLLAMA_SITE else local_ollama_url()

chat_spec <- function(base, model, text, opts) {
  content <- if (isTRUE(opts$answer_only)) paste0(text, "\n\nAnswer with only the final answer, no explanation.") else text
  list(url = paste0(base, "/api/chat"),
       body = list(model = model, messages = list(list(role = "user", content = content)), stream = FALSE,
                   options = list(temperature = 0, num_predict = as.integer(opts$max_new_tokens %||% EVAL$max_new_tokens))))
}

# POST transport: list(url, body) specs -> list(ok, status, value, error, seconds).
# `key` is the user's Ollama API key (cloud) or NULL (local server).
live_post_many <- function(specs, key = NULL) {
  reqs <- lapply(specs, function(s) {
    r <- httr2::request(s$url) |>
      httr2::req_body_json(s$body, auto_unbox = TRUE, digits = NA) |>
      httr2::req_user_agent(USER_AGENT) |>
      httr2::req_timeout(300) |>
      httr2::req_error(is_error = function(resp) FALSE)
    if (!is.null(key) && nzchar(key)) r <- httr2::req_auth_bearer_token(r, key)
    r
  })
  t0 <- Sys.time()
  resps <- perform_parallel(reqs, per_host = 2L)
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  lapply(resps, function(resp) {
    r <- handle_response(resp, "json")
    if (!isTRUE(r$ok) && !inherits(resp, "error")) {
      detail <- tryCatch(jsonlite::fromJSON(httr2::resp_body_string(resp))$error, error = function(e) NULL)
      if (length(detail)) r$error <- paste0(r$error, ": ", substr(as.character(detail), 1, 200))
    }
    r$seconds <- secs / length(resps)
    r
  })
}

# Models the evaluation target can run. Cloud: the names GET
# https://ollama.com/api/tags lists. Local: the models installed on the server.
eval_available <- function(target, get = function(url) live_transport(list(url = url, type = "json"))) {
  r <- get(paste0(eval_base_url(target), "/api/tags"))
  if (!isTRUE(r$ok)) return(list(ok = FALSE, names = character(), error = r$error))
  n <- vapply(r$value[["models"]] %||% list(), function(m) as.character(m[["name"]] %||% NA), "")
  list(ok = TRUE, names = n[valid_name(n)], error = "")
}

# Which name to call for a ranked model on a target, or NA with a reason.
eval_model_name <- function(row, target, available) {
  if (target == "cloud") {
    if (is.na(row$api_name)) return(list(name = NA_character_, reason = "not served by the Ollama Cloud API"))
    if (!row$api_name %in% available) return(list(name = NA_character_, reason = "not in the cloud API's model list"))
    return(list(name = row$api_name, reason = ""))
  }
  if (is.na(row$tag)) return(list(name = NA_character_, reason = "no tag chosen"))
  cand <- c(row$tag, if (endsWith(row$tag, ":latest")) row$name)
  if (any(cand %in% available)) return(list(name = row$tag, reason = ""))
  list(name = NA_character_, reason = sprintf("not installed on the local server (ollama pull %s)", row$tag))
}

run_evaluation <- function(models, kind, d, target, opts = list(), post_many = live_post_many) {
  base <- eval_base_url(target)
  per_model <- lapply(models, function(m) {
    if (kind == "embed") {
      texts <- unique(c(d$text_a, d$text_b))
      chunks <- split(texts, ceiling(seq_along(texts) / EVAL$embed_batch))
      res <- post_many(lapply(chunks, function(ch) list(url = paste0(base, "/api/embed"), body = list(model = m, input = as.list(ch)))))
      emb <- list(); err <- character()
      for (k in seq_along(res)) {
        if (!isTRUE(res[[k]]$ok)) { err <- c(err, res[[k]]$error); next }
        vecs <- res[[k]]$value[["embeddings"]]
        if (length(vecs) != length(chunks[[k]])) { err <- c(err, "unexpected number of embeddings"); next }
        for (j in seq_along(vecs)) emb[[chunks[[k]][j]]] <- as.numeric(unlist(vecs[[j]]))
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
      res <- post_many(lapply(seq_len(nrow(d)), function(i) chat_spec(base, m, d$input[i], opts)))
      out <- vapply(res, function(r) if (isTRUE(r$ok)) as.character(r$value[["message"]][["content"]] %||% NA) else NA_character_, "")
      ok <- !is.na(out)
      list(model = m, outputs = out, errors = sum(!ok),
           error_text = unique(vapply(res[!ok], function(r) r$error %||% "", "")),
           seconds = stats::median(vapply(res, function(r) r$seconds %||% NA_real_, numeric(1))),
           metrics = c(exact_match = mean(normalise_answer(out[ok]) == normalise_answer(d$expected[ok])),
                       token_f1 = mean(mapply(token_f1, out[ok], d$expected[ok])),
                       rouge_l = mean(mapply(rouge_l, out[ok], d$expected[ok]))))
    }
  })
  summarise_evaluation(per_model, kind, d, target)
}

EVAL_METRIC_LABELS <- c(exact_match = "Exact match", token_f1 = "Token F1", rouge_l = "ROUGE-L",
                        spearman = "Spearman", pearson = "Pearson")
EVAL_PRIMARY <- c(text = "token_f1", similarity = "spearman")

summarise_evaluation <- function(per_model, kind, d, target) {
  metric <- EVAL_KINDS[[kind]]$metric
  primary <- EVAL_PRIMARY[[metric]]
  summary <- do.call(rbind, lapply(per_model, function(p) {
    data.frame(model = p$model, n = nrow(d), answered = nrow(d) - p$errors,
               t(p$metrics), seconds = p$seconds, check.names = FALSE, stringsAsFactors = FALSE)
  }))
  summary <- summary[order(-summary[[primary]], na.last = TRUE), , drop = FALSE]
  examples <- d
  for (p in per_model) examples[[p$model]] <- p$outputs
  errs <- unlist(lapply(per_model, function(p) if (length(p$error_text)) paste0(p$model, ": ", p$error_text)))
  list(kind = kind, target = target, metric = metric, primary = primary, summary = summary, examples = examples,
       errors = unique(errs[nzchar(errs)]), run_at = Sys.time(), n = nrow(d))
}

# One-sentence reading of an evaluation next to the recommendation. `names`
# maps evaluated names (tags or cloud API names) back to library names.
eval_alignment <- function(ev, pick_name, names = setNames(ev$summary$model, ev$summary$model)) {
  s <- ev$summary
  if (is.null(s) || !nrow(s) || all(is.na(s[[ev$primary]]))) return("")
  lib <- unname(names[s$model]); lib[is.na(lib)] <- s$model[is.na(lib)]
  lab <- EVAL_METRIC_LABELS[[ev$primary]]
  fmt <- function(i) sprintf("%s %.2f", lab, s[[ev$primary]][i])
  pick_row <- match(pick_name, lib)
  base <- sprintf("On your %d examples, %s scored best (%s)", ev$n, s$model[1], fmt(1))
  if (nrow(s) > 1) base <- paste0(base, sprintf(", ahead of %s (%s)", s$model[2], fmt(2)))
  tail <- if (is.na(pick_row)) ". The recommended model was not part of this evaluation."
          else if (pick_row == 1) ". This agrees with the recommendation."
          else sprintf(". This differs from the recommendation (%s ranked #%d here): weigh your own data first if it represents your use case.", pick_name, pick_row)
  small <- if (ev$n < 30) " With fewer than 30 examples, differences of a few points are within noise." else ""
  paste0(base, tail, small)
}
