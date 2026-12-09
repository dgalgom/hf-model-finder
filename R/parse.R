# Convert Hub API model objects (jsonlite lists) into a flat data.frame.
# Field names follow the API as parsed by huggingface_hub 2.6.0 (ModelInfo.__init__).

tag_values <- function(tags, prefix) {
  hit <- tags[startsWith(tags, prefix)]
  substring(hit, nchar(prefix) + 1)
}

parse_relations <- function(tags) {
  rel <- tag_values(tags, "base_model:")
  rel <- rel[grepl("^(finetune|adapter|merge|quantized):", rel)]
  list(
    relations = unique(sub(":.*$", "", rel)),
    base_ids  = unique(sub("^[a-z]+:", "", rel))
  )
}

parse_language <- function(card, tags) {
  lang <- card[["language"]]
  if (!is.null(lang) && length(lang)) return(tolower(unlist(lang)))
  # Without card metadata, only positive evidence is used: the Hub adds the
  # card's language codes as tags, so "en" / "multilingual" tags still count.
  hit <- intersect(c("en", "multilingual"), tags)
  if (length(hit)) hit else character()
}

parse_licence <- function(card, tags) {
  lic <- tag_values(tags, "license:")
  if (length(lic)) return(lic[1])
  lic <- card[["license"]]
  if (!is.null(lic) && length(lic)) return(tolower(unlist(lic)[1]))
  NA_character_
}

parse_params_b <- function(m) {
  total <- as_num(pluck1(m, "safetensors", "total"))
  if (is.na(total)) total <- as_num(pluck1(m, "gguf", "total"))
  total / 1e9
}

parse_model <- function(m) {
  tags <- unlist(m[["tags"]] %||% list())
  tags <- if (is.null(tags)) character() else as.character(tags)
  card <- m[["cardData"]] %||% list()
  rel <- parse_relations(tags)
  gated <- m[["gated"]]
  df <- data.frame(
    id = m[["id"]] %||% m[["modelId"]],
    author = m[["author"]] %||% sub("/.*$", "", m[["id"]] %||% ""),
    downloads = as_num(m[["downloads"]]),
    downloads_all_time = as_num(m[["downloadsAllTime"]]),
    likes = as_num(m[["likes"]]),
    trending = as_num(m[["trendingScore"]]),
    last_modified = parse_time(m[["lastModified"]] %||% NA),
    created_at = parse_time(m[["createdAt"]] %||% NA),
    library = as.character(m[["library_name"]] %||% NA),
    pipeline_tag = as.character(m[["pipeline_tag"]] %||% NA),
    gated = !is.null(gated) && !isFALSE(gated) && !identical(gated, "false"),
    # Listings made with a visitor's token can include their private repos.
    private = isTRUE(m[["private"]]),
    licence = parse_licence(card, tags),
    params_b = parse_params_b(m),
    has_card = length(card) > 0,
    declares_datasets = any(startsWith(tags, "dataset:")) || length(card[["datasets"]] %||% list()) > 0,
    has_paper = any(startsWith(tags, "arxiv:")),
    eval_tag = "eval-results" %in% tags,
    relation = paste(rel$relations, collapse = ","),
    base_model = paste(rel$base_ids, collapse = ","),
    stringsAsFactors = FALSE
  )
  # Fields used by the code-snippet generator (R/snippets.R)
  df$inference_warm <- identical(m[["inference"]], "warm")
  df$auto_model <- as.character(pluck1(m, "transformersInfo", "auto_model", default = NA))
  df$processor <- as.character(pluck1(m, "transformersInfo", "processor", default = NA))
  df$mask_token <- as.character(m[["mask_token"]] %||% NA)
  df$gguf_files <- I(list(character()))
  df$providers <- I(list(parse_provider_mapping(m[["inferenceProviderMapping"]])))
  df$tags <- I(list(tags))
  df$language <- I(list(parse_language(card, tags)))
  df
}

parse_models <- function(items) {
  if (!length(items)) return(empty_models())
  rows <- lapply(items, function(m) tryCatch(parse_model(m), error = function(e) NULL))
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(empty_models())
  out <- do.call(rbind, rows)
  out[!duplicated(out$id), , drop = FALSE]
}

empty_models <- function() {
  df <- parse_model(list(id = "x/x", tags = list()))
  df[0, , drop = FALSE]
}

# evalResults (.eval_results YAML entries). Items may be wrapped as
# {filename, data: {...}} or flat; failed server-side validation carries "error".
parse_eval_results <- function(items) {
  rows <- lapply(items %||% list(), function(it) {
    if (!is.null(it[["error"]])) return(NULL)
    d <- it[["data"]] %||% it
    ds <- d[["dataset"]] %||% list()
    if (is.null(ds[["id"]]) || is.null(d[["value"]])) return(NULL)
    data.frame(
      dataset_id = as.character(ds[["id"]]),
      task_id = as.character(ds[["task_id"]] %||% NA),
      value = as_num(d[["value"]]),
      verified = !is.null(d[["verifyToken"]]) && nzchar(d[["verifyToken"]]),
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) {
    return(data.frame(dataset_id = character(), task_id = character(), value = numeric(),
                      verified = logical(), stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

# GET /api/datasets/{id}/leaderboard -> data.frame(rank, model_id, value, verified)
parse_leaderboard <- function(items) {
  rows <- lapply(items %||% list(), function(e) {
    if (is.null(e[["modelId"]]) || is.null(e[["rank"]])) return(NULL)
    data.frame(rank = as_num(e[["rank"]]), model_id = as.character(e[["modelId"]]),
               value = as_num(e[["value"]]), verified = isTRUE(e[["verified"]]),
               stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) {
    return(data.frame(rank = numeric(), model_id = character(), value = numeric(),
                      verified = logical(), stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

# inferenceProviderMapping comes as a list of {provider, providerId, status, task}
# or as a dict keyed by provider (both handled by huggingface_hub 2.6.0).
parse_provider_mapping <- function(x) {
  empty <- data.frame(provider = character(), task = character(), status = character(), stringsAsFactors = FALSE)
  if (is.null(x) || !length(x)) return(empty)
  if (!is.null(names(x)) && all(nzchar(names(x)))) {
    x <- Map(function(v, p) c(v, list(provider = p)), x, names(x))
  }
  rows <- lapply(x, function(v) {
    if (!is.list(v) || is.null(v[["provider"]])) return(NULL)
    data.frame(provider = as.character(v[["provider"]]), task = as.character(v[["task"]] %||% NA),
               status = as.character(v[["status"]] %||% NA), stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) empty else do.call(rbind, rows)
}
