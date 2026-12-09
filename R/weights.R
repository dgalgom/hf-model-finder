# Level 3: verify declared lineage links with the weights themselves.
#
# Method (a light-weight check, not a full heritage-recovery algorithm):
#   1. Read the safetensors header(s) of both models with HTTP range requests
#      (8-byte little-endian length + JSON header; same approach as
#      huggingface_hub's get_safetensors_metadata). Sharded models are resolved
#      through model.safetensors.index.json.
#   2. Pick up to WEIGHTS$n_tensors 2-D matrices present in both models with the
#      same name, shape and dtype (BF16/F16/F32), spread across depth.
#   3. Download only the first `rows` rows of each (row-major, so contiguous).
#   4. Relative distance d = ||A - B|| / sqrt(||A|| ||B||) per matrix.
#      Identical weights give 0; fine-tunes stay small; independently trained
#      matrices of similar scale give about sqrt(2) = 1.41.
# Published work shows that weight distance tracks distance on the model tree
# (Horwitz et al., ICLR 2025); the thresholds in WEIGHTS are heuristics and the
# measured distances are always shown so analysts can judge them.

ST_DTYPES <- c(BF16 = 2L, F16 = 2L, F32 = 4L)

# Default range fetcher: returns raw bytes [from, to] (inclusive) of a URL.
http_range_fetcher <- function(url, from, to, hf_token = NULL) {
  req <- build_request(url, hf_token = hf_token) |>
    httr2::req_headers(Range = sprintf("bytes=%.0f-%.0f", from, to)) |>
    httr2::req_timeout(120)
  resp <- httr2::req_perform(req)
  st <- httr2::resp_status(resp)
  if (!st %in% c(200L, 206L)) stop(sprintf("HTTP %d for %s", st, sub("^https://huggingface.co/", "", url)), call. = FALSE)
  body <- httr2::resp_body_raw(resp)
  if (st == 200L) body <- body[seq.int(from + 1, min(length(body), to + 1))]  # server ignored Range
  body
}

le_uint64 <- function(b) sum(as.numeric(b[1:8]) * 256^(0:7))

resolve_url <- function(repo, file) paste0(HF_ENDPOINT, "/", repo, "/resolve/main/", file)

st_read_header <- function(repo, file, fetch) {
  url <- resolve_url(repo, file)
  first <- fetch(url, 0, WEIGHTS$header_probe - 1)
  if (length(first) < 8) stop("file too short for a safetensors header: ", file, call. = FALSE)
  n <- le_uint64(first)
  if (n <= 0 || n > 1e8) stop("implausible safetensors header length in ", file, call. = FALSE)
  hdr <- if (n + 8 <= length(first)) first[9:(8 + n)] else fetch(url, 8, n + 7)
  meta <- jsonlite::fromJSON(rawToChar(hdr), simplifyVector = FALSE)
  meta[["__metadata__"]] <- NULL
  list(url = url, data_start = 8 + n, tensors = meta)
}

# Tensor name -> file for a repo (single file or sharded index). Headers are
# read lazily and memoised per file.
st_repo <- function(repo, fetch, client) {
  idx <- client$get(resolve_url(repo, "model.safetensors.index.json"))
  weight_map <- if (isTRUE(idx$ok)) unlist(idx$value[["weight_map"]]) else NULL
  headers <- new.env()
  get_header <- function(file) {
    if (is.null(headers[[file]])) headers[[file]] <- st_read_header(repo, file, fetch)
    headers[[file]]
  }
  if (is.null(weight_map)) {
    h <- get_header("model.safetensors")
    weight_map <- setNames(rep("model.safetensors", length(h$tensors)), names(h$tensors))
  }
  list(repo = repo, weight_map = weight_map, header = get_header)
}

tensor_info <- function(st, name) {
  h <- st$header(st$weight_map[[name]])
  t <- h$tensors[[name]]
  list(dtype = t$dtype, shape = unlist(t$shape), offsets = unlist(t$data_offsets),
       url = h$url, data_start = h$data_start)
}

layer_index <- function(names) suppressWarnings(as.integer(sub("^.*layers\\.([0-9]+)\\..*$", "\\1", names)))

# Choose matrices present in both repos, spread across depth.
choose_tensors <- function(a, b, k = WEIGHTS$n_tensors) {
  common <- intersect(names(a$weight_map), names(b$weight_map))
  common <- common[grepl("(q_proj|k_proj|v_proj|o_proj|gate_proj|up_proj|down_proj|embed_tokens)\\.weight$", common)]
  if (!length(common)) return(character())
  li <- layer_index(common)
  depth <- if (all(is.na(li))) 0 else max(li, na.rm = TRUE)
  targets <- unique(round(depth * c(0, 0.25, 0.5, 0.75, 1)))
  pref <- c("q_proj", "down_proj", "o_proj", "up_proj")
  picks <- character()
  for (t in targets) for (p in pref) {
    hit <- common[!is.na(li) & li == t & grepl(p, common, fixed = TRUE)]
    if (length(hit)) { picks <- c(picks, hit[1]); break }
  }
  emb <- common[grepl("embed_tokens", common)]
  picks <- unique(c(picks, utils::head(emb, 1)))
  ok <- vapply(picks, function(nm) {
    ia <- tensor_info(a, nm); ib <- tensor_info(b, nm)
    ia$dtype %in% names(ST_DTYPES) && identical(ia$dtype, ib$dtype) &&
      length(ia$shape) == 2 && identical(ia$shape, ib$shape)
  }, logical(1))
  utils::head(picks[ok], k)
}

decode_tensor <- function(bytes, dtype) {
  switch(dtype,
    F32 = readBin(bytes, "numeric", size = 4, n = length(bytes) / 4, endian = "little"),
    BF16 = {
      m <- matrix(bytes, nrow = 2)
      f32 <- rbind(as.raw(0), as.raw(0), m[1, ], m[2, ])  # bf16 = upper half of float32
      readBin(as.vector(f32), "numeric", size = 4, n = ncol(m), endian = "little")
    },
    F16 = {
      m <- matrix(as.integer(bytes), nrow = 2)
      bits <- m[1, ] + 256L * m[2, ]
      sgn <- ifelse(bits >= 32768L, -1, 1)
      ex <- (bits %/% 1024L) %% 32L
      fr <- bits %% 1024L
      v <- ifelse(ex == 0L, fr / 1024 * 2^-14, (1 + fr / 1024) * 2^(ex - 15))
      v[ex == 31L] <- ifelse(fr[ex == 31L] == 0L, Inf, NaN)
      sgn * v
    },
    stop("unsupported dtype ", dtype, call. = FALSE))
}

sample_rows <- function(st, name, rows, fetch) {
  ti <- tensor_info(st, name)
  bpe <- ST_DTYPES[[ti$dtype]]
  r <- min(rows, ti$shape[1])
  nbytes <- r * ti$shape[2] * bpe
  from <- ti$data_start + ti$offsets[1]
  decode_tensor(fetch(ti$url, from, from + nbytes - 1), ti$dtype)
}

rel_distance <- function(a, b) {
  na <- sqrt(sum(a^2)); nb <- sqrt(sum(b^2))
  if (!is.finite(na) || !is.finite(nb) || na == 0 || nb == 0) return(NA_real_)
  sqrt(sum((a - b)^2)) / sqrt(na * nb)
}

cosine <- function(a, b) sum(a * b) / (sqrt(sum(a^2)) * sqrt(sum(b^2)))

weight_verdict <- function(d) {
  if (!length(d) || all(is.na(d))) return("not checked")
  if (max(d, na.rm = TRUE) < WEIGHTS$identical_max) return("identical")
  med <- stats::median(d, na.rm = TRUE)
  if (med <= WEIGHTS$related_max) "related"
  else if (med >= WEIGHTS$unrelated_min) "not related"
  else "inconclusive"
}

WEIGHT_VERDICT_TEXT <- c(
  identical = "identical in every sampled matrix, so this is a re-upload or copy, not a fine-tune",
  related = "close, consistent with the declared derivation",
  inconclusive = "further apart than a typical fine-tune but not independent (heavy training or partial reuse)",
  "not related" = "look independent, so the declared link is not supported by the weights",
  "not checked" = "not checked")

# Verify one parent -> child link. Returns a one-row data.frame.
verify_link <- function(parent, child, client, fetch = http_range_fetcher, rows = WEIGHTS$rows_default, cache = NULL) {
  out <- function(verdict, d = NA_real_, cs = NA_real_, n = 0L, msg = NA_character_) data.frame(
    parent = parent, child = child, verdict = verdict, median_distance = d, median_cosine = cs,
    n_tensors = n, message = msg, stringsAsFactors = FALSE)
  res <- tryCatch({
    get_repo <- function(id) {
      if (!is.null(cache) && !is.null(cache[[id]])) return(cache[[id]])
      r <- st_repo(id, fetch, client)
      if (!is.null(cache)) cache[[id]] <- r
      r
    }
    a <- get_repo(parent); b <- get_repo(child)
    picks <- choose_tensors(a, b)
    if (!length(picks)) return(out("not checked", msg = "no comparable BF16/F16/F32 matrices with matching names and shapes"))
    d <- cs <- numeric(length(picks))
    for (i in seq_along(picks)) {
      va <- sample_rows(a, picks[i], rows, fetch); vb <- sample_rows(b, picks[i], rows, fetch)
      d[i] <- rel_distance(va, vb); cs[i] <- cosine(va, vb)
    }
    out(weight_verdict(d), stats::median(d, na.rm = TRUE), stats::median(cs, na.rm = TRUE), length(picks),
        paste(sprintf("%s: %.4f", sub("^model\\.", "", picks), d), collapse = "; "))
  }, error = function(e) out("not checked", msg = conditionMessage(e)))
  res
}

# Estimated download (bytes) for verifying n_links links that share one parent:
# headers plus `rows` rows of n_tensors matrices for each distinct model
# (matrix width approximated by the hidden size; MLP matrices can be wider).
estimate_weight_bytes <- function(n_links, rows = WEIGHTS$rows_default, hidden = 4096, bpe = 2) {
  if (n_links == 0) return(0)
  (n_links + 1) * (WEIGHTS$n_tensors * rows * hidden * bpe + WEIGHTS$header_probe)
}

verify_lineage_weights <- function(lin, client, fetch = http_range_fetcher, rows = WEIGHTS$rows_default) {
  e <- lin$edges
  idx <- which(e$weight_eligible)
  cache <- new.env()
  for (i in idx) {
    v <- verify_link(e$parent[i], e$child[i], client, fetch, rows, cache)
    e$weight_verdict[i] <- v$verdict
    e$weight_distance[i] <- v$median_distance
    e$weight_cosine[i] <- v$median_cosine
    e$weight_tensors[i] <- v$n_tensors
    e$notes[[i]] <- c(e$notes[[i]], paste0("Weights: ", WEIGHT_VERDICT_TEXT[[v$verdict]],
      if (!is.na(v$median_distance)) sprintf(" (median relative distance %.3f over %d matrices)", v$median_distance, v$n_tensors) else "",
      if (v$verdict == "not checked" && !is.na(v$message)) paste0(": ", v$message) else ""))
  }
  lin$edges <- e
  lin$weights_checked_at <- Sys.time()
  lin$weights_rows <- rows
  lin
}
