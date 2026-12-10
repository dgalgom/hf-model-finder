# Architecture facts of a tag, from the page ollama.com shows for its weights
# file: https://ollama.com/library/{model}:{tag}/blobs/{first 12 hex digits of
# the model layer's digest}. The page lists the file's GGUF metadata (key,
# value) and every tensor (name, type, shape). Arrays are shown cut off
# ("[8, 8, 8, ...]"), so per-layer patterns cannot be read from it.
#
# From it the app derives:
#   - mixture of experts: <arch>.expert_count > 1 (architecture names are not
#     enough: Mixtral's is "llama");
#   - total and active parameters: the sum of the tensor shapes, with expert
#     tensors ("_exps") counted at expert_used_count / expert_count. This
#     reproduces the published figures of gpt-oss-20b (3.6B active without the
#     embedding table), Qwen3-30B-A3B (3.3B) and Mixtral 8x7B (12.9B);
#   - the KV cache per token of context, for the memory estimate (see kv_bytes()).

weights_page_spec <- function(tag, digest) {
  list(url = sprintf("%s/library/%s/blobs/%s", OLLAMA_SITE, tag, substr(sub("^sha256:", "", digest), 1, 12)), type = "text")
}

# Registry manifest -> digest of the model weights layer (NA if none: cloud tags).
model_digest <- function(manifest) {
  for (l in manifest[["layers"]] %||% list()) {
    if (identical(l[["mediaType"]], "application/vnd.ollama.image.model")) {
      d <- as.character(l[["digest"]] %||% NA)
      return(if (grepl("^sha256:[0-9a-f]{64}$", d)) d else NA_character_)
    }
  }
  NA_character_
}

# HTML -> list(meta = named character vector, tensors = data.frame(name, shape)).
# Metadata rows have two cells (key, value); tensor rows have three (name, type, shape).
parse_weights_page <- function(html) {
  doc <- xml2::read_html(html)
  rows <- xml2::xml_find_all(doc, "//li[contains(@class,'grid-cols-8')]")
  if (!length(rows)) stop("Could not read the model file page: its layout may have changed.", call. = FALSE)
  n_cells <- vapply(rows, function(r) length(xml2::xml_find_all(r, "./div")), integer(1))
  key <- squish(xml2::xml_text(xml2::xml_find_first(rows, "./div[1]/div[1]")))
  meta_rows <- n_cells == 2 & !startsWith(key, "tokenizer.")
  meta <- setNames(squish(xml2::xml_text(xml2::xml_find_first(rows[meta_rows], "./div[2]"))), key[meta_rows])
  tr <- n_cells == 3
  shape <- squish(xml2::xml_text(xml2::xml_find_first(rows[tr], "./div[3]")))
  ok <- grepl("^\\[[0-9, ]+\\]$", shape)  # drops the table's header row ("Shape")
  list(meta = meta, tensors = data.frame(name = key[tr][ok], shape = shape[ok], stringsAsFactors = FALSE))
}

# One value of an architecture key ("<arch>.<key>"). Cut-off arrays ("[8, 8, ...]")
# give the largest value shown, with attr "partial".
meta_num <- function(meta, arch, key) {
  v <- meta[paste0(arch, ".", key)]
  if (is.na(v)) return(NA_real_)
  if (startsWith(v, "[")) {
    nums <- suppressWarnings(as.numeric(strsplit(gsub("[][ .]+$|^\\[", "", v), ",\\s*")[[1]]))
    out <- if (all(is.na(nums))) NA_real_ else max(nums, na.rm = TRUE)
    return(structure(out, partial = TRUE))
  }
  suppressWarnings(as.numeric(v))
}

# Parsed page -> the facts the app uses.
model_facts <- function(p) {
  arch <- unname(p$meta["general.architecture"])
  if (is.na(arch)) stop("The model file page shows no architecture.", call. = FALSE)
  g <- function(k) meta_num(p$meta, arch, k)
  experts <- g("expert_count"); used <- g("expert_used_count")
  moe <- !is.na(experts) && experts > 1
  dims <- strsplit(gsub("[][ ]", "", p$tensors$shape), ",")
  n <- vapply(dims, function(d) prod(as.numeric(d)), numeric(1))
  share <- if (moe && !is.na(used)) ifelse(grepl("_exps\\.", p$tensors$name), used / experts, 1) else 1
  heads <- g("attention.head_count"); emb <- g("embedding_length")
  key_len <- g("attention.key_length")
  if (is.na(key_len) && !is.na(heads) && heads > 0) key_len <- emb / heads
  val_len <- g("attention.value_length"); if (is.na(val_len)) val_len <- key_len
  kv_heads <- g("attention.head_count_kv"); if (is.na(kv_heads)) kv_heads <- heads
  blocks <- g("block_count"); interval <- g("full_attention_interval")
  list(
    arch = arch, moe = moe, experts = if (moe) experts else NA_real_, experts_used = if (moe) used else NA_real_,
    total_b = sum(n) / 1e9, active_b = sum(n * share) / 1e9,
    blocks = blocks,
    # Hybrid models (e.g. qwen35) keep a KV cache only in every interval-th layer.
    attn_layers = if (!is.na(interval) && interval > 0) ceiling(blocks / interval) else blocks,
    kv_heads = as.numeric(kv_heads), key_len = key_len, val_len = val_len,
    window = g("attention.sliding_window"),
    mla_rank = g("attention.kv_lora_rank"), rope_dim = g("rope.dimension_count"),
    ctx_max = g("context_length"),
    kv_partial = isTRUE(attr(kv_heads, "partial"))
  )
}

# KV cache bytes for `ctx` tokens at 16 bits per value, as c(low, high).
# Exact (low == high) for standard attention. Sliding-window models (the
# window's layer pattern is not shown) range from "every layer windowed" to
# "every layer full". Compressed (MLA) attention ranges from the compressed
# cache (kv_lora_rank + rope dimensions per layer) to the uncompressed one.
# The app plans with the high value.
kv_bytes <- function(f, ctx) {
  per_tok_layer <- f$kv_heads * (f$key_len + f$val_len) * 2
  high <- f$attn_layers * per_tok_layer * ctx
  low <- high
  if (!is.na(f$window) && f$window > 0) low <- f$attn_layers * per_tok_layer * min(ctx, f$window)
  if (!is.na(f$mla_rank)) low <- f$attn_layers * (f$mla_rank + (if (is.na(f$rope_dim)) 0 else f$rope_dim)) * 2 * ctx
  if (anyNA(c(high, low))) return(c(NA_real_, NA_real_))
  c(low, high)
}

# Context Ollama uses when none is set, by VRAM (docs.ollama.com/context-length,
# checked 10 Dec 2026): < 24 GiB 4K, 24-48 GiB 32K, >= 48 GiB 256K.
ollama_default_ctx <- function(vram_gb) {
  gib <- vram_gb * 1e9 / 1024^3
  if (is.na(gib) || gib < 24) 4096 else if (gib < 48) 32768 else 262144
}

# Memory to load a tag: download size (weights, plus the vision projector where
# there is one) + KV cache. Runtime buffers come on top and are not estimated.
# Returns c(low, high) in GB (1e9 bytes, as Ollama's size labels).
estimate_memory_gb <- function(size_gb, facts, ctx) {
  if (is.na(size_gb) || is.null(facts)) return(c(NA_real_, NA_real_))
  if (!is.na(facts$ctx_max)) ctx <- min(ctx, facts$ctx_max)
  size_gb + kv_bytes(facts, ctx) / 1e9
}

fmt_params_b <- function(b) {
  ifelse(is.na(b), "–", ifelse(b >= 100, sprintf("%.0fB", b), ifelse(b >= 1, sprintf("%.1fB", b), sprintf("%.0fM", b * 1000))))
}
