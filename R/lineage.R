# Lineage network, levels 1-2.
# Level 1: declared lineage from Hub metadata (base_model:<relation>:<id> tags,
#          GET /api/models?filter=base_model:<relation>:<id>).
# Level 2: consistency checks from small public files: config.json
#          (architecture fingerprint) and adapter_config.json (adapter base).
# Weight-level checks (level 3) live in R/weights.R.

LINEAGE_NODE_EXPAND <- c("author", "downloads", "likes", "lastModified", "library_name", "pipeline_tag",
                         "tags", "gated", "cardData", "safetensors", "gguf")

# ---- architecture fingerprint ----------------------------------------------

first_num <- function(x, keys) {
  for (k in keys) if (!is.null(x[[k]]) && length(x[[k]]) == 1 && is.numeric(x[[k]])) return(as.numeric(x[[k]]))
  NA_real_
}

# Core dimensions from config.json. Multimodal wrappers keep the language model
# in a nested config (text_config / llm_config / language_config); it is used
# as the "backbone" when the top level has no dimensions.
arch_fingerprint <- function(cfg) {
  if (is.null(cfg) || !is.list(cfg)) return(NULL)
  dims <- function(x) c(
    layers       = first_num(x, c("num_hidden_layers", "n_layer", "num_layers")),
    hidden       = first_num(x, c("hidden_size", "d_model", "n_embd")),
    intermediate = first_num(x, c("intermediate_size", "ffn_dim", "n_inner")),
    heads        = first_num(x, c("num_attention_heads", "n_head")),
    kv_heads     = first_num(x, c("num_key_value_heads")),
    experts      = first_num(x, c("num_local_experts", "num_experts", "n_routed_experts")),
    vocab        = first_num(x, c("vocab_size")))
  top <- dims(cfg)
  nested <- NULL
  for (k in c("text_config", "llm_config", "language_config")) {
    if (is.list(cfg[[k]])) { nested <- cfg[[k]]; break }
  }
  use_nested <- is.na(top[["hidden"]]) && !is.null(nested)
  d <- if (use_nested) dims(nested) else top
  if (use_nested && is.na(d[["vocab"]])) d[["vocab"]] <- top[["vocab"]]
  list(
    model_type = as.character(cfg[["model_type"]] %||% NA),
    architecture = as.character(unlist(cfg[["architectures"]] %||% list(NA))[1]),
    backbone = use_nested,
    quant = as.character(cfg[["quantization_config"]][["quant_method"]] %||% NA),
    dims = d
  )
}

CORE_DIMS <- c("layers", "hidden", "intermediate", "heads", "kv_heads", "experts")

fingerprint_label <- function(fp) {
  if (is.null(fp)) return("\u2013")
  d <- fp$dims
  parts <- c(if (!is.na(d[["layers"]])) paste0(d[["layers"]], " layers"),
             if (!is.na(d[["hidden"]])) paste0(d[["hidden"]], " hidden"),
             if (!is.na(d[["experts"]])) paste0(d[["experts"]], " experts"),
             if (!is.na(d[["vocab"]])) paste0(format(d[["vocab"]], big.mark = ","), " vocab"))
  paste0(fp$model_type %||% "?", if (fp$backbone) " (backbone)" else "", ": ", paste(parts, collapse = ", "))
}

# Compare a child's fingerprint with its parent's. Returns list(core_match, notes).
compare_fingerprints <- function(parent, child) {
  if (is.null(parent) || is.null(child)) return(list(core_match = NA, diffs = character(), vocab = NA))
  diffs <- character()
  for (k in CORE_DIMS) {
    a <- parent$dims[[k]]; b <- child$dims[[k]]
    if (!is.na(a) && !is.na(b) && a != b) diffs <- c(diffs, sprintf("%s %s \u2192 %s", k, format(a, big.mark = ","), format(b, big.mark = ",")))
  }
  known <- sum(!is.na(parent$dims[CORE_DIMS]) & !is.na(child$dims[CORE_DIMS]))
  va <- parent$dims[["vocab"]]; vb <- child$dims[["vocab"]]
  list(core_match = if (known == 0) NA else !length(diffs), diffs = diffs,
       vocab = if (is.na(va) || is.na(vb) || va == vb) NA_character_ else
         sprintf("%s \u2192 %s", format(va, big.mark = ","), format(vb, big.mark = ",")))
}

# ---- fetching ----------------------------------------------------------------

lineage_node_row <- function(m, role, relation = NA_character_, parent = NA_character_, depth = 0L) {
  r <- parse_model(m)
  tags <- r$tags[[1]]
  data.frame(
    id = r$id, role = role, relation = relation, parent = parent, depth = depth,
    task = r$pipeline_tag, library = r$library, licence = r$licence,
    downloads = r$downloads, likes = r$likes, params_b = r$params_b, gated = r$gated,
    is_gguf = "gguf" %in% tags || identical(r$library, "gguf") || identical(r$library, "llama.cpp"),
    is_safetensors = "safetensors" %in% tags,
    is_adapter_lib = identical(r$library, "peft") || "peft" %in% tags,
    declared_bases = r$base_model, declared_relation = r$relation,
    stringsAsFactors = FALSE)
}

fetch_lineage <- function(client, focus_id, per_relation = LINEAGE$per_relation_default) {
  det <- function(ids) client$get_many(lapply(ids, function(id) list(
    url = paste0(HF_ENDPOINT, "/api/models/", id), query = list(expand = LINEAGE_NODE_EXPAND))))

  f <- det(focus_id)[[1]]
  if (!isTRUE(f$ok)) stop("Could not load ", focus_id, " from the Hub: ", f$error %||% "unknown error", call. = FALSE)
  nodes <- lineage_node_row(f$value, "focus")

  # Ancestors: follow declared base models upwards (merges can have several).
  frontier <- nodes
  for (depth in seq_len(LINEAGE$max_ancestor_depth)) {
    ups <- do.call(rbind, lapply(seq_len(nrow(frontier)), function(i) {
      b <- strsplit(frontier$declared_bases[i], ",")[[1]]
      b <- b[nzchar(b) & !b %in% nodes$id]
      if (!length(b)) return(NULL)
      data.frame(id = b, child = frontier$id[i], relation = frontier$declared_relation[i], stringsAsFactors = FALSE)
    }))
    if (is.null(ups) || !nrow(ups)) break
    ups <- ups[!duplicated(ups$id), , drop = FALSE]
    res <- det(ups$id)
    new <- do.call(rbind, Map(function(r, k) {
      row <- if (isTRUE(r$ok)) lineage_node_row(r$value, "ancestor", depth = -depth)
             else lineage_node_row(list(id = ups$id[k], tags = list()), "ancestor", depth = -depth)
      row$child_of <- ups$child[k]; row$edge_relation <- sub(",.*$", "", ups$relation[k])
      row
    }, res, seq_along(res)))
    nodes <- rbind_fill(nodes, new)
    frontier <- new[nzchar(new$declared_bases), , drop = FALSE]
    if (!nrow(frontier)) break
  }

  # Descendants: one listing per relation, most downloaded first.
  specs <- lapply(names(RELATIONS), function(rel) list(
    url = paste0(HF_ENDPOINT, "/api/models"),
    query = list(filter = paste0("base_model:", rel, ":", focus_id), sort = "downloads",
                 limit = as.integer(per_relation), expand = LINEAGE_NODE_EXPAND)))
  kids <- client$get_many(specs)
  for (k in seq_along(kids)) {
    if (!isTRUE(kids[[k]]$ok)) next
    rel <- names(RELATIONS)[k]
    for (m in kids[[k]]$value) {
      if (is.null(m[["id"]]) || m[["id"]] %in% nodes$id) next
      nodes <- rbind_fill(nodes, lineage_node_row(m, rel, relation = rel, parent = focus_id, depth = 1L))
    }
  }

  # Level 2 inputs: config.json for every node, adapter_config.json for adapters.
  cfg <- client$get_many(lapply(nodes$id, function(id) list(url = paste0(HF_ENDPOINT, "/", id, "/resolve/main/config.json"))))
  nodes$fingerprint <- I(lapply(cfg, function(r) if (isTRUE(r$ok)) arch_fingerprint(r$value) else NULL))
  is_ad <- nodes$relation %in% "adapter" | nodes$is_adapter_lib
  nodes$adapter_base <- NA_character_
  if (any(is_ad)) {
    ac <- client$get_many(lapply(nodes$id[is_ad], function(id) list(url = paste0(HF_ENDPOINT, "/", id, "/resolve/main/adapter_config.json"))))
    nodes$adapter_base[is_ad] <- vapply(ac, function(r) if (isTRUE(r$ok)) as.character(r$value[["base_model_name_or_path"]] %||% "") else NA_character_, "")
  }
  build_lineage(nodes, focus_id)
}

# ---- level-2 checks ------------------------------------------------------------

check_edge <- function(parent, child, relation) {
  strong <- character(); info <- character()
  pfp <- parent$fingerprint[[1]]; cfp <- child$fingerprint[[1]]
  if (relation %in% c("finetune", "merge") && isTRUE(child$is_gguf) && is.null(cfp)) {
    strong <- c(strong, "Declared as a fine-tune or merge but holds GGUF files only: most likely a quantized copy")
  }
  if (relation == "adapter") {
    if (is.na(child$adapter_base)) {
      strong <- c(strong, "Declared as an adapter but has no adapter_config.json: adapter link unverified")
    } else if (nzchar(child$adapter_base) && !identical(child$adapter_base, parent$id)) {
      strong <- c(strong, sprintf("adapter_config.json names %s as base, not %s", child$adapter_base, parent$id))
    } else if (identical(child$adapter_base, parent$id)) {
      info <- c(info, "adapter_config.json confirms this base")
    }
  }
  cmp <- compare_fingerprints(pfp, cfp)
  if (isFALSE(cmp$core_match)) {
    strong <- c(strong, paste0("Architecture differs (", paste(cmp$diffs, collapse = "; "), "): cannot be a direct derivative of these weights"))
  }
  if (!is.na(cmp$vocab)) info <- c(info, paste0("Vocabulary size changed (", cmp$vocab, "): tokenizer modified"))
  if (!is.null(cfp) && isTRUE(cfp$backbone) && isTRUE(cmp$core_match)) {
    info <- c(info, "Multimodal model whose language backbone matches this architecture")
  }
  if (!is.na(parent$task) && !is.na(child$task) && parent$task != child$task) {
    info <- c(info, sprintf("Task changed (%s \u2192 %s)", parent$task, child$task))
  }
  if (relation == "finetune" && !is.na(parent$params_b) && !is.na(child$params_b) && !isTRUE(cfp$backbone) &&
      abs(child$params_b / parent$params_b - 1) > LINEAGE$params_ratio_tol) {
    strong <- c(strong, sprintf("Parameter count differs (%s \u2192 %s)", fmt_params(parent$params_b), fmt_params(child$params_b)))
  }
  if (relation == "quantized" && !is.null(cfp) && is.na(cfp$quant) && !isTRUE(child$is_gguf)) {
    info <- c(info, "Declared quantized but config.json has no quantization_config")
  }
  checked <- !is.null(cfp) || relation == "adapter" || isTRUE(child$is_gguf)
  status <- if (length(strong)) "inconsistent" else if (!checked) "unchecked" else if (length(info)) "note" else "consistent"
  if (!is.null(cfp) && isTRUE(cfp$backbone)) info <- c(info, "Weights not compared automatically: multimodal wrappers name their tensors differently")
  weight_ok <- relation %in% c("finetune", "merge") && isTRUE(cmp$core_match) && !isTRUE(cfp$backbone) &&
    isTRUE(parent$is_safetensors) && isTRUE(child$is_safetensors) &&
    is.na(pfp$quant) && is.na(cfp$quant)
  list(status = status, notes = c(strong, info), weight_eligible = weight_ok)
}

build_lineage <- function(nodes, focus_id) {
  edges <- data.frame(parent = character(), child = character(), relation = character(), status = character(),
                      weight_eligible = logical(), stringsAsFactors = FALSE)
  edges$notes <- I(list())
  add_edge <- function(p, c, rel) {
    pr <- nodes[nodes$id == p, , drop = FALSE]; cr <- nodes[nodes$id == c, , drop = FALSE]
    if (!nrow(pr) || !nrow(cr)) return()
    ch <- check_edge(pr, cr, rel)
    e <- data.frame(parent = p, child = c, relation = rel, status = ch$status,
                    weight_eligible = ch$weight_eligible, stringsAsFactors = FALSE)
    e$notes <- I(list(ch$notes))
    edges <<- rbind(edges, e)
  }
  anc <- nodes[nodes$role == "ancestor", , drop = FALSE]
  for (i in seq_len(nrow(anc))) add_edge(anc$id[i], anc$child_of[i], ifelse(is.na(anc$edge_relation[i]) | !nzchar(anc$edge_relation[i]), "finetune", anc$edge_relation[i]))
  kids <- nodes[nodes$role %in% names(RELATIONS), , drop = FALSE]
  for (i in seq_len(nrow(kids))) add_edge(focus_id, kids$id[i], kids$relation[i])
  # rep() keeps this valid when the model has no declared base and no derivatives (0 links).
  edges$weight_verdict <- rep(NA_character_, nrow(edges))
  edges$weight_distance <- rep(NA_real_, nrow(edges))
  edges$weight_cosine <- rep(NA_real_, nrow(edges))
  edges$weight_tensors <- rep(NA_integer_, nrow(edges))
  list(focus = focus_id, nodes = nodes, edges = edges, retrieved_at = Sys.time())
}

lineage_summary <- function(lin) {
  e <- lin$edges
  tab <- table(factor(e$status, levels = c("consistent", "note", "inconsistent", "unchecked")))
  list(n_nodes = nrow(lin$nodes), n_edges = nrow(e), counts = tab,
       n_weight = sum(e$weight_eligible), focus_upstream = e[e$child == lin$focus, , drop = FALSE])
}
