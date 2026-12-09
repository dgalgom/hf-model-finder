# ---- synthetic safetensors helpers -------------------------------------------

f32_bytes <- function(x) writeBin(as.numeric(x), raw(), size = 4, endian = "little")
bf16_bytes <- function(x) { b <- matrix(f32_bytes(x), nrow = 4); as.vector(b[3:4, , drop = FALSE]) }  # truncate

write_st <- function(tensors) {   # tensors: named list of list(dtype, shape, values)
  off <- 0; meta <- list(); data <- raw()
  for (nm in names(tensors)) {
    t <- tensors[[nm]]
    b <- if (t$dtype == "BF16") bf16_bytes(t$values) else f32_bytes(t$values)
    meta[[nm]] <- list(dtype = t$dtype, shape = as.list(t$shape), data_offsets = list(off, off + length(b)))
    off <- off + length(b); data <- c(data, b)
  }
  hdr <- charToRaw(jsonlite::toJSON(meta, auto_unbox = TRUE))
  n <- length(hdr)
  len <- as.raw(c(n %% 256, (n %/% 256) %% 256, (n %/% 65536) %% 256, 0, 0, 0, 0, 0))
  c(len, hdr, data)
}

make_model <- function(seed, base = NULL, noise = 0, layers = 4, hidden = 16, dtype = "BF16") {
  set.seed(seed)
  t <- list()
  for (l in 0:(layers - 1)) for (p in c("self_attn.q_proj", "mlp.down_proj")) {
    nm <- sprintf("model.layers.%d.%s.weight", l, p)
    v <- if (is.null(base)) rnorm(hidden * hidden, sd = 0.02) else base[[nm]]$values + rnorm(hidden * hidden, sd = noise)
    t[[nm]] <- list(dtype = dtype, shape = c(hidden, hidden), values = v)
  }
  t[["model.embed_tokens.weight"]] <- list(dtype = dtype, shape = c(32, hidden),
    values = if (is.null(base)) rnorm(32 * hidden, sd = 0.02) else base[["model.embed_tokens.weight"]]$values + rnorm(32 * hidden, sd = noise))
  t
}

range_fetcher_for <- function(files) {   # files: named list url -> raw
  calls <- new.env(); calls$bytes <- 0
  f <- function(url, from, to) {
    b <- files[[url]]
    if (is.null(b)) stop("404 ", url)
    to <- min(to, length(b) - 1)
    calls$bytes <- calls$bytes + (to - from + 1)
    b[(from + 1):(to + 1)]
  }
  attr(f, "calls") <- calls
  f
}

no_index_client <- function() make_client("live", transport = function(url, query = list(), type = "json")
  list(ok = FALSE, status = 404L, value = NULL, error = "not found"))

test_that("float decoders are exact on known values", {
  expect_equal(decode_tensor(f32_bytes(c(1.5, -2, 0.1)), "F32"), c(1.5, -2, 0.1), tolerance = 1e-7)
  expect_equal(decode_tensor(bf16_bytes(c(1, -2, 0.5, 3.140625)), "BF16"), c(1, -2, 0.5, 3.140625))
  # IEEE half: 0x3C00 = 1, 0xC000 = -2, 0x7BFF = 65504, 0x0001 = 2^-24, 0x7C00 = Inf
  h <- as.raw(c(0x00, 0x3C, 0x00, 0xC0, 0xFF, 0x7B, 0x01, 0x00, 0x00, 0x7C))
  expect_equal(decode_tensor(h, "F16"), c(1, -2, 65504, 2^-24, Inf))
  expect_equal(le_uint64(as.raw(c(0x10, 0x27, 0, 0, 0, 0, 0, 0))), 10000)
})

test_that("headers are read with range requests and tensors decoded from slices", {
  base <- make_model(1)
  files <- list()
  files[[resolve_url("o/base", "model.safetensors")]] <- write_st(base)
  fetch <- range_fetcher_for(files)
  st <- st_repo("o/base", fetch, no_index_client())
  expect_true("model.layers.2.mlp.down_proj.weight" %in% names(st$weight_map))
  v <- sample_rows(st, "model.layers.1.self_attn.q_proj.weight", rows = 3, fetch)
  expect_length(v, 3 * 16)
  expect_equal(v, base[["model.layers.1.self_attn.q_proj.weight"]]$values[1:48], tolerance = 0.01)  # bf16 precision
})

test_that("weight verdicts separate copies, fine-tunes and unrelated models", {
  base <- make_model(1)
  files <- list()
  put <- function(id, m) files[[resolve_url(id, "model.safetensors")]] <<- write_st(m)
  put("o/base", base)
  put("o/copy", base)
  put("o/ft", make_model(2, base = base, noise = 0.002))
  put("o/other", make_model(99))
  put("o/f32", make_model(1, dtype = "F32"))
  fetch <- range_fetcher_for(files)
  cl <- no_index_client()
  expect_equal(verify_link("o/base", "o/copy", cl, fetch, rows = 8)$verdict, "identical")
  ft <- verify_link("o/base", "o/ft", cl, fetch, rows = 8)
  expect_equal(ft$verdict, "related"); expect_lt(ft$median_distance, 0.2)
  un <- verify_link("o/base", "o/other", cl, fetch, rows = 8)
  expect_equal(un$verdict, "not related"); expect_gt(un$median_distance, 1.2)
  expect_equal(verify_link("o/base", "o/f32", cl, fetch, rows = 8)$verdict, "not checked")  # dtype mismatch
  expect_match(verify_link("o/base", "o/missing", cl, fetch)$message, "404")
  # only the sampled rows are downloaded, not whole files
  expect_lt(attr(fetch, "calls")$bytes, 6 * sum(lengths(files)))
})

test_that("sharded repos are resolved through the index file", {
  base <- make_model(3)
  part1 <- base[1:4]; part2 <- base[5:length(base)]
  files <- list()
  files[[resolve_url("o/sh", "model-00001-of-00002.safetensors")]] <- write_st(part1)
  files[[resolve_url("o/sh", "model-00002-of-00002.safetensors")]] <- write_st(part2)
  wm <- c(setNames(as.list(rep("model-00001-of-00002.safetensors", length(part1))), names(part1)),
          setNames(as.list(rep("model-00002-of-00002.safetensors", length(part2))), names(part2)))
  cl <- make_client("live", transport = function(url, query = list(), type = "json") {
    if (grepl("o/sh/resolve/main/model.safetensors.index.json", url, fixed = TRUE)) list(ok = TRUE, status = 200L, value = list(weight_map = wm))
    else list(ok = FALSE, status = 404L, value = NULL, error = "not found")
  })
  files[[resolve_url("o/single", "model.safetensors")]] <- write_st(base)
  fetch <- range_fetcher_for(files)
  expect_equal(verify_link("o/single", "o/sh", cl, fetch, rows = 4)$verdict, "identical")
})

test_that("architecture fingerprints read nested backbones and flag mismatches", {
  qwen <- list(model_type = "qwen3", num_hidden_layers = 36, hidden_size = 4096, intermediate_size = 12288,
               num_attention_heads = 32, num_key_value_heads = 8, vocab_size = 151936)
  molmo <- list(model_type = "molmo2", text_config = c(qwen[-1], list(model_type = "molmo2_text")))
  q25 <- list(model_type = "qwen2", num_hidden_layers = 28, hidden_size = 3584, intermediate_size = 18944,
              num_attention_heads = 28, num_key_value_heads = 4, vocab_size = 152064)
  merge <- utils::modifyList(qwen, list(vocab_size = 151669))
  fq <- arch_fingerprint(qwen)
  expect_true(compare_fingerprints(fq, arch_fingerprint(molmo))$core_match)
  expect_true(arch_fingerprint(molmo)$backbone)
  bad <- compare_fingerprints(fq, arch_fingerprint(q25))
  expect_false(bad$core_match); expect_match(paste(bad$diffs, collapse = " "), "hidden 4,096")
  expect_match(compare_fingerprints(fq, arch_fingerprint(merge))$vocab, "^151,936 .* 151,669$")
  expect_match(fingerprint_label(fq), "36 layers, 4096 hidden")
})

test_that("demo lineage reproduces the real Qwen3-8B findings", {
  lin <- fetch_lineage(make_client("demo"), "Qwen/Qwen3-8B", per_relation = 6)
  e <- lin$edges
  st <- function(child) e$status[e$child == child]
  nt <- function(child) paste(e$notes[[which(e$child == child)]], collapse = " | ")
  expect_true("Qwen/Qwen3-8B-Base" %in% lin$nodes$id)
  expect_equal(st("Qwen/Qwen3-8B"), "consistent")                         # base -> focus
  expect_equal(st("AnkitAI/Parable-Qwen3-8B-Claude-Fable-5-GGUF"), "inconsistent")
  expect_match(nt("AnkitAI/Parable-Qwen3-8B-Claude-Fable-5-GGUF"), "GGUF files only")
  expect_equal(st("JeffGreen311/Eve-V2-Unleashed-Qwen3.5-8B-Liberated-4K-4B-Merged"), "inconsistent")
  expect_match(nt("don0ox1/Qwen3-8B-Roleplay-CN-v7"), "confirms this base")
  expect_match(nt("allenai/Molmo2-8B"), "language backbone matches")
  expect_match(nt("MergekitCloud/mergekit-105"), "Vocabulary size changed")
  expect_true(e$weight_eligible[e$child == "unsloth/Qwen3-8B"])
  expect_false(e$weight_eligible[e$child == "Qwen/Qwen3-8B-FP8"])        # quantized: not weight-comparable
  expect_false(e$weight_eligible[e$child == "allenai/Molmo2-8B"])        # multimodal wrapper: tensor names differ
})

test_that("labels keep the owner only when names collide; pick text is plain English", {
  expect_equal(node_labels(c("Qwen/Qwen3-8B", "unsloth/Qwen3-8B", "allenai/Molmo2-8B")),
               c("Qwen/Qwen3-8B", "unsloth/Qwen3-8B", "Molmo2-8B"))
  expect_equal(fmt_params(c(0.0003082, 0.137)), c("308K", "137M"))
  lin <- fetch_lineage(make_client("demo"), "Qwen/Qwen3-8B", 6)
  pt <- lineage_pick_text(lin, "Qwen/Qwen3-8B")
  expect_match(pt$text, "Declared fine-tune of Qwen/Qwen3-8B-Base; metadata check: consistent")
  expect_match(pt$text, "17 derivatives mapped \\(5 with inconsistent metadata\\)")
  expect_identical(lineage_pick_text(lin, "other/model")$text, "")
  svg <- as.character(lineage_svg(lin))
  expect_match(svg, 'data-id="unsloth/Qwen3-8B"', fixed = TRUE)
  expect_false(grepl("<script", svg, fixed = TRUE))
})

test_that("weight results are written onto the lineage edges", {
  lin <- fetch_lineage(make_client("demo"), "Qwen/Qwen3-8B", 6)
  lin2 <- verify_lineage_weights(lin, make_client("demo"), fetch = fake_range_fetcher(), rows = 16)
  e <- lin2$edges
  expect_equal(e$weight_verdict[e$child == "unsloth/Qwen3-8B"], "identical")
  expect_equal(e$weight_verdict[e$child == "open-thoughts/OpenThinkerAgent-8B-ColdStartSFTForRL"], "not related")
  expect_equal(e$weight_verdict[e$child == "Qwen/Qwen3Guard-Gen-8B"], "related")
  expect_true(all(is.na(e$weight_verdict[!e$weight_eligible])))
  expect_match(paste(e$notes[[which(e$child == "unsloth/Qwen3-8B")]], collapse = " "), "re-upload or copy")
})

test_that("a model with no declared base and no derivatives gives a valid one-node lineage", {
  client <- make_client("demo", cache = NULL)
  lin <- fetch_lineage(client, "zai-org/GLM-5.2", 6)
  expect_equal(nrow(lin$nodes), 1L)
  expect_equal(nrow(lin$edges), 0L)
  expect_true(all(c("weight_verdict", "weight_distance", "weight_cosine", "weight_tensors") %in% names(lin$edges)))
  expect_equal(lineage_summary(lin)$n_edges, 0L)
  expect_match(lineage_pick_text(lin, "zai-org/GLM-5.2")$text, "root model")
  expect_equal(nrow(verify_lineage_weights(lin, client)$edges), 0L)
})
