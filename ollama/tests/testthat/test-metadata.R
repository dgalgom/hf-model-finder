# A model file page in the layout ollama.com uses: metadata rows have two cells
# (key, value), tensor rows three (name, type, shape), after a header row.
page <- function(meta, tensors) {
  e <- htmltools::htmlEscape
  m <- paste0('<li class="grid-cols-8 x"><div><div>', e(names(meta)), "</div></div><div>", e(unname(meta)), "</div></li>", collapse = "")
  hdr <- '<li class="grid-cols-8"><div><div>Name</div></div><div>Type</div><div>Shape</div></li>'
  t <- paste0('<li class="grid-cols-8"><div><div>', e(names(tensors)), "</div></div><div>Q4_K</div><div>", e(unname(tensors)), "</div></li>", collapse = "")
  paste0("<html><body><ul>", m, "</ul><ul>", hdr, t, "</ul></body></html>")
}

moe_meta <- c("general.architecture" = "toy", "toy.expert_count" = "8", "toy.expert_used_count" = "2",
              "toy.block_count" = "2", "toy.attention.head_count" = "4", "toy.attention.head_count_kv" = "2",
              "toy.embedding_length" = "64", "toy.context_length" = "4096", "tokenizer.ggml.tokens" = "[a, b, ...]")
moe_tensors <- c("token_embd.weight" = "[64, 100]", "blk.0.ffn_up_exps.weight" = "[64, 32, 8]",
                 "blk.0.attn_q.weight" = "[64, 64]")

test_that("the model file page parser keeps metadata and tensors, not the header or tokenizer", {
  p <- parse_weights_page(page(moe_meta, moe_tensors))
  expect_false(any(startsWith(names(p$meta), "tokenizer.")))
  expect_equal(p$meta[["toy.expert_count"]], "8")
  expect_equal(p$tensors$name, names(moe_tensors))
  expect_error(parse_weights_page("<html><body><p>moved</p></body></html>"), "layout may have changed")
})

test_that("cut-off arrays give their largest shown value, marked partial", {
  v <- meta_num(c("a.head_count_kv" = "[8, 2, 8, 8, ...]"), "a", "head_count_kv")
  expect_equal(as.numeric(v), 8)
  expect_true(attr(v, "partial"))
  expect_true(is.na(meta_num(c(x = "1"), "a", "missing")))
})

test_that("mixture-of-experts facts scale expert tensors by the experts used", {
  f <- model_facts(parse_weights_page(page(moe_meta, moe_tensors)))
  expect_true(f$moe)
  expect_equal(c(f$experts, f$experts_used), c(8, 2))
  expect_equal(f$total_b * 1e9, 6400 + 16384 + 4096)
  expect_equal(f$active_b * 1e9, 6400 + 16384 * 2 / 8 + 4096)
  expect_equal(f$key_len, 16)  # embedding / heads when no key length is given
  dense <- model_facts(parse_weights_page(page(moe_meta[!grepl("expert", names(moe_meta))], moe_tensors)))
  expect_false(dense$moe)
  expect_equal(dense$active_b, dense$total_b)
})

test_that("the KV cache is exact for full attention and a range for windows and MLA", {
  f <- list(attn_layers = 10, kv_heads = 2, key_len = 64, val_len = 64, window = NA, mla_rank = NA, rope_dim = NA)
  full <- 10 * 2 * 128 * 2 * 1000
  expect_equal(kv_bytes(f, 1000), c(full, full))
  w <- modifyList(f, list(window = 100))
  expect_equal(kv_bytes(w, 1000), c(full / 10, full))
  mla <- modifyList(f, list(mla_rank = 32, rope_dim = 8))
  expect_equal(kv_bytes(mla, 1000), c(10 * 40 * 2 * 1000, full))
})

test_that("the memory estimate never plans beyond the model's context window", {
  f <- list(attn_layers = 1, kv_heads = 1, key_len = 1, val_len = 1, window = NA, mla_rank = NA, rope_dim = NA, ctx_max = 1000)
  expect_equal(estimate_memory_gb(2, f, 1e6), c(2, 2) + 4000 / 1e9)
  expect_equal(estimate_memory_gb(NA, f, 10), c(NA_real_, NA_real_))
})

test_that("Ollama's default context follows its GiB thresholds", {
  expect_equal(ollama_default_ctx(NA), 4096)
  expect_equal(ollama_default_ctx(25), 4096)      # 23.3 GiB
  expect_equal(ollama_default_ctx(26), 32768)     # 24.2 GiB
  expect_equal(ollama_default_ctx(52), 262144)    # 48.4 GiB
})

test_that("the memory budget is VRAM + RAM and the planned context respects the minimum", {
  expect_equal(memory_budget(list(vram_gb = 8, ram_gb = 16)), 24)
  expect_equal(memory_budget(list(vram_gb = 8, ram_gb = NA)), 8)
  expect_equal(memory_budget(list(vram_gb = NA, ram_gb = NA, memory_gb = 5)), 5)
  expect_equal(planned_context(list(run_ctx = "auto", vram_gb = 8, min_context = 0)), 4096)
  expect_equal(planned_context(list(run_ctx = "auto", vram_gb = 8, min_context = 32768)), 32768)
  expect_equal(planned_context(list(run_ctx = "16384", vram_gb = NA, min_context = 0)), 16384)
})

# Recorded pages (demo snapshot) against the parameter counts the model makers publish.
test_that("recorded model file pages reproduce published active parameters", {
  keys <- names(demo_responses())
  facts_of <- function(tag) {
    k <- grep(sprintf("/library/%s/blobs/", tag), keys, fixed = TRUE, value = TRUE)
    expect_length(k, 1)
    model_facts(parse_weights_page(demo_page(k)))
  }
  q <- facts_of("qwen3:30b")            # Qwen3-30B-A3B: 30.5B total, 3.3B active
  expect_true(q$moe)
  expect_equal(q$total_b, 30.5, tolerance = 0.01)
  expect_equal(q$active_b, 3.3, tolerance = 0.03)
  g <- facts_of("gpt-oss:20b")          # 21B total, 3.6B active without the embedding table
  expect_true(g$moe)
  expect_equal(g$total_b, 21, tolerance = 0.02)
  expect_gt(g$active_b, 3.6); expect_lt(g$active_b, 4.3)
})
