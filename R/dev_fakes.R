# Developer test doubles for checking the interface without network access.
# Enabled only by HFMF_FAKE_EVAL=1 / HFMF_FAKE_WEIGHTS=1 / HFMF_FAKE_TOKEN=1; every screen that
# shows their output carries a "Developer test mode" banner. Never used in
# normal (live or demo) operation.

fake_eval_enabled <- function() identical(Sys.getenv("HFMF_FAKE_EVAL"), "1")
fake_weights_enabled <- function() identical(Sys.getenv("HFMF_FAKE_WEIGHTS"), "1")
# HFMF_FAKE_TOKEN=1: any well-formed token is accepted without asking Hugging Face.
# The Hub treats public requests carrying an unknown token as anonymous, so the
# live flow can be tested end to end without a real token.
fake_token_enabled <- function() identical(Sys.getenv("HFMF_FAKE_TOKEN"), "1")
fake_whoami <- function(token) list(ok = TRUE, status = 200L, value = list(name = "test-user", auth = list(accessToken = list(role = "fineGrained"))))

# Deterministic per-model "skill": answers correctly with a model-specific rate.
fake_post_many <- function(d) {
  force(d)
  function(specs) lapply(specs, function(s) {
    model <- s$body$model %||% sub("^.*/models/", "", s$url)
    skill <- 0.45 + (strtoi(substr(rlang::hash(model), 1, 4), 16L) %% 50) / 100
    if (!is.null(s$body$messages)) {
      q <- s$body$messages[[1]]$content
      i <- which(vapply(d$input, function(x) startsWith(q, x), logical(1)))[1]
      ok <- (strtoi(substr(rlang::hash(paste(model, q)), 1, 4), 16L) %% 100) / 100 < skill
      ans <- if (!is.na(i) && ok) d$expected[i] else "I am not sure."
      return(list(ok = TRUE, status = 200L, value = list(choices = list(list(message = list(content = ans)))), seconds = 0.4))
    }
    if (!is.null(s$body$input)) {
      vecs <- lapply(s$body$input, function(t) { set.seed(strtoi(substr(rlang::hash(t), 1, 6), 16L)); rnorm(8) })
      return(list(ok = TRUE, status = 200L, value = list(data = lapply(seq_along(vecs), function(k) list(index = k - 1, embedding = as.list(vecs[[k]])))), seconds = 0.2))
    }
    i <- match(s$body$inputs, d$input)
    ok <- (strtoi(substr(rlang::hash(paste(model, s$body$inputs)), 1, 4), 16L) %% 100) / 100 < skill
    lab <- if (!is.na(i) && ok) d$expected[i] else sample(c(unique(d$expected), "other"), 1)
    list(ok = TRUE, status = 200L, value = list(list(label = lab, score = 0.9), list(label = "other", score = 0.1)), seconds = 0.3)
  })
}

# Synthetic safetensors for any repo: models in a family share a base tensor
# set; a few demo ids get a fixed relationship so every verdict can be seen.
fake_range_fetcher <- function() {
  cache <- new.env()
  build <- function(repo) {
    rel <- c("unsloth/Qwen3-8B" = "copy", "Qwen/Qwen3Guard-Gen-8B" = "ft", "huihui-ai/Huihui-Qwen3-8B-abliterated-v2" = "ft",
             "10arjan/The-Merge-1" = "ft", "ryanfortin/community-blend-qwen3-8b" = "mid",
             "open-thoughts/OpenThinkerAgent-8B-ColdStartSFTForRL" = "other")
    kind <- rel[repo]; if (is.na(kind)) kind <- "base"
    hidden <- 64L
    base_vals <- function(nm) { set.seed(strtoi(substr(rlang::hash(nm), 1, 6), 16L)); rnorm(hidden * hidden, sd = 0.02) }
    tensors <- list()
    for (l in c(0, 9, 18, 27, 35)) for (p in c("self_attn.q_proj", "mlp.down_proj")) {
      nm <- sprintf("model.layers.%d.%s.weight", l, p)
      v <- base_vals(nm)
      if (kind != "base" && kind != "copy") {
        set.seed(strtoi(substr(rlang::hash(paste(repo, nm)), 1, 6), 16L))
        v <- switch(kind, ft = v + rnorm(length(v), sd = 0.001), mid = v + rnorm(length(v), sd = 0.016), other = rnorm(length(v), sd = 0.02))
      }
      tensors[[nm]] <- list(dtype = "BF16", shape = c(hidden, hidden), values = v)
    }
    off <- 0; meta <- list(); data <- raw()
    for (nm in names(tensors)) {
      b <- matrix(writeBin(tensors[[nm]]$values, raw(), size = 4, endian = "little"), nrow = 4)[3:4, ]
      b <- as.vector(b)
      meta[[nm]] <- list(dtype = "BF16", shape = as.list(c(hidden, hidden)), data_offsets = list(off, off + length(b)))
      off <- off + length(b); data <- c(data, b)
    }
    hdr <- charToRaw(jsonlite::toJSON(meta, auto_unbox = TRUE)); n <- length(hdr)
    c(as.raw(c(n %% 256, (n %/% 256) %% 256, 0, 0, 0, 0, 0, 0)), hdr, data)
  }
  function(url, from, to) {
    repo <- sub("^https://huggingface.co/(.+)/resolve/main/.*$", "\\1", url)
    if (is.null(cache[[repo]])) cache[[repo]] <- build(repo)
    b <- cache[[repo]]
    to <- min(to, length(b) - 1)
    b[(from + 1):(to + 1)]
  }
}
