# Builds demo/fixtures.json (offline demo + integration tests) from the two CSV
# snapshots in this folder. Run from the app directory:
#   Rscript demo/build_fixtures.R
# See demo/PROVENANCE.md for where every value comes from.

models <- read.csv("demo/models_text_generation.csv", stringsAsFactors = FALSE, na.strings = "")
evals  <- read.csv("demo/openevals_snapshot.csv", stringsAsFactors = FALSE, na.strings = "")

BENCH <- list(
  gpqa    = list(id = "Idavidrein/gpqa",    task = "gpqa_diamond"),
  mmlupro = list(id = "TIGER-Lab/MMLU-Pro", task = "mmlu_pro"),
  gsm8k   = list(id = "openai/gsm8k",       task = "main")
)

split_semi <- function(x, sep) if (is.na(x) || !nzchar(x)) character() else strsplit(x, sep, fixed = TRUE)[[1]]

# Repos whose real tag list includes "safetensors" (hub_repo_details, 8 Dec 2026)
SAFETENSORS <- c("openai-community/gpt2", "Qwen/Qwen3-4B-Instruct-2507", "deepseek-ai/DeepSeek-V3.2", "Qwen/Qwen3-14B",
  "Qwen/Qwen3-0.6B", "openai/gpt-oss-20b", "Qwen/Qwen2.5-7B-Instruct", "Qwen/Qwen3-8B", "dphn/dolphin-2.9.1-yi-1.5-34b",
  "meta-llama/Llama-3.1-8B-Instruct", "deepseek-ai/DeepSeek-R1", "openai/gpt-oss-120b", "zai-org/GLM-5.2",
  "mistralai/Mistral-7B-v0.1", "Amazon-FMR/Ergo", "google/cellgemma-e4b", "openbmb/MiniCPM5-15B-A2.5B")

model_json <- function(r) {
  lang <- split_semi(r$language, "|")
  tags <- c(if (!is.na(r$library)) r$library, "text-generation", lang,
            paste0("license:", r$licence),
            if (!is.na(r$relation)) c(paste0("base_model:", r$base_model),
                                      paste0("base_model:", r$relation, ":", r$base_model)),
            split_semi(r$extra_tags, ";"), if (r$id %in% SAFETENSORS) "safetensors", "region:us")
  card <- list(license = r$licence)
  if (length(lang)) card$language <- as.list(lang)
  out <- list(
    id = r$id, author = sub("/.*$", "", r$id),
    downloads = r$downloads, downloadsAllTime = r$downloads_all_time, likes = r$likes,
    trendingScore = r$trending_ordinal, lastModified = r$last_modified,
    library_name = if (is.na(r$library)) NULL else r$library,
    pipeline_tag = "text-generation", tags = as.list(tags),
    gated = if (is.na(r$gated)) FALSE else r$gated,
    cardData = card
  )
  if (!is.na(r$inference)) out$inference <- r$inference
  if (!is.na(r$auto_model)) out$transformersInfo <- list(auto_model = r$auto_model, pipeline_tag = "text-generation")
  if (!is.na(r$params_m)) out$safetensors <- list(parameters = list(BF16 = r$params_m * 1e6), total = r$params_m * 1e6)
  out
}

rows <- lapply(seq_len(nrow(models)), function(i) model_json(models[i, ]))

# Providers listed as live on each model page (Hugging Face connector, 8 Dec 2026)
PROVIDERS <- list(
  "deepseek-ai/DeepSeek-V3.2" = c("deepinfra", "featherless-ai"),
  "Qwen/Qwen3-14B" = "deepinfra",
  "openai/gpt-oss-20b" = c("amazon-bedrock", "coreweave", "deepinfra", "parasail", "primeintellect"),
  "meta-llama/Llama-3.1-8B-Instruct" = c("amazon-bedrock", "coreweave", "deepinfra"),
  "openai/gpt-oss-120b" = c("amazon-bedrock", "baseten", "cerebras", "coreweave", "deepinfra", "digitalocean",
                            "nebius", "parasail", "primeintellect", "together"),
  "zai-org/GLM-5.2" = c("baseten", "coreweave", "deepinfra", "digitalocean", "featherless-ai", "nebius", "parasail", "together"),
  "Amazon-FMR/Ergo" = c("amazon-bedrock", "featherless-ai", "reka"))
ord <- function(v) rows[order(-v)]

fx <- list(
  `list:text-generation:downloads`     = ord(models$downloads),
  `list:text-generation:likes`         = ord(models$likes),
  `list:text-generation:trendingScore` = ord(models$trending_ordinal)
)

for (i in seq_len(nrow(models))) {
  id <- models$id[i]
  e <- evals[evals$model_id == id, , drop = FALSE]
  res <- list()
  if (nrow(e)) for (b in names(BENCH)) {
    v <- e[[b]]
    if (!is.na(v)) res[[length(res) + 1]] <- list(
      filename = paste0(".eval_results/", b, ".yaml"),
      data = list(dataset = list(id = BENCH[[b]]$id, task_id = BENCH[[b]]$task), value = v))
  }
  files <- c("README.md", split_semi(models$gguf_files[i], "|"))
  det <- rows[[i]]
  det$evalResults <- res
  det$siblings <- lapply(files, function(f) list(rfilename = f))
  prov <- PROVIDERS[[id]]
  if (!is.null(prov)) det$inferenceProviderMapping <- lapply(prov, function(p) list(provider = p, task = "conversational", status = "live"))
  fx[[paste0("detail:", id)]] <- det
}

for (b in names(BENCH)) {
  s <- evals[!is.na(evals[[b]]), c("model_id", b)]
  s <- s[order(-s[[b]]), ]
  rk <- rank(-s[[b]], ties.method = "min")
  fx[[paste0("leaderboard:", BENCH[[b]]$id)]] <- lapply(seq_len(nrow(s)), function(j) list(
    rank = rk[j], modelId = s$model_id[j], value = s[[b]][j],
    filename = paste0(".eval_results/", b, ".yaml"), verified = FALSE,
    author = list(name = sub("/.*$", "", s$model_id[j]), type = "org")))
}

# ---- lineage demo: real Qwen3-8B family (see PROVENANCE.md) ----
lin <- read.csv("demo/lineage_qwen3_8b.csv", stringsAsFactors = FALSE, na.strings = "")
focus <- "Qwen/Qwen3-8B"
lin_json <- function(r) {
  tags <- c(split_semi(r$tags, ";"), r$task, if (!is.na(r$licence)) paste0("license:", r$licence))
  if (r$role %in% c("finetune", "merge", "adapter", "quantized")) tags <- c(tags, paste0("base_model:", focus), paste0("base_model:", r$role, ":", focus))
  out <- list(id = r$id, author = sub("/.*$", "", r$id), downloads = r$downloads, likes = r$likes,
              lastModified = r$last_modified, pipeline_tag = r$task, tags = as.list(unique(tags)), gated = FALSE,
              library_name = if (is.na(r$library)) NULL else r$library,
              cardData = if (is.na(r$licence)) list() else list(license = r$licence))
  if (!is.na(r$params_m)) out$safetensors <- list(total = r$params_m * 1e6)
  out
}
for (i in seq_len(nrow(lin))) {
  r <- lin[i, ]
  fx[[paste0("detail:", r$id)]] <- lin_json(r)
  if (!is.na(r$config)) fx[[paste0("file:", r$id, "/config.json")]] <- jsonlite::fromJSON(file.path("demo/configs", paste0(r$config, ".json")), simplifyVector = FALSE)
  if (!is.na(r$adapter_config_base)) fx[[paste0("file:", r$id, "/adapter_config.json")]] <- list(base_model_name_or_path = r$adapter_config_base, peft_type = "LORA")
}
fx[[paste0("file:", focus, "/config.json")]] <- jsonlite::fromJSON("demo/configs/Qwen__Qwen3-8B.json", simplifyVector = FALSE)
for (rel in c("finetune", "adapter", "merge", "quantized")) {
  s <- lin[lin$role == rel, , drop = FALSE]
  s <- s[order(-ifelse(is.na(s$downloads), -1, s$downloads)), , drop = FALSE]
  fx[[paste0("list:filter:base_model:", rel, ":", focus)]] <- lapply(seq_len(nrow(s)), function(j) lin_json(s[j, ]))
}

jsonlite::write_json(fx, "demo/fixtures.json", auto_unbox = TRUE, digits = NA, pretty = FALSE, null = "null")
cat("Wrote demo/fixtures.json with", length(fx), "entries\n")
