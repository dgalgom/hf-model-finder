# Find the model's own GitHub repository in its model card.
# A card usually links many repos (frameworks, inference engines...), so a link
# only counts when it has affinity with the model (shared owner or name tokens).
# No match -> NA, never a guess.

GENERIC_REPOS <- c(
  "huggingface", "pytorch/pytorch", "vllm-project/vllm", "ggerganov/llama.cpp",
  "ggml-org/llama.cpp", "sgl-project/sglang", "microsoft/deepspeed", "nvidia/tensorrt-llm",
  "ollama/ollama", "lm-sys/fastchat", "eleutherai/lm-evaluation-harness", "unslothai/unsloth",
  "lmstudio-ai", "oobabooga/text-generation-webui", "tensorflow/tensorflow", "google/jax",
  "facebookresearch/xformers", "dao-ailab/flash-attention", "openai/tiktoken",
  "abetlen/llama-cpp-python", "mlc-ai", "ml-explore/mlx", "ml-explore/mlx-examples",
  "axolotl-ai-cloud/axolotl", "openaccess-ai-collective/axolotl", "hiyouga/llama-factory",
  "modelscope/ms-swift", "intel/auto-round", "casper-hansen/autoawq", "autogptq/autogptq",
  "turboderp/exllamav2", "nomic-ai/gpt4all", "sentence-transformers/sentence-transformers",
  "ukplab/sentence-transformers", "comfyanonymous/comfyui", "automatic1111/stable-diffusion-webui"
)

tokens_of <- function(x) {
  t <- unlist(strsplit(tolower(x), "[^a-z0-9]+"))
  t[nchar(t) >= 3 & !t %in% c("the", "and", "model", "models", "instruct", "chat", "base", "gguf", "hf")]
}

extract_github_repo <- function(readme, model_id) {
  if (is.null(readme) || is.na(readme) || !nzchar(readme)) return(NA_character_)
  pat <- "(?:github\\.com|raw\\.githubusercontent\\.com)/([A-Za-z0-9_.-]+)/([A-Za-z0-9_.-]+)"
  m <- regmatches(readme, gregexpr(pat, readme, perl = TRUE))[[1]]
  if (!length(m)) return(NA_character_)
  parts <- regmatches(m, regexec(pat, m, perl = TRUE))
  repos <- vapply(parts, function(p) paste0(p[2], "/", sub("\\.git$", "", sub("[.]+$", "", p[3]))), "")
  repos <- repos[!tolower(sub("/.*$", "", repos)) %in% c("sponsors", "orgs", "features", "topics", "settings", "user-attachments")]
  low <- tolower(repos)
  repos <- repos[!(low %in% GENERIC_REPOS | sub("/.*$", "", low) %in% GENERIC_REPOS)]
  if (!length(repos)) return(NA_character_)

  freq <- table(repos)
  cand <- names(freq)
  owner <- tolower(sub("/.*$", "", model_id))
  mtok <- tokens_of(sub("^.*/", "", model_id))
  score <- vapply(cand, function(r) {
    ro <- tolower(sub("/.*$", "", r))
    rtok <- tokens_of(sub("^.*/", "", r))
    affinity <- 2 * (ro == owner || owner %in% tokens_of(ro) || ro %in% tokens_of(owner)) +
      3 * length(intersect(rtok, mtok))
    if (affinity == 0) return(0)
    affinity + as.numeric(freq[[r]])
  }, numeric(1))
  if (max(score) <= 0) return(NA_character_)
  cand[which.max(score)]
}

fetch_github_stars <- function(client, repo) {
  if (is.na(repo)) return(NA_real_)
  res <- client$get(paste0(GH_ENDPOINT, "/repos/", repo))
  if (!isTRUE(res$ok)) return(NA_real_)
  as_num(res$value[["stargazers_count"]])
}

# Documentation checks. Each is TRUE / FALSE, or NA when it cannot be assessed
# (e.g. README unavailable for a gated repo); the score averages known checks.
doc_checks <- function(row, readme, language_relevant) {
  has_readme <- !is.null(readme) && !is.na(readme)
  c(
    licence_declared   = !is.na(row$licence) && !row$licence %in% c("unknown"),
    language_declared  = if (language_relevant) length(row$language[[1]]) > 0 else NA,
    training_data      = isTRUE(row$declares_datasets),
    paper_linked       = isTRUE(row$has_paper),
    evals_reported     = isTRUE(row$eval_tag) || isTRUE(row$n_evals > 0),
    substantial_card   = if (has_readme) nchar(readme) >= THRESHOLDS$readme_min_chars else NA,
    usage_example      = if (has_readme) grepl("```", readme, fixed = TRUE) else NA
  )
}

DOC_CHECK_LABELS <- c(
  licence_declared = "licence declared", language_declared = "language declared",
  training_data = "training data declared", paper_linked = "paper linked",
  evals_reported = "evaluation results reported", substantial_card = "substantial model card",
  usage_example = "usage code example"
)
