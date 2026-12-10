# Central configuration. Every tunable threshold lives here so that the method
# is auditable in one place (and shown on the "Method & sources" tab).

OMF_VERSION <- "0.1.0"

OLLAMA_SITE <- "https://ollama.com"            # library pages and the cloud API
OLLAMA_REGISTRY <- "https://registry.ollama.ai" # model manifests and licence files
OLLAMA_LOCAL_DEFAULT <- "http://localhost:11434"

# Where a model runs. "local" ranks downloadable tags; "cloud" ranks models
# served by Ollama's cloud (tags named "cloud" or ending in "-cloud").
RUN_ON <- c("My machine (download the model)" = "local", "Ollama Cloud (hosted)" = "cloud")

# The scoring signals. All of them come from what ollama.com shows: capabilities
# ("tasks"), pulls ("downloads"), the context window of the chosen tag, for
# cloud models the usage (price) tier and, for downloaded models, the active
# parameters of the chosen tag's model file ("speed": fewer active parameters,
# less compute per generated token).
SIGNALS <- c(
  downloads = "Downloads (all-time pulls)",
  tasks     = "Task match (preferred capabilities)",
  context   = "Context window",
  price     = "Price (cloud usage tier)",
  speed     = "Speed (active parameters)"
)
DEFAULT_WEIGHTS <- c(downloads = 0.35, tasks = 0.15, context = 0.20, price = 0.15, speed = 0.15)

# Alternative weightings for the robustness check of the verdict. Signals that
# do not apply to a search (see applicable_signals()) get weight 0 everywhere.
SCENARIOS <- list(
  "popularity-led"  = c(downloads = .55, tasks = .10, context = .15, price = .10, speed = .10),
  "fit-led"         = c(downloads = .15, tasks = .40, context = .25, price = .10, speed = .10),
  "equal weights"   = c(downloads = .20, tasks = .20, context = .20, price = .20, speed = .20),
  "efficiency-led"  = c(downloads = .15, tasks = .10, context = .10, price = .35, speed = .30)
)

# Usage tiers shown on ollama.com cloud model cards (number of "$" out of 4).
PRICE_TIERS <- c("Low usage" = 1L, "Medium usage" = 2L, "High usage" = 3L, "Extra High usage" = 4L)

THRESHOLDS <- list(
  stale_days            = 540,   # caveat if not updated for ~18 months
  min_coverage_eligible = 0.60,  # share of the applicable weight that must be backed by data
  tie_margin            = 0.02,  # composite difference treated as a tie
  clear_margin          = 0.05,
  budget_size_gb        = 8,     # "smaller download" alternative suggested above this size
  large_size_gb         = 40,    # caveat above this download size
  short_context         = 8192   # caveat for generative models below this context window
)

DEFAULT_OPTIONS <- list(
  task              = "chat",
  run_on            = "local",
  prefer            = character(),       # preferred extra capabilities (task-match signal)
  licence_classes   = c("permissive", "copyleft"),
  vram_gb           = NA_real_,          # GPU memory, local only
  ram_gb            = NA_real_,          # system RAM available to the model, local only
  memory_gb         = NA_real_,          # set by run_pipeline(): VRAM + RAM
  run_ctx           = "auto",            # context the memory estimate plans for ("auto": Ollama's default for the VRAM)
  moe_only          = FALSE,             # only mixture-of-experts tags
  spill_dense       = FALSE,             # let dense models use system RAM too (slow); MoE always may
  min_context       = 0,
  min_pulls         = 1000,
  enrich_n          = 30L,
  keyword           = ""
)

LICENCE_CLASS_LABELS <- c(
  permissive  = "Permissive (Apache, MIT...)",
  copyleft    = "Copyleft (GPL, CC-BY-SA, MPL...)",
  conditional = "Conditional (Llama, Gemma, DeepSeek...)",
  review      = "Custom, unknown or not published (needs review)"
)

# Value given to a signal that has no data for a model (NA = drop and re-normalise).
MISSING_POLICIES <- list(conservative = 0.25, neutral = 0.5, ignore = NA_real_)
MISSING_LABELS <- c(
  "Conservative: missing evidence scores 0.25" = "conservative",
  "Neutral: missing evidence scores 0.50" = "neutral",
  "Ignore: re-weight available signals only" = "ignore"
)

cache_ttl_hours <- function() as.numeric(Sys.getenv("OMF_CACHE_HOURS", "6"))

# Polite limits for ollama.com and the registry.
HTTP <- list(per_host = 4L, timeout = 30, licence_chars = 4000L)

# ---- Own-data evaluation -----------------------------------------------------
EVAL <- list(max_rows_default = 30L, max_rows_limit = 200L, max_models = 4L,
             max_new_tokens = 256L, embed_batch = 32L)
