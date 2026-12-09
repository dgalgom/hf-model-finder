# Central configuration. Every tunable threshold lives here so that the method
# is auditable in one place (and shown on the "Method" tab).

HFMF_VERSION <- "1.0.0"

HF_ENDPOINT <- "https://huggingface.co"
GH_ENDPOINT <- "https://api.github.com"

# Fields requested from GET /api/models via `expand` (names verified against
# huggingface_hub 2.6.0, ExpandModelProperty_T).
LIST_EXPAND <- c(
  "author", "downloads", "downloadsAllTime", "likes", "trendingScore",
  "lastModified", "createdAt", "library_name", "pipeline_tag", "tags",
  "gated", "cardData", "safetensors", "gguf", "baseModels",
  "inference", "transformersInfo", "mask_token", "private"
)
DETAIL_EXPAND <- c("evalResults", "siblings", "inferenceProviderMapping")

# Candidate pool: one listing per sort order, merged and de-duplicated.
POOL_SORTS <- c(downloads = 100L, likes = 100L, trendingScore = 100L)

# The seven scoring signals, their labels and default weights (sum to 1).
SIGNALS <- c(
  downloads  = "Downloads (30 days)",
  likes      = "Community likes",
  trending   = "Trending momentum",
  benchmarks = "Benchmark leaderboards",
  github     = "GitHub stars",
  recency    = "Maintenance recency",
  docs       = "Documentation quality"
)
DEFAULT_WEIGHTS <- c(
  downloads = 0.20, likes = 0.15, trending = 0.10, benchmarks = 0.25,
  github = 0.05, recency = 0.10, docs = 0.15
)

# Alternative weightings used for the robustness check of the verdict.
SCENARIOS <- list(
  "popularity-led" = c(downloads = .35, likes = .25, trending = .15, benchmarks = .10,
                       github = .05, recency = .05, docs = .05),
  "evidence-led"   = c(downloads = .10, likes = .10, trending = .00, benchmarks = .45,
                       github = .05, recency = .10, docs = .20),
  "equal weights"  = setNames(rep(1 / 7, 7), names(SIGNALS)),
  "momentum-led"   = c(downloads = .10, likes = .15, trending = .30, benchmarks = .10,
                       github = .05, recency = .25, docs = .05)
)

THRESHOLDS <- list(
  recency_half_life_days = 365,   # recency score halves every year without updates
  stale_days             = 540,   # caveat if not updated for ~18 months
  min_leaderboard_size   = 5L,    # ignore leaderboards with fewer ranked models
  unverified_weight      = 0.5,   # weight of community (unverified) eval results
  anomaly_min_downloads  = 1e6,   # download-inflation check applies above this
  anomaly_likes_per_m    = 10,    # ...flag if fewer likes per million downloads
  min_coverage_eligible  = 0.60,  # share of weight that must be backed by data
  tie_margin             = 0.02,  # composite difference treated as a tie
  clear_margin           = 0.05,
  large_model_b          = 70,    # caveat above this many billion parameters
  budget_params_b        = 10,    # "single GPU" alternative suggested above this size
  readme_min_chars       = 3000,
  max_leaderboards       = 15L
)

DEFAULT_OPTIONS <- list(
  licence_classes   = c("permissive", "copyleft"),
  language_mode     = "en_or_multi_keep_undeclared",
  max_params_b      = NA_real_,
  exclude_gated     = FALSE,
  exclude_relations = c("quantized", "adapter", "merge"),
  min_downloads     = 100,
  enrich_n          = 30L,
  keyword           = ""
)

LANGUAGE_MODES <- c(
  "English or multilingual declared; keep undeclared (flagged)" = "en_or_multi_keep_undeclared",
  "English or multilingual declared only" = "en_or_multi",
  "English declared only" = "en_only"
)

LICENCE_CLASS_LABELS <- c(
  permissive = "Permissive (Apache, MIT, BSD, CC-BY...)",
  copyleft   = "Copyleft (GPL, CC-BY-SA, MPL...)",
  conditional = "Conditional (Llama, Gemma, OpenRAIL...)",
  review     = "Custom / unknown (needs legal review)"
)

# Value given to a signal that has no data for a model (NA = drop and re-normalise).
MISSING_POLICIES <- list(conservative = 0.25, neutral = 0.5, ignore = NA_real_)
MISSING_LABELS <- c(
  "Conservative: missing evidence scores 0.25" = "conservative",
  "Neutral: missing evidence scores 0.50" = "neutral",
  "Ignore: re-weight available signals only" = "ignore"
)

cache_ttl_hours <- function() as.numeric(Sys.getenv("HFMF_CACHE_HOURS", "6"))

# ---- Lineage (levels 1-2) and weight verification (level 3) ----------------
RELATIONS <- c(finetune = "Fine-tunes", adapter = "Adapters", merge = "Merges", quantized = "Quantized")
LINEAGE <- list(
  per_relation_default = 6L,
  max_ancestor_depth   = 3L,
  params_ratio_tol     = 0.10   # fine-tune vs parent parameter count tolerance
)
WEIGHTS <- list(
  rows_default   = 64L,       # rows read from the start of each sampled matrix
  n_tensors      = 6L,        # matrices sampled per model pair
  identical_max  = 1e-6,      # relative distance below this: identical weights
  related_max    = 0.50,      # median relative distance at or below: related
  unrelated_min  = 1.00,      # at or above: not related (independent weights give ~1.41)
  header_probe   = 100000     # first range request, as huggingface_hub does
)

# ---- Own-data evaluation -----------------------------------------------------
EVAL <- list(max_rows_default = 50L, max_rows_limit = 200L, max_models = 4L,
             max_new_tokens = 256L, embed_batch = 32L)
