# Composite score.
#
# Each signal is put on a 0-1 scale:
#   downloads, likes, trending, GitHub stars -> percentile rank within the
#     analysed candidates (counts on log scale; ranks are scale-free anyway);
#   benchmarks -> mean percentile position on Hub benchmark leaderboards
#     (absolute: relative to every model on that leaderboard);
#   recency -> 0.5 ^ (days since last update / half-life);
#   docs -> share of documentation checks passed.
# Missing signals: simply dropping them and re-normalising the weights rewards
# absence of evidence (a model with no benchmark results would beat one with
# average results). So, by default, a missing signal is scored at a
# conservative 0.25 (below the median of the pool). The policy is selectable
# (see MISSING_POLICIES) and `coverage` always reports which share of the
# weight was actually backed by data.

signal_matrix <- function(m) {
  sig <- cbind(
    downloads  = pct_rank(log1p(m$downloads)),
    likes      = pct_rank(log1p(m$likes)),
    trending   = pct_rank(m$trending),
    benchmarks = m$bench_score,
    github     = pct_rank(log1p(m$github_stars)),
    recency    = 0.5^(pmax(m$days_since_update, 0) / THRESHOLDS$recency_half_life_days),
    docs       = m$doc_score
  )
  rownames(sig) <- m$id
  sig
}

normalise_weights <- function(weights) {
  w <- pmax(as.numeric(weights[names(SIGNALS)]), 0)
  names(w) <- names(SIGNALS)
  w[is.na(w)] <- 0
  if (sum(w) == 0) w[] <- 1
  w / sum(w)
}

score_models <- function(sig, weights, missing = "conservative") {
  w <- normalise_weights(weights)
  fill <- MISSING_POLICIES[[missing]]
  if (!nrow(sig)) {
    return(list(composite = numeric(), coverage = numeric(), contrib = sig,
                imputed = numeric(), weights = w))
  }
  W <- matrix(w[colnames(sig)], nrow(sig), ncol(sig), byrow = TRUE)
  avail <- !is.na(sig)
  coverage <- rowSums(W * avail)
  vals <- sig
  vals[!avail] <- 0
  if (is.na(fill)) {
    # "ignore": weighted mean over available signals only.
    contrib <- vals * W * avail / ifelse(coverage > 0, coverage, 1)
    imputed <- rep(0, nrow(sig))
  } else {
    contrib <- vals * W * avail
    imputed <- rowSums(fill * W * !avail)
  }
  dimnames(contrib) <- dimnames(sig)
  names(imputed) <- rownames(sig)
  composite <- rowSums(contrib) + imputed
  composite[coverage == 0] <- NA
  list(composite = composite, coverage = coverage, contrib = contrib,
       imputed = imputed, weights = w)
}

eligible <- function(m, coverage) {
  !m$download_anomaly & coverage >= THRESHOLDS$min_coverage_eligible
}

# Ranked table: eligible models first, then by composite.
rank_models <- function(m, sc) {
  m$composite <- sc$composite
  m$coverage <- sc$coverage
  m$eligible <- eligible(m, sc$coverage)
  ord <- order(!m$eligible, -m$composite, -m$downloads, na.last = TRUE)
  m <- m[ord, , drop = FALSE]
  m$rank <- seq_len(nrow(m))
  attr(m, "order") <- ord
  m
}
