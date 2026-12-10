# Composite score.
#
# Each signal is put on a 0-1 scale, using only what the Ollama model pages show:
#   downloads -> percentile rank of all-time pulls among the analysed models (log scale);
#   tasks     -> share of the user's preferred capabilities the model has;
#   context   -> percentile rank of the chosen tag's context window;
#   price     -> cloud usage tier: Low 1, Medium 0.67, High 0.33, Extra High 0;
#   speed     -> percentile rank of fewer active parameters (log scale).
# Signals that do not apply to a search (see applicable_signals()) get weight 0
# and the remaining weights are re-normalised. Within the applicable signals, a
# model's missing value follows the missing-evidence policy (default: a
# conservative 0.25), and `coverage` reports the share of the applicable weight
# backed by data.

signal_matrix <- function(m) {
  sig <- cbind(
    downloads = pct_rank(log1p(m$pulls)),
    tasks     = m$task_match,
    context   = pct_rank(log2(m$tag_context)),
    price     = (4 - m$price_tier) / 3,
    speed     = pct_rank(-log(if (is.null(m$active_b)) rep(NA_real_, nrow(m)) else m$active_b))
  )
  rownames(sig) <- m$name
  sig
}

normalise_weights <- function(weights, applicable = names(SIGNALS)) {
  w <- pmax(as.numeric(weights[names(SIGNALS)]), 0)
  names(w) <- names(SIGNALS)
  w[is.na(w)] <- 0
  w[!names(w) %in% applicable] <- 0
  if (sum(w) == 0) w[names(w) %in% applicable] <- 1
  w / sum(w)
}

score_models <- function(sig, weights, missing = "conservative", applicable = names(SIGNALS)) {
  w <- normalise_weights(weights, applicable)
  fill <- MISSING_POLICIES[[missing]]
  if (!nrow(sig)) {
    return(list(composite = numeric(), coverage = numeric(), contrib = sig, imputed = numeric(), weights = w))
  }
  W <- matrix(w[colnames(sig)], nrow(sig), ncol(sig), byrow = TRUE)
  avail <- !is.na(sig)
  coverage <- rowSums(W * avail)
  vals <- sig
  vals[!avail] <- 0
  if (is.na(fill)) {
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
  list(composite = composite, coverage = coverage, contrib = contrib, imputed = imputed, weights = w)
}

eligible <- function(coverage) coverage >= THRESHOLDS$min_coverage_eligible

# Ranked table: eligible models first, then by composite, then by pulls.
rank_models <- function(m, sc) {
  m$composite <- sc$composite
  m$coverage <- sc$coverage
  m$eligible <- eligible(sc$coverage)
  ord <- order(!m$eligible, -m$composite, -m$pulls, na.last = TRUE)
  m <- m[ord, , drop = FALSE]
  m$rank <- seq_len(nrow(m))
  m
}
