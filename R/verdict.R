# Rules-based recommendation with explicit, reproducible reasoning.
# Every sentence is generated from the data in the table; nothing is free text.

signal_phrase <- function(key, row, sigval, bench_detail) {
  switch(key,
    downloads  = sprintf("%s for 30-day downloads (%s)", ordinal_pct(sigval), fmt_count(row$downloads)),
    likes      = sprintf("%s for community likes (%s likes)", ordinal_pct(sigval), fmt_count(row$likes)),
    trending   = sprintf("%s for trending momentum", ordinal_pct(sigval)),
    benchmarks = {
      d <- bench_detail[bench_detail$model_id == row$id, , drop = FALSE]
      d <- d[order(-d$pct), , drop = FALSE]
      parts <- sprintf("%s #%d of %d", d$dataset_id, as.integer(d$rank), as.integer(d$n))
      sprintf("benchmark leaderboards at the %s on average (%s)", ordinal_pct(sigval),
              collapse_and(utils::head(parts, 3)))
    },
    github     = sprintf("%s for GitHub stars (%s on %s)", ordinal_pct(sigval), fmt_count(row$github_stars), row$github_repo),
    recency    = sprintf("maintained recently (last update %d days ago)", round(row$days_since_update)),
    docs       = {
      ch <- row$doc_checks[[1]]
      sprintf("documentation passes %d of %d checks", sum(ch, na.rm = TRUE), sum(!is.na(ch)))
    })
}

model_caveats <- function(row, language_relevant) {
  out <- character()
  if (row$licence_class != "permissive") {
    out <- c(out, sprintf("Licence '%s' is %s: %s.", row$licence, row$licence_class, row$licence_note))
  }
  if (language_relevant && row$language_status == "undeclared") {
    out <- c(out, "The model card does not declare a language; verify English performance before use.")
  }
  if (isTRUE(row$gated)) out <- c(out, "Gated repository: users must accept the author's terms on the Hub before downloading.")
  if (is.na(row$bench_score)) {
    out <- c(out, "No ranked results on Hugging Face benchmark leaderboards, so quality evidence is indirect (popularity and documentation).")
  }
  if (!is.na(row$days_since_update) && row$days_since_update > THRESHOLDS$stale_days) {
    out <- c(out, sprintf("Not updated for %d days.", round(row$days_since_update)))
  }
  if (is.na(row$params_b)) {
    out <- c(out, "Parameter count not published in the repo metadata; check hardware needs.")
  } else if (row$params_b > THRESHOLDS$large_model_b) {
    out <- c(out, sprintf("%s parameters: needs multi-GPU or hosted inference.", fmt_params(row$params_b)))
  }
  base_owners <- tolower(sub("/.*$", "", strsplit(row$base_model, ",")[[1]]))
  if (nzchar(row$relation) && !all(base_owners == tolower(row$author))) {
    out <- c(out, sprintf("Third-party derivative (%s of %s): check the base model's licence and card too.", row$relation, row$base_model))
  }
  if (isTRUE(row$download_anomaly)) {
    out <- c(out, sprintf("Download count looks inflated relative to likes (%.1f likes per million downloads), typical of automated pulls.", row$likes_per_m))
  }
  out
}

build_verdict <- function(res, weights, missing = "conservative") {
  m0 <- res$models
  if (!nrow(m0)) return(NULL)
  sig <- signal_matrix(m0)
  sc <- score_models(sig, weights, missing)
  ranked <- rank_models(m0, sc)
  sig_r <- sig[ranked$id, , drop = FALSE]
  contrib_r <- sc$contrib[ranked$id, , drop = FALSE]

  pool_e <- ranked[ranked$eligible, , drop = FALSE]
  fallback <- !nrow(pool_e)
  if (fallback) pool_e <- ranked[!is.na(ranked$composite), , drop = FALSE]
  if (!nrow(pool_e)) return(NULL)

  pick <- pool_e[1, ]
  ru <- if (nrow(pool_e) > 1) pool_e[2, ] else NULL
  margin <- if (is.null(ru)) NA_real_ else pick$composite - ru$composite

  # Robustness: re-rank the same candidates under alternative weightings.
  rob <- do.call(rbind, lapply(names(SCENARIOS), function(s) {
    sc2 <- score_models(sig[pool_e$id, , drop = FALSE], SCENARIOS[[s]], missing)
    o <- order(-sc2$composite, na.last = TRUE)
    data.frame(scenario = s, top = pool_e$id[o[1]],
               pick_rank = match(pick$id, pool_e$id[o]), stringsAsFactors = FALSE)
  }))
  n_robust <- sum(rob$pick_rank == 1)

  # Drivers: the three largest weighted contributions.
  cp <- contrib_r[pick$id, ]
  drivers <- names(sort(cp[cp > 0], decreasing = TRUE))[seq_len(min(3, sum(cp > 0)))]
  driver_txt <- vapply(drivers, function(k) signal_phrase(k, pick, sig_r[pick$id, k], res$bench_detail), "")

  # Head-to-head with the runner-up on signals both have.
  h2h <- ""
  if (!is.null(ru)) {
    d <- sig_r[pick$id, ] - sig_r[ru$id, ]
    lead <- names(d)[!is.na(d) & d >= 0.15]
    trail <- names(d)[!is.na(d) & d <= -0.15]
    h2h <- sprintf("Against the runner-up %s (score %.2f), it is ahead on %s%s.",
      ru$id, ru$composite,
      if (length(lead)) collapse_and(signal_lower(lead)) else "no signal by a wide margin",
      if (length(trail)) paste0(" and behind on ", collapse_and(signal_lower(trail))) else "")
  }

  miss_sig <- names(SIGNALS)[is.na(sig_r[pick$id, ])]
  cov_txt <- sprintf("%s of the scoring weight is backed by data for this model%s.",
    fmt_pct(pick$coverage),
    if (length(miss_sig)) paste0("; missing: ", collapse_and(signal_lower(miss_sig)),
      if (is.na(MISSING_POLICIES[[missing]])) " (weights re-normalised over available signals)"
      else sprintf(" (each scored %.2f under the %s missing-evidence policy)", MISSING_POLICIES[[missing]], missing)) else "")

  rob_txt <- sprintf("It stays first in %d of %d alternative weightings (%s)%s.",
    n_robust, nrow(rob), paste(rob$scenario, collapse = ", "),
    if (n_robust < nrow(rob)) {
      lost <- rob[rob$pick_rank != 1, ]
      paste0("; it drops to ", paste(sprintf("#%d under %s (%s leads)", lost$pick_rank, lost$scenario, lost$top), collapse = ", "))
    } else "")

  has_bench <- !is.na(pick$bench_score)
  confidence <- if (fallback || pick$coverage < THRESHOLDS$min_coverage_eligible || n_robust <= 1 ||
                    (!has_bench && !is.na(margin) && margin < THRESHOLDS$tie_margin)) {
    "Low"
  } else if (pick$coverage >= 0.85 && has_bench && n_robust >= 3 &&
             (is.na(margin) || margin >= THRESHOLDS$clear_margin)) {
    "High"
  } else "Moderate"

  alt <- character()
  if (!is.null(ru)) {
    if (!is.na(pick$params_b) && !is.na(ru$params_b) && ru$params_b < 0.5 * pick$params_b) {
      alt <- c(alt, sprintf("hardware is constrained (%s vs %s parameters)", fmt_params(ru$params_b), fmt_params(pick$params_b)))
    }
    if (!has_bench && !is.na(ru$bench_score)) alt <- c(alt, "you need benchmark-backed evidence")
    if (pick$licence_class != "permissive" && ru$licence_class == "permissive") alt <- c(alt, "you need a fully permissive licence")
    if (isTRUE(pick$gated) && !isTRUE(ru$gated)) alt <- c(alt, "you want an ungated download")
  }

  # Practical alternative within a modest hardware budget.
  budget <- ""
  budget_id <- NA_character_
  b_lim <- THRESHOLDS$budget_params_b
  if (!is.na(pick$params_b) && pick$params_b > b_lim) {
    small <- pool_e[!is.na(pool_e$params_b) & pool_e$params_b <= b_lim, , drop = FALSE]
    if (nrow(small)) {
      s1 <- small[1, ]
      budget_id <- s1$id
      warn <- c(if (is.na(s1$bench_score)) "no benchmark evidence",
                if (!is.na(s1$days_since_update) && s1$days_since_update > THRESHOLDS$stale_days)
                  sprintf("not updated for %d days", round(s1$days_since_update)))
      budget <- sprintf("Best option at or under %gB parameters (single GPU): %s (%s, score %.2f, rank #%d overall)%s.",
                        b_lim, s1$id, fmt_params(s1$params_b), s1$composite, match(s1$id, pool_e$id),
                        if (length(warn)) paste0("; note: ", paste(warn, collapse = ", ")) else "")
    }
  }

  headline <- if (!is.na(margin) && margin < THRESHOLDS$tie_margin) {
    sprintf("%s and %s are effectively tied (composite margin %.3f, below the %.2f tie threshold); %s is listed first.", pick$id, ru$id, margin, THRESHOLDS$tie_margin, pick$id)
  } else {
    sprintf("%s ranks first of %d eligible candidates with a composite score of %.2f%s.",
            pick$id, nrow(pool_e), pick$composite,
            if (is.na(margin)) "" else sprintf(" (margin %.2f over the runner-up)", margin))
  }

  list(
    pick = pick, runner_up = ru, margin = margin, confidence = confidence, fallback = fallback,
    headline = headline,
    why = paste0("Main drivers: ", collapse_and(driver_txt), "."),
    h2h = h2h, robustness = rob_txt, coverage = cov_txt,
    budget = budget, budget_id = budget_id,
    alternative = if (length(alt)) sprintf("Consider %s instead if %s.", ru$id, collapse_and(alt)) else "",
    caveats = c(if (fallback) "No candidate met the eligibility rules (data coverage and download-anomaly check); this pick is the best available, not a confident recommendation." else character(),
                model_caveats(pick, res$language_relevant)),
    ranked = ranked, signals = sig_r, contrib = contrib_r, imputed = sc$imputed[ranked$id],
    weights = sc$weights, missing = missing, robustness_table = rob
  )
}

# Signal names in running text (keeps the proper noun "GitHub").
signal_lower <- function(keys) sub("^github", "GitHub", tolower(SIGNALS[keys]))
