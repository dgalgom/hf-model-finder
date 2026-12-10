# Rules-based recommendation with explicit, reproducible reasoning.
# Every sentence is generated from the data in the table; nothing is free text.

signal_phrase <- function(key, row, sigval, prefer) {
  switch(key,
    downloads = sprintf("%s for pulls (%s all-time)", ordinal_pct(sigval), fmt_count(row$pulls)),
    tasks     = {
      have <- intersect(prefer, row$capabilities[[1]])
      sprintf("has %d of %d preferred capabilities (%s)", length(have), length(prefer),
              if (length(have)) paste(have, collapse = ", ") else "none")
    },
    context   = sprintf("%s for context window (%s on %s)", ordinal_pct(sigval), row$tag_context_label, row$tag),
    price     = sprintf("cloud usage tier '%s'", row$usage),
    speed     = sprintf("%s for speed (%s active parameters%s)", ordinal_pct(sigval), fmt_params_b(row$active_b),
                        if (isTRUE(row$moe)) sprintf(" of %s, mixture of experts", fmt_params_b(row$total_b)) else ""))
}

signal_lower <- function(keys) tolower(SIGNALS[keys])

model_caveats <- function(row, run_on) {
  out <- character()
  if (row$licence_class != "permissive") {
    out <- c(out, sprintf("Licence '%s' is %s: %s.", row$licence_label, row$licence_class, row$licence_note))
  }
  if (!is.na(row$days_since_update) && row$days_since_update > THRESHOLDS$stale_days) {
    out <- c(out, sprintf("Not updated on Ollama for %d days.", round(row$days_since_update)))
  }
  if (!isTRUE(row$tags_ok)) out <- c(out, "Its tag list could not be read, so its tag, size and context window are unknown; check the model page.")
  if (run_on == "local" && !is.na(row$tag_size_gb) && row$tag_size_gb > THRESHOLDS$large_size_gb) {
    out <- c(out, sprintf("%s download: needs workstation-class memory.", fmt_gb(row$tag_size_gb)))
  }
  if (run_on == "local" && !is.na(row$vram_share) && row$vram_share < 1) {
    out <- c(out, sprintf("Estimated memory (%s) is above your VRAM: about %s of the model would run from system RAM, which makes generation slower%s.",
      fmt_gb(row$mem_gb), fmt_pct(1 - row$vram_share),
      if (isTRUE(row$moe)) "; a mixture of experts computes only its active parameters per token, so it slows down less than a dense model of the same size" else ""))
  }
  if (run_on == "local" && isFALSE(row$kv_exact) && !is.na(row$mem_gb)) {
    out <- c(out, sprintf("The memory estimate is an upper bound (%s to %s): this architecture (%s) uses sliding-window or compressed attention, whose layer pattern the model page does not show.",
      fmt_gb(row$mem_low_gb), fmt_gb(row$mem_gb), row$arch))
  }
  gen <- !any(row$capabilities[[1]] %in% c("embedding", "decision"))
  if (gen && !is.na(row$tag_context) && row$tag_context < THRESHOLDS$short_context) {
    out <- c(out, sprintf("Short context window (%s) for a generative model.", row$tag_context_label))
  }
  if (run_on == "cloud" && !is.na(row$price_tier) && row$price_tier >= 3) {
    out <- c(out, sprintf("'%s' on Ollama Cloud: it uses your plan's allowance faster than lower tiers.", row$usage))
  }
  out
}

build_verdict <- function(res, weights, missing = "conservative") {
  m0 <- res$models
  if (!nrow(m0)) return(NULL)
  app <- res$applicable
  sig <- signal_matrix(m0)
  sc <- score_models(sig, weights, missing, app)
  ranked <- rank_models(m0, sc)
  sig_r <- sig[ranked$name, , drop = FALSE]
  contrib_r <- sc$contrib[ranked$name, , drop = FALSE]

  pool_e <- ranked[ranked$eligible, , drop = FALSE]
  fallback <- !nrow(pool_e)
  if (fallback) pool_e <- ranked[!is.na(ranked$composite), , drop = FALSE]
  if (!nrow(pool_e)) return(NULL)

  pick <- pool_e[1, ]
  ru <- if (nrow(pool_e) > 1) pool_e[2, ] else NULL
  margin <- if (is.null(ru)) NA_real_ else pick$composite - ru$composite

  # Robustness: re-rank the same candidates under alternative weightings.
  rob <- do.call(rbind, lapply(names(SCENARIOS), function(s) {
    sc2 <- score_models(sig[pool_e$name, , drop = FALSE], SCENARIOS[[s]], missing, app)
    o <- order(-sc2$composite, -pool_e$pulls, na.last = TRUE)
    data.frame(scenario = s, top = pool_e$name[o[1]], pick_rank = match(pick$name, pool_e$name[o]), stringsAsFactors = FALSE)
  }))
  n_robust <- sum(rob$pick_rank == 1)

  cp <- contrib_r[pick$name, ]
  drivers <- names(sort(cp[cp > 0], decreasing = TRUE))[seq_len(min(3, sum(cp > 0)))]
  driver_txt <- vapply(drivers, function(k) signal_phrase(k, pick, sig_r[pick$name, k], res$opts$prefer), "")

  h2h <- ""
  if (!is.null(ru)) {
    d <- sig_r[pick$name, app] - sig_r[ru$name, app]
    lead <- names(d)[!is.na(d) & d >= 0.15]
    trail <- names(d)[!is.na(d) & d <= -0.15]
    h2h <- sprintf("Against the runner-up %s (score %.2f), it is ahead on %s%s.", ru$name, ru$composite,
      if (length(lead)) collapse_and(signal_lower(lead)) else "no signal by a wide margin",
      if (length(trail)) paste0(" and behind on ", collapse_and(signal_lower(trail))) else "")
  }

  miss_sig <- app[is.na(sig_r[pick$name, app])]
  cov_txt <- sprintf("%s of the scoring weight is backed by data for this model%s. Signals used in this search: %s.",
    fmt_pct(pick$coverage),
    if (length(miss_sig)) paste0("; missing: ", collapse_and(signal_lower(miss_sig)),
      if (is.na(MISSING_POLICIES[[missing]])) " (weights re-normalised over available signals)"
      else sprintf(" (scored %.2f under the %s missing-evidence policy)", MISSING_POLICIES[[missing]], missing)) else "",
    collapse_and(signal_lower(app)))

  rob_txt <- sprintf("It stays first in %d of %d alternative weightings (%s)%s.",
    n_robust, nrow(rob), paste(rob$scenario, collapse = ", "),
    if (n_robust < nrow(rob)) {
      lost <- rob[rob$pick_rank != 1, ]
      paste0("; it drops to ", paste(sprintf("#%d under %s (%s leads)", lost$pick_rank, lost$scenario, lost$top), collapse = ", "))
    } else "")

  tie <- !is.na(margin) && margin < THRESHOLDS$tie_margin
  confidence <- if (fallback || pick$coverage < THRESHOLDS$min_coverage_eligible || n_robust <= 1 || tie) {
    "Low"
  } else if (pick$coverage >= 0.85 && n_robust >= 3 && (is.na(margin) || margin >= THRESHOLDS$clear_margin)) {
    "High"
  } else "Moderate"

  alt <- character()
  if (!is.null(ru)) {
    if (res$run_on == "local" && !is.na(pick$tag_size_gb) && !is.na(ru$tag_size_gb) && ru$tag_size_gb < 0.5 * pick$tag_size_gb) {
      alt <- c(alt, sprintf("memory is tight (%s vs %s download)", fmt_gb(ru$tag_size_gb), fmt_gb(pick$tag_size_gb)))
    }
    if (res$run_on == "cloud" && !is.na(pick$price_tier) && !is.na(ru$price_tier) && ru$price_tier < pick$price_tier) {
      alt <- c(alt, sprintf("cost matters more ('%s' vs '%s')", ru$usage, pick$usage))
    }
    if (!is.na(pick$tag_context) && !is.na(ru$tag_context) && ru$tag_context > pick$tag_context) {
      alt <- c(alt, sprintf("you need a longer context (%s vs %s)", ru$tag_context_label, pick$tag_context_label))
    }
    if (pick$licence_class != "permissive" && ru$licence_class == "permissive") alt <- c(alt, "you need a fully permissive licence")
  }

  # Practical alternative: a smaller download (local) or a cheaper tier (cloud).
  budget <- ""; budget_name <- NA_character_
  if (res$run_on == "local") {
    lim <- THRESHOLDS$budget_size_gb
    if (!is.na(pick$tag_size_gb) && pick$tag_size_gb > lim) {
      small <- pool_e[!is.na(pool_e$tag_size_gb) & pool_e$tag_size_gb <= lim, , drop = FALSE]
      if (nrow(small)) {
        s1 <- small[1, ]; budget_name <- s1$name
        budget <- sprintf("Best option with a download of %s or less: %s (tag %s, %s, score %.2f, rank #%d). The %s tag of the recommended model is %s.",
                          fmt_gb(lim), s1$name, s1$tag, fmt_gb(s1$tag_size_gb), s1$composite, match(s1$name, pool_e$name),
                          pick$tag, fmt_gb(pick$tag_size_gb))
      }
    }
  } else if (!is.na(pick$price_tier) && pick$price_tier > 1) {
    cheap <- pool_e[!is.na(pool_e$price_tier) & pool_e$price_tier < pick$price_tier, , drop = FALSE]
    if (nrow(cheap)) {
      s1 <- cheap[1, ]; budget_name <- s1$name
      budget <- sprintf("Best option on a lower usage tier: %s ('%s', score %.2f, rank #%d).", s1$name, s1$usage, s1$composite, match(s1$name, pool_e$name))
    }
  }

  headline <- if (tie) {
    sprintf("%s and %s are effectively tied (composite margin %.3f, below the %.2f tie threshold); %s is listed first.",
            pick$name, ru$name, margin, THRESHOLDS$tie_margin, pick$name)
  } else {
    sprintf("%s ranks first of %d eligible candidates with a composite score of %.2f%s.",
            pick$name, nrow(pool_e), pick$composite, if (is.na(margin)) "" else sprintf(" (margin %.2f over the runner-up)", margin))
  }

  list(
    pick = pick, runner_up = ru, margin = margin, confidence = confidence, fallback = fallback,
    headline = headline,
    why = paste0("Main drivers: ", collapse_and(driver_txt), "."),
    h2h = h2h, robustness = rob_txt, coverage = cov_txt,
    budget = budget, budget_name = budget_name,
    alternative = if (length(alt)) sprintf("Consider %s instead if %s.", ru$name, collapse_and(alt)) else "",
    caveats = c(if (fallback) "No candidate met the data-coverage rule; this pick is the best available, not a confident recommendation." else character(),
                model_caveats(pick, res$run_on),
                "These signals measure adoption, fit, price and size, not the quality of the answers: Ollama pages publish no benchmark results. Evaluate the top models on your own data before relying on one."),
    ranked = ranked, signals = sig_r, contrib = contrib_r, imputed = sc$imputed[ranked$name],
    weights = sc$weights, missing = missing, robustness_table = rob, applicable = app
  )
}
