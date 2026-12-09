# HTML building blocks. All API-derived strings go through htmltools tags or
# htmlEscape(), never pasted raw into markup.

# Categorical slots 1-7 of the validated reference palette (dataviz skill),
# fixed order = SIGNALS order. Checked with validate_palette.js (light mode):
# all hard checks pass; 4 slots < 3:1 vs white -> relief via tooltips + table.
SIGNAL_COLOURS <- c(
  downloads = "#257de0", likes = "#f47230", trending = "#00b894", benchmarks = "#f2a600",
  github = "#ee7fac", recency = "#008a17", docs = "#6a4ce2"
)

hf_link <- function(id, text = id) {
  htmltools::tags$a(href = paste0("https://huggingface.co/", id), target = "_blank",
                    rel = "noopener", text)
}

confidence_badge <- function(level) {
  cls <- switch(level, High = "conf-high", Moderate = "conf-mod", "conf-low")
  icon <- switch(level, High = "\u25CF\u25CF\u25CF", Moderate = "\u25CF\u25CF\u25CB", "\u25CF\u25CB\u25CB")
  htmltools::span(class = paste("conf", cls), htmltools::span(class = "conf-dots", `aria-hidden` = "true", icon),
                  paste(level, "confidence"))
}

# Shortcut buttons under the verdict, so the analysis tabs are discoverable.
deeper_bar <- function(pick_id, eval_ok, eval_why = "not available for this task") {
  htmltools::div(class = "deeper",
    htmltools::span(class = "deeper-label", "Go deeper:"),
    shiny::actionButton("quick_lineage", "Map lineage and verify weights", class = "btn-sm btn-outline-dark",
                        title = paste("Maps the family of", pick_id, "(Lineage tab); weight verification is one click from there.")),
    shiny::actionButton("quick_eval", if (eval_ok) "Evaluate on your data" else sprintf("Evaluate on your data (%s)", eval_why),
                        class = "btn-sm btn-outline-dark", disabled = if (!eval_ok) TRUE),
    shiny::actionButton("quick_ranking", "Full ranking and score breakdown", class = "btn-sm btn-outline-dark"))
}

# Step "3. Run" of the evaluation tab: who pays depends on HFMF_EVAL_MODE (R/eval_access.R).
eval_run_controls <- function(mode, limits = eval_limits(), connected_as = NULL) {
  if (identical(mode, "byo") && !is.null(connected_as)) return(htmltools::tagList(
    htmltools::p(class = "fine", sprintf("Runs use the Hugging Face token you connected (account %s). It needs the 'Make calls to Inference Providers' permission.", connected_as)),
    shiny::checkboxInput("eval_consent", "I understand this sends my examples to Inference Providers using my token, and usage is billed to my Hugging Face account.", FALSE)))
  if (identical(mode, "byo")) return(htmltools::tagList(
    shiny::passwordInput("eval_token", "Your Hugging Face token", placeholder = "hf_..."),
    htmltools::p(class = "fine", "A fine-grained token with the 'Make calls to Inference Providers' permission. It is used only for your run in this browser session and is not stored, cached or logged."),
    shiny::checkboxInput("eval_consent", "I understand this sends my examples to Inference Providers using my token, and usage is billed to my Hugging Face account.", FALSE)))
  htmltools::tagList(
    shiny::checkboxInput("eval_consent", "I understand this sends my examples to Inference Providers using the server's HF_TOKEN, and usage is billed to that account.", FALSE),
    if (identical(mode, "server")) htmltools::p(class = "fine",
      sprintf("Limits on this server: %d run(s) per session and %d per hour in total.", limits$per_session, limits$per_hour)))
}

verdict_card <- function(v, res, eval_text = "", lineage = list(text = "", caveat = character())) {
  if (is.null(v)) {
    return(htmltools::div(class = "verdict empty",
      htmltools::h2("No recommendation"),
      htmltools::p("No candidate passed the constraints. Relax the licence, language or size filters, or check the Excluded tab.")))
  }
  p <- v$pick
  facts <- htmltools::tags$dl(class = "facts",
    htmltools::tags$dt("Composite"), htmltools::tags$dd(sprintf("%.2f", p$composite)),
    htmltools::tags$dt("Data coverage"), htmltools::tags$dd(fmt_pct(p$coverage)),
    htmltools::tags$dt("Parameters"), htmltools::tags$dd(fmt_params(p$params_b)),
    htmltools::tags$dt("Licence"), htmltools::tags$dd(p$licence %||% "\u2013"),
    htmltools::tags$dt("Downloads (30 d)"), htmltools::tags$dd(fmt_count(p$downloads)),
    htmltools::tags$dt("Likes"), htmltools::tags$dd(fmt_count(p$likes))
  )
  sec <- function(title, txt) if (nzchar(txt)) htmltools::div(class = "vsec", htmltools::h4(title), htmltools::p(txt))
  htmltools::div(class = "verdict",
    htmltools::div(class = "verdict-head",
      htmltools::div(
        htmltools::div(class = "eyebrow", "Recommended model"),
        htmltools::h2(class = "pick", hf_link(p$id)),
        confidence_badge(v$confidence)),
      facts),
    htmltools::p(class = "lead", v$headline),
    htmltools::div(class = "vgrid",
      sec("Why this model", v$why),
      sec("Versus the runner-up", v$h2h),
      sec("Robustness to the weights", v$robustness),
      sec("Evidence coverage", v$coverage),
      sec("If hardware is limited", v$budget),
      sec("When to choose the runner-up", v$alternative),
      sec("On your own data", eval_text),
      sec("Lineage", lineage$text)),
    if (length(c(v$caveats, lineage$caveat))) htmltools::div(class = "caveats",
      htmltools::h4("Check before adopting"),
      htmltools::tags$ul(lapply(c(v$caveats, lineage$caveat), htmltools::tags$li))),
    htmltools::p(class = "fine",
      "Licence classes are an indicative reading of the licence identifier, not legal advice. ",
      "Rules and thresholds are listed on the Method tab.")
  )
}

breakdown_chart <- function(v, top = 15) {
  r <- v$ranked[!is.na(v$ranked$composite), , drop = FALSE]
  r <- utils::head(r, top)
  if (!nrow(r)) return(htmltools::p("No scored models."))
  legend <- htmltools::div(class = "legend",
    lapply(names(SIGNALS), function(k) htmltools::span(class = "lg",
      htmltools::span(class = "sw", style = paste0("background:", SIGNAL_COLOURS[[k]])), SIGNALS[[k]])),
    if (any(v$imputed > 0)) htmltools::span(class = "lg", htmltools::span(class = "sw sw-imp"),
                                             "Missing evidence (policy value)"))
  rows <- lapply(seq_len(nrow(r)), function(i) {
    id <- r$id[i]
    cp <- v$contrib[id, ]
    segs <- lapply(names(SIGNALS), function(k) {
      if (cp[[k]] <= 0) return(NULL)
      raw <- v$signals[id, k]
      htmltools::span(class = "seg", style = sprintf("width:%.2f%%;background:%s", 100 * cp[[k]], SIGNAL_COLOURS[[k]]),
        title = sprintf("%s: normalised %.2f x weight %.2f = %.3f", SIGNALS[[k]], raw, v$weights[[k]], cp[[k]]))
    })
    imp <- v$imputed[[id]]
    if (imp > 0) segs <- c(segs, list(htmltools::span(class = "seg seg-imp",
      style = sprintf("width:%.2f%%", 100 * imp), title = sprintf("Missing signals at policy value: %.3f", imp))))
    htmltools::div(class = paste("brow", if (!r$eligible[i]) "inelig"),
      htmltools::span(class = "bname", title = id, sprintf("%d. %s", r$rank[i], id)),
      htmltools::span(class = "btrack", segs),
      htmltools::span(class = "bval", sprintf("%.2f", r$composite[i])))
  })
  htmltools::div(class = "breakdown", legend,
    htmltools::p(class = "fine", "Bar length = composite score on a 0-1 scale; each segment is a signal's weighted contribution. Hover a segment for its arithmetic. Greyed rows are ineligible for the recommendation."),
    rows)
}

display_table <- function(v) {
  r <- v$ranked
  sig <- v$signals[r$id, , drop = FALSE]
  flags <- vapply(seq_len(nrow(r)), function(i) {
    f <- c(if (!r$eligible[i]) "ineligible", if (r$download_anomaly[i]) "download anomaly",
           if (isTRUE(r$gated[i])) "gated", if (r$licence_class[i] != "permissive") r$licence_class[i],
           if (r$language_status[i] == "undeclared") "language undeclared")
    paste(f, collapse = ", ")
  }, "")
  data.frame(
    Rank = r$rank,
    Model = sprintf('<a href="https://huggingface.co/%s" target="_blank" rel="noopener">%s</a>',
                    htmltools::htmlEscape(r$id, attribute = TRUE), htmltools::htmlEscape(r$id)),
    Score = round(r$composite, 3),
    Coverage = round(r$coverage, 2),
    `Downloads 30d` = r$downloads,
    Likes = r$likes,
    `Trending pct` = round(sig[, "trending"], 2),
    `Benchmark pct` = round(sig[, "benchmarks"], 2),
    `GitHub stars` = r$github_stars,
    `Docs` = round(r$doc_score, 2),
    `Days since update` = round(r$days_since_update),
    `Params (B)` = round(r$params_b, 2),
    Licence = r$licence,
    Language = vapply(r$language, function(l) if (length(l)) paste(utils::head(l, 4), collapse = " ") else "\u2013", ""),
    `Derived from` = ifelse(nzchar(r$base_model), paste(r$relation, "of", r$base_model), "\u2013"),
    Flags = flags,
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

export_table <- function(v) {
  d <- display_table(v)
  d$Model <- v$ranked$id
  d$Language <- vapply(v$ranked$language, paste, "", collapse = " ")
  d$GitHub_repo <- v$ranked$github_repo
  d
}

model_detail <- function(id, v, res) {
  r <- v$ranked[v$ranked$id == id, ]
  sig <- v$signals[id, ]
  sig_rows <- lapply(names(SIGNALS), function(k) htmltools::tags$tr(
    htmltools::tags$td(SIGNALS[[k]]),
    htmltools::tags$td(class = "num", if (is.na(sig[[k]])) "missing" else sprintf("%.2f", sig[[k]])),
    htmltools::tags$td(class = "num", sprintf("%.2f", v$weights[[k]])),
    htmltools::tags$td(class = "num", sprintf("%.3f", v$contrib[id, k]))))
  bd <- res$bench_detail[res$bench_detail$model_id == id, , drop = FALSE]
  ch <- r$doc_checks[[1]]
  htmltools::div(class = "detail",
    htmltools::p(hf_link(id, "Open on Hugging Face"),
      if (!is.na(r$github_repo)) htmltools::span(" \u00B7 ", htmltools::tags$a(
        href = paste0("https://github.com/", r$github_repo), target = "_blank", rel = "noopener",
        paste0("GitHub: ", r$github_repo, if (!is.na(r$github_stars)) paste0(" (", fmt_count(r$github_stars), " stars)"))))),
    htmltools::h5("Signals"),
    htmltools::tags$table(class = "table table-sm",
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Signal"), htmltools::tags$th(class = "num", "Normalised"),
        htmltools::tags$th(class = "num", "Weight"), htmltools::tags$th(class = "num", "Contribution"))),
      htmltools::tags$tbody(sig_rows)),
    htmltools::p(class = "fine", sprintf("Composite %.3f = contributions %.3f + missing-evidence value %.3f. Coverage %s.",
      r$composite, sum(v$contrib[id, ]), v$imputed[[id]], fmt_pct(r$coverage))),
    htmltools::h5("Benchmark leaderboards"),
    if (nrow(bd)) htmltools::tags$ul(lapply(seq_len(nrow(bd)), function(i) htmltools::tags$li(
      sprintf("%s: rank %d of %d (percentile %.2f), score %s, %s", bd$dataset_id[i], as.integer(bd$rank[i]),
              as.integer(bd$n[i]), bd$pct[i], format(bd$value[i]), if (bd$verified[i]) "verified" else "unverified"))))
    else htmltools::p("No ranked results on Hub benchmark leaderboards."),
    htmltools::h5("Documentation checks"),
    htmltools::tags$ul(class = "checks", lapply(names(ch), function(k) htmltools::tags$li(
      if (is.na(ch[[k]])) "? " else if (ch[[k]]) "\u2713 " else "\u2717 ",
      DOC_CHECK_LABELS[[k]], if (is.na(ch[[k]])) " (not assessable)"))),
    htmltools::h5("Licence"),
    htmltools::p(sprintf("%s (%s): %s", r$licence %||% "none", r$licence_class, r$licence_note)),
    htmltools::h5("Caveats"),
    {
      cv <- model_caveats(r, res$language_relevant)
      if (length(cv)) htmltools::tags$ul(lapply(cv, htmltools::tags$li)) else htmltools::p("None triggered.")
    }
  )
}

method_panel <- function(res) {
  th <- THRESHOLDS
  htmltools::div(class = "method",
    htmltools::h3("Data sources"),
    htmltools::tags$ul(
      htmltools::tags$li("Hugging Face Hub API: GET /api/models (candidate pool by downloads, likes and trending score), GET /api/models/{id}?expand=evalResults, model card README."),
      htmltools::tags$li("Hugging Face Community Evals: GET /api/datasets/{benchmark}/leaderboard, the Hub's own ranking of every model reporting results on an official benchmark."),
      htmltools::tags$li("GitHub REST API: stars of the model's own repository, detected from its card only when the repository shares an owner or name with the model."),
      htmltools::tags$li("Task list: @huggingface/tasks v0.22.41. Licence identifiers: Hugging Face licence list.")),
    htmltools::h3("Signals"),
    htmltools::tags$ul(
      htmltools::tags$li("Downloads (30 days), likes, trending score and GitHub stars: percentile rank among the analysed candidates (log scale)."),
      htmltools::tags$li(sprintf("Benchmarks: mean percentile position on Hub leaderboards with at least %d models; unverified results weigh %.1f. Using the Hub's rank means higher- vs lower-is-better is handled by the benchmark itself.", th$min_leaderboard_size, th$unverified_weight)),
      htmltools::tags$li(sprintf("Recency: 0.5 ^ (days since last commit / %d).", th$recency_half_life_days)),
      htmltools::tags$li("Documentation: share of checks passed (licence, language, training data, paper, evaluation results, card length, usage example).")),
    htmltools::h3("Rules"),
    htmltools::tags$ul(
      htmltools::tags$li("Non-commercial licences are always excluded; other licence classes follow the constraints panel."),
      htmltools::tags$li("Language: models declaring other languages but not English or 'multilingual' are excluded; undeclared ones are kept and flagged unless the stricter mode is selected. Vision, tabular and RL tasks are exempt."),
      htmltools::tags$li(sprintf("Eligible for the recommendation: data coverage at least %s and no download anomaly (more than %s downloads with fewer than %d likes per million).", fmt_pct(th$min_coverage_eligible), fmt_count(th$anomaly_min_downloads), th$anomaly_likes_per_m)),
      htmltools::tags$li(sprintf("Ties: composite margin below %.2f. Confidence High needs coverage of at least 85%%, benchmark evidence, first place in at least 3 of 4 alternative weightings and a margin of %.2f or more; Low if coverage is below the eligibility bar, the pick is first in at most 1 alternative weighting, or it is a near-tie without benchmark evidence.", th$tie_margin, th$clear_margin))),
    htmltools::h3("Evaluate on your data"),
    htmltools::tags$ul(
      htmltools::tags$li("Upload labelled examples (CSV) and compare up to 4 analysed models served by Inference Providers. Chat models run at temperature 0."),
      htmltools::tags$li("Metrics: accuracy and macro-F1 (labels); exact match, token F1 and ROUGE-L after normalising case, punctuation and articles (text); Spearman and Pearson correlation of cosine similarity with your scores (embeddings)."),
      htmltools::tags$li("Results are shown next to the recommendation; with fewer than 30 examples, small differences are within noise."),
      htmltools::tags$li(sprintf("Access on this server: %s.", switch(eval_mode(),
        off = "turned off (HFMF_EVAL_MODE=off, the default)",
        byo = "each visitor uses their own Hugging Face token (HFMF_EVAL_MODE=byo)",
        server = "runs use the server's token, with per-session and per-hour limits (HFMF_EVAL_MODE=server)")))),
    htmltools::h3("Lineage"),
    htmltools::tags$ul(
      htmltools::tags$li("Level 1: declared base models (base_model tags) and the most downloaded fine-tunes, adapters, merges and quantized copies."),
      htmltools::tags$li("Level 2: config.json architecture fingerprints (layers, widths, heads, experts, vocabulary; nested backbones of multimodal models), adapter_config.json base, file format and parameter counts."),
      htmltools::tags$li(sprintf("Level 3: for fine-tunes and merges with the same architecture and unquantized safetensors, the first rows of %d matrices per model are read with range requests and compared (relative distance; identical < %g, related \u2264 %.2f, not related \u2265 %.2f). Distance between weights tracks distance on the model tree (Horwitz et al., ICLR 2025).",
        WEIGHTS$n_tensors, WEIGHTS$identical_max, WEIGHTS$related_max, WEIGHTS$unrelated_min))),
    htmltools::h3("This run"),
    htmltools::p(sprintf("Mode: %s. Retrieved %s UTC. %d HTTP requests, %d answered from the shared cache (cache lifetime %g h). %.1f s.",
      res$meta$mode, format(res$meta$retrieved_at, "%Y-%m-%d %H:%M", tz = "UTC"),
      res$meta$requests, res$meta$cache_hits, cache_ttl_hours(), res$meta$seconds)),
    if (length(res$meta$errors)) htmltools::div(
      htmltools::p(sprintf("%d requests failed; the affected signals are treated as missing:", length(res$meta$errors))),
      htmltools::tags$ul(lapply(utils::head(res$meta$errors, 20), htmltools::tags$li)))
  )
}

snippet_panel <- function() {
  htmltools::div(class = "card usepanel",
    htmltools::div(class = "card-body",
      htmltools::h3(class = "usehead", "Use this model in your pipeline"),
      htmltools::div(class = "usebar",
        shiny::selectInput("snip_model", "Model", width = "260px",
          choices = c("Recommended model" = "pick", "Runner-up" = "runner", "Best option up to 10B parameters" = "budget")),
        shiny::radioButtons("snip_lang", "Language", inline = TRUE, choices = c("Python" = "python", "R" = "r")),
        shiny::radioButtons("snip_mode", "Run on", inline = TRUE,
          choices = c("Hugging Face API (hosted)" = "hosted", "My machine (local)" = "local"))),
      shiny::uiOutput("snippet")))
}

snippet_view <- function(code, note, filename) {
  htmltools::tagList(
    if (length(note) && nzchar(note)) htmltools::p(class = "fine snipnote", note),
    htmltools::div(class = "codewrap",
      htmltools::div(class = "codebar",
        htmltools::span(class = "fine", filename),
        htmltools::span(
          shiny::downloadButton("dl_snippet", "Download", class = "btn-sm btn-outline-secondary"),
          htmltools::tags$button(id = "copy-snippet", type = "button", class = "btn btn-sm btn-primary",
                                 onclick = "hfmfCopy()", "Copy code"))),
      # Built as one string: htmltools would add indentation inside <pre>,
      # which would end up in the copied code.
      htmltools::HTML(paste0('<pre id="snippet-code"><code>', htmltools::htmlEscape(code), "</code></pre>"))))
}

# ---- own-data evaluation --------------------------------------------------------

eval_results_view <- function(ev, pick_id, fake = FALSE) {
  s <- ev$summary
  metric_cols <- intersect(names(EVAL_METRIC_LABELS), names(s))
  disp <- data.frame(Model = s$model, Answered = sprintf("%d / %d", s$answered, s$n), check.names = FALSE)
  for (m in metric_cols) disp[[EVAL_METRIC_LABELS[[m]]]] <- round(s[[m]], 3)
  disp[["Seconds per call"]] <- round(s$seconds, 2)
  head_cells <- lapply(names(disp), function(n) htmltools::tags$th(class = if (n != "Model") "num", n))
  rows <- lapply(seq_len(nrow(disp)), function(i) htmltools::tags$tr(class = if (i == 1) "best",
    lapply(names(disp), function(n) htmltools::tags$td(class = if (n != "Model") "num", as.character(disp[[n]][i])))))
  warn <- character()
  if ("label_overlap" %in% names(s) && any(s$label_overlap < 0.5, na.rm = TRUE)) {
    warn <- c(warn, "Some models return label names that do not match yours (for example LABEL_1 instead of positive). Their accuracy is not meaningful until the labels are mapped; see the per-example outputs.")
  }
  htmltools::tagList(
    if (fake) htmltools::div(class = "testdata", "Developer test mode: outputs are synthetic, not real model responses."),
    htmltools::p(class = "lead small", eval_alignment(ev, pick_id)),
    htmltools::tags$table(class = "table table-sm evaltable", htmltools::tags$thead(htmltools::tags$tr(head_cells)), htmltools::tags$tbody(rows)),
    htmltools::p(class = "fine", sprintf("Primary metric: %s. Run %s UTC on %d examples; temperature 0 for chat models.",
      EVAL_METRIC_LABELS[[ev$primary]], format(ev$run_at, "%Y-%m-%d %H:%M", tz = "UTC"), ev$n)),
    if (length(warn)) htmltools::div(class = "snipnote", warn),
    if (length(ev$errors)) htmltools::tags$details(htmltools::tags$summary(sprintf("%d error message(s)", length(ev$errors))),
      htmltools::tags$ul(lapply(utils::head(ev$errors, 20), htmltools::tags$li)))
  )
}

# ---- lineage network -------------------------------------------------------------

short_id <- function(id, n = 22) {
  s <- sub("^[^/]+/", "", id)
  if (nchar(s) > n) paste0(substr(s, 1, n - 1), "\u2026") else s
}

edge_class <- function(status, wv) {
  if (!is.na(wv) && wv %in% c("related")) return("ln-wok")
  if (!is.na(wv) && wv %in% c("identical")) return("ln-wcopy")
  if (!is.na(wv) && wv %in% c("not related")) return("ln-wbad")
  switch(status, consistent = "ln-ok", note = "ln-note", inconsistent = "ln-bad", "ln-unk")
}

# Owner is dropped for brevity unless two nodes would share a label.
node_labels <- function(ids, n = 22) {
  short <- sub("^[^/]+/", "", ids)
  dup <- short %in% short[duplicated(short)]
  lab <- ifelse(dup, ids, short)
  ifelse(nchar(lab) > n, paste0(substr(lab, 1, n - 1), "\u2026"), lab)
}

lineage_svg <- function(lin) {
  n <- lin$nodes; e <- lin$edges
  labs <- setNames(node_labels(n$id), n$id)
  labs_wide <- setNames(node_labels(n$id, 34), n$id)
  W <- 760; bw <- 165; bh <- 34; gap <- 8
  esc <- function(x) htmltools::htmlEscape(x, attribute = TRUE)
  box <- function(x, y, w, id, cls, label, tip) sprintf(
    '<g class="ln-node %s" data-id="%s" tabindex="0" role="button" onclick="Shiny.setInputValue(\'lineage_node\', this.dataset.id, {priority: \'event\'})"><title>%s</title><rect x="%g" y="%g" width="%g" height="%g" rx="5"/><text x="%g" y="%g" text-anchor="middle" dominant-baseline="central">%s</text></g>',
    cls, esc(id), esc(tip), x, y, w, bh, x + w / 2, y + bh / 2, htmltools::htmlEscape(label))
  tip_for <- function(id) {
    ed <- e[e$child == id, , drop = FALSE]
    nt <- if (nrow(ed)) paste(ed$notes[[1]], collapse = "\n") else ""
    nd <- n[n$id == id, ]
    paste0(id, "\n", fmt_count(nd$downloads), " downloads (30 d), ", fmt_count(nd$likes), " likes",
           if (nzchar(nt)) paste0("\n", nt) else "")
  }
  parts <- character(); y <- 16
  anc <- n[n$role == "ancestor", , drop = FALSE]
  if (nrow(anc)) for (d in sort(unique(anc$depth))) {
    row <- anc[anc$depth == d, , drop = FALSE]
    xs <- round(W / 2 - (nrow(row) * 220 + (nrow(row) - 1) * 16) / 2 + (seq_len(nrow(row)) - 1) * 236)
    for (i in seq_len(nrow(row))) {
      ed <- e[e$parent == row$id[i], , drop = FALSE]
      cls <- if (nrow(ed)) edge_class(ed$status[1], ed$weight_verdict[1]) else "ln-unk"
      parts <- c(parts, box(xs[i], y, 220, row$id[i], paste("ln-anc", cls), labs_wide[[row$id[i]]], tip_for(row$id[i])))
    }
    parts <- c(parts, sprintf('<line class="ln-edge" x1="%g" y1="%g" x2="%g" y2="%g" marker-end="url(#lnarrow)"/>', W / 2, y + bh, W / 2, y + bh + 22))
    y <- y + bh + 26
  }
  focus_up <- e[e$child == lin$focus, , drop = FALSE]
  fcls <- if (nrow(focus_up)) edge_class(focus_up$status[1], focus_up$weight_verdict[1]) else "ln-ok"
  parts <- c(parts, box(W / 2 - 140, y, 280, lin$focus, paste("ln-focus", fcls), labs_wide[[lin$focus]], tip_for(lin$focus)))
  y <- y + bh
  cols <- names(RELATIONS); cx <- c(15, 205, 395, 585)
  bus <- y + 20
  parts <- c(parts, sprintf('<path class="ln-edge" d="M%g %g L%g %g M%g %g L%g %g"/>', W / 2, y, W / 2, bus, cx[1] + bw / 2, bus, cx[4] + bw / 2, bus))
  ymax <- bus
  for (k in seq_along(cols)) {
    kids <- n[n$role == cols[k], , drop = FALSE]
    x <- cx[k]; top <- bus + 16
    parts <- c(parts, sprintf('<line class="ln-edge" x1="%g" y1="%g" x2="%g" y2="%g" marker-end="url(#lnarrow)"/>', x + bw / 2, bus, x + bw / 2, top - 2),
               sprintf('<text class="ln-head" x="%g" y="%g" text-anchor="middle">%s (%d)</text>', x + bw / 2, top + 14, RELATIONS[[k]], nrow(kids)))
    yy <- top + 26
    if (!nrow(kids)) parts <- c(parts, sprintf('<text class="ln-empty" x="%g" y="%g" text-anchor="middle">none found</text>', x + bw / 2, yy + 16))
    for (i in seq_len(nrow(kids))) {
      ed <- e[e$child == kids$id[i], , drop = FALSE]
      cls <- if (nrow(ed)) edge_class(ed$status[1], ed$weight_verdict[1]) else "ln-unk"
      parts <- c(parts, box(x, yy, bw, kids$id[i], cls, labs[[kids$id[i]]], tip_for(kids$id[i])))
      yy <- yy + bh + gap
    }
    ymax <- max(ymax, yy)
  }
  H <- ymax + 8
  htmltools::HTML(paste0(
    sprintf('<svg class="lineage" viewBox="0 0 %g %g" role="img" aria-label="Lineage network of %s">', W, H, esc(lin$focus)),
    '<defs><marker id="lnarrow" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse"><path d="M2 1L8 5L2 9" fill="none" stroke="context-stroke" stroke-width="1.5"/></marker></defs>',
    paste(parts, collapse = ""), "</svg>"))
}

lineage_legend <- function(weights_done) {
  items <- c("ln-ok" = "Consistent", "ln-note" = "Consistent, with notes", "ln-bad" = "Inconsistent metadata", "ln-unk" = "Not checkable from metadata")
  if (weights_done) items <- c(items, "ln-wok" = "Weights: related", "ln-wcopy" = "Weights: identical copy", "ln-wbad" = "Weights: not related")
  htmltools::div(class = "legend", lapply(names(items), function(k)
    htmltools::span(class = "lg", htmltools::span(class = paste("sw ln-sw", k)), items[[k]])))
}

lineage_table <- function(lin) {
  n <- lin$nodes; e <- lin$edges
  ed <- e[match(n$id, e$child), , drop = FALSE]
  data.frame(
    Model = sprintf('<a href="https://huggingface.co/%s" target="_blank" rel="noopener">%s</a>',
                    htmltools::htmlEscape(n$id, attribute = TRUE), htmltools::htmlEscape(n$id)),
    Role = ifelse(n$role == "focus", "selected model", ifelse(n$role == "ancestor", "ancestor", n$role)),
    `Parent link (metadata)` = ifelse(is.na(ed$status), "\u2013", ed$status),
    `Parent link (weights)` = ifelse(is.na(ed$weight_verdict), ifelse(isTRUE(TRUE) & !is.na(ed$weight_eligible) & ed$weight_eligible, "eligible", "\u2013"), ed$weight_verdict),
    `Weight distance` = round(ed$weight_distance, 4),
    `Downloads 30d` = n$downloads, Likes = n$likes, Licence = n$licence, Task = n$task,
    Architecture = vapply(n$fingerprint, fingerprint_label, ""),
    Notes = vapply(seq_len(nrow(n)), function(i) if (is.na(ed$child[i])) "" else paste(ed$notes[[i]], collapse = " | "), ""),
    check.names = FALSE, stringsAsFactors = FALSE)
}

RELATION_TEXT <- c(finetune = "fine-tune", adapter = "adapter", merge = "merge", quantized = "quantized copy")
STATUS_TEXT <- c(consistent = "consistent", note = "consistent, with notes", inconsistent = "inconsistent",
                 unchecked = "not checkable from metadata")

# One line about the recommended model's own upstream link, for the verdict card.
lineage_pick_text <- function(lin, pick_id) {
  if (is.null(lin) || !identical(lin$focus, pick_id)) return(list(text = "", caveat = character()))
  up <- lin$edges[lin$edges$child == pick_id, , drop = FALSE]
  kids <- lin$edges[lin$edges$parent == pick_id, , drop = FALSE]
  if (!nrow(up)) {
    txt <- "No base model is declared: this is a root model on the Hub."
    cav <- character()
  } else {
    txt <- sprintf("Declared %s of %s; metadata check: %s%s.", RELATION_TEXT[[up$relation[1]]] %||% up$relation[1], up$parent[1],
                   STATUS_TEXT[[up$status[1]]],
                   if (!is.na(up$weight_verdict[1])) sprintf("; weights: %s (median distance %.3f)", up$weight_verdict[1], up$weight_distance[1]) else "")
    cav <- if (up$status[1] == "inconsistent" || up$weight_verdict[1] %in% c("not related", "identical"))
      paste0("Lineage: ", paste(up$notes[[1]], collapse = "; ")) else character()
  }
  if (nrow(kids)) txt <- paste0(txt, sprintf(" %d derivatives mapped (%d with inconsistent metadata).", nrow(kids), sum(kids$status == "inconsistent")))
  list(text = txt, caveat = cav)
}
