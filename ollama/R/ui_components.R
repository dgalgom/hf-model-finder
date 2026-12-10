# HTML building blocks. All page-derived strings go through htmltools tags or
# htmlEscape(), never pasted raw into markup.

# Categorical slots 1-5 of the validated reference palette used by HF Model
# Finder (same order as SIGNALS).
SIGNAL_COLOURS <- c(downloads = "#257de0", tasks = "#f47230", context = "#00b894", price = "#f2a600", speed = "#ee7fac")

# "12.4 GB (fits in VRAM)" / "... (62% in VRAM)" for a ranked row.
memory_label <- function(row) {
  if (is.na(row$mem_gb)) return("–")
  est <- if (isTRUE(row$kv_exact)) fmt_gb(row$mem_gb) else sprintf("%s–%s", fmt_gb(row$mem_low_gb), fmt_gb(row$mem_gb))
  fit <- if (is.na(row$vram_share)) "" else if (row$vram_share >= 1) " (fits in VRAM)" else sprintf(" (%s in VRAM)", fmt_pct(row$vram_share))
  paste0(est, fit)
}

params_label <- function(row) {
  if (is.na(row$active_b)) return("–")
  if (isTRUE(row$moe)) sprintf("%s active of %s (MoE, %g of %g experts)", fmt_params_b(row$active_b), fmt_params_b(row$total_b),
                               row$experts_used, row$experts)
  else sprintf("%s (dense)", fmt_params_b(row$total_b))
}

ollama_link <- function(name, text = name) {
  htmltools::tags$a(href = model_url(name), target = "_blank", rel = "noopener", text)
}

confidence_badge <- function(level) {
  cls <- switch(level, High = "conf-high", Moderate = "conf-mod", "conf-low")
  icon <- switch(level, High = "●●●", Moderate = "●●○", "●○○")
  htmltools::span(class = paste("conf", cls), htmltools::span(class = "conf-dots", `aria-hidden` = "true", icon),
                  paste(level, "confidence"))
}

# Shortcut buttons under the verdict, so the analysis tabs are discoverable.
deeper_bar <- function(eval_ok, eval_why) {
  htmltools::div(class = "deeper",
    htmltools::span(class = "deeper-label", "Go deeper:"),
    shiny::actionButton("quick_eval", if (eval_ok) "Evaluate on your data" else sprintf("Evaluate on your data (%s)", eval_why),
                        class = "btn-sm btn-outline-dark", disabled = if (!eval_ok) TRUE),
    shiny::actionButton("quick_ranking", "Full ranking and score breakdown", class = "btn-sm btn-outline-dark"))
}

verdict_card <- function(v, res, eval_text = "") {
  if (is.null(v)) {
    return(htmltools::div(class = "verdict empty",
      htmltools::h2("No recommendation"),
      htmltools::p("No candidate passed the constraints. Relax the licence, memory or context filters, or check the Excluded tab.")))
  }
  p <- v$pick
  facts <- htmltools::tags$dl(class = "facts",
    htmltools::tags$dt("Composite"), htmltools::tags$dd(sprintf("%.2f", p$composite)),
    htmltools::tags$dt("Data coverage"), htmltools::tags$dd(fmt_pct(p$coverage)),
    htmltools::tags$dt("Tag"), htmltools::tags$dd(p$tag %||% "–"),
    if (res$run_on == "local") htmltools::tagList(htmltools::tags$dt("Download"), htmltools::tags$dd(p$tag_size_label %||% "–"),
      htmltools::tags$dt("Memory (est.)"), htmltools::tags$dd(memory_label(p), htmltools::span(class = "fine", sprintf(" at %s context", fmt_context(res$opts$ctx_plan)))),
      htmltools::tags$dt("Parameters"), htmltools::tags$dd(params_label(p)))
    else htmltools::tagList(htmltools::tags$dt("Cloud usage"), htmltools::tags$dd(p$usage %||% "–")),
    htmltools::tags$dt("Context window"), htmltools::tags$dd(p$tag_context_label %||% "–"),
    htmltools::tags$dt("Licence"), htmltools::tags$dd(p$licence_label %||% "–"),
    htmltools::tags$dt("Pulls (all-time)"), htmltools::tags$dd(fmt_count(p$pulls))
  )
  sec <- function(title, txt) if (nzchar(txt)) htmltools::div(class = "vsec", htmltools::h4(title), htmltools::p(txt))
  htmltools::div(class = "verdict",
    htmltools::div(class = "verdict-head",
      htmltools::div(
        htmltools::div(class = "eyebrow", if (res$run_on == "cloud") "Recommended model on Ollama Cloud" else "Recommended model to run on your machine"),
        htmltools::h2(class = "pick", ollama_link(p$name)),
        htmltools::p(class = "fine caps", paste(c(p$capabilities[[1]], if (isTRUE(p$cloud)) "cloud"), collapse = " · ")),
        confidence_badge(v$confidence)),
      facts),
    htmltools::p(class = "lead", v$headline),
    htmltools::div(class = "vgrid",
      sec("Why this model", v$why),
      sec("Versus the runner-up", v$h2h),
      sec("Robustness to the weights", v$robustness),
      sec("Evidence coverage", v$coverage),
      sec(if (res$run_on == "cloud") "If cost matters" else "If memory is limited", v$budget),
      sec("When to choose the runner-up", v$alternative),
      sec("On your own data", eval_text)),
    if (length(v$caveats)) htmltools::div(class = "caveats",
      htmltools::h4("Check before adopting"),
      htmltools::tags$ul(lapply(v$caveats, htmltools::tags$li))),
    htmltools::p(class = "fine", LICENCE_DISCLAIMER, " Rules and thresholds are listed on the Method tab.")
  )
}

breakdown_chart <- function(v, top = 15) {
  r <- v$ranked[!is.na(v$ranked$composite), , drop = FALSE]
  r <- utils::head(r, top)
  if (!nrow(r)) return(htmltools::p("No scored models."))
  keys <- v$applicable
  legend <- htmltools::div(class = "legend",
    lapply(keys, function(k) htmltools::span(class = "lg",
      htmltools::span(class = "sw", style = paste0("background:", SIGNAL_COLOURS[[k]])), SIGNALS[[k]])),
    if (any(v$imputed > 0)) htmltools::span(class = "lg", htmltools::span(class = "sw sw-imp"), "Missing evidence (policy value)"))
  rows <- lapply(seq_len(nrow(r)), function(i) {
    id <- r$name[i]
    cp <- v$contrib[id, ]
    segs <- lapply(keys, function(k) {
      if (cp[[k]] <= 0) return(NULL)
      htmltools::span(class = "seg", style = sprintf("width:%.2f%%;background:%s", 100 * cp[[k]], SIGNAL_COLOURS[[k]]),
        title = sprintf("%s: normalised %.2f x weight %.2f = %.3f", SIGNALS[[k]], v$signals[id, k], v$weights[[k]], cp[[k]]))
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

display_table <- function(v, run_on) {
  r <- v$ranked
  sig <- v$signals[r$name, , drop = FALSE]
  flags <- vapply(seq_len(nrow(r)), function(i) {
    f <- c(if (!r$eligible[i]) "ineligible", if (r$licence_class[i] != "permissive") r$licence_class[i],
           if (!is.na(r$days_since_update[i]) && r$days_since_update[i] > THRESHOLDS$stale_days) "not updated for 18+ months")
    paste(f, collapse = ", ")
  }, "")
  d <- data.frame(
    Rank = r$rank,
    Model = sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>',
                    htmltools::htmlEscape(model_url(r$name), attribute = TRUE), htmltools::htmlEscape(r$name)),
    Score = round(r$composite, 3),
    Coverage = round(r$coverage, 2),
    Pulls = r$pulls,
    `Task match` = round(r$task_match, 2),
    Tag = r$tag,
    `Context` = r$tag_context_label,
    `Context pct` = round(sig[, "context"], 2),
    check.names = FALSE, stringsAsFactors = FALSE)
  if (run_on == "local") {
    d$Download <- r$tag_size_label
    d$`Memory est.` <- vapply(seq_len(nrow(r)), function(i) memory_label(r[i, ]), "")
    d$`Active params` <- fmt_params_b(r$active_b)
    d$`Total params` <- fmt_params_b(r$total_b)
    d$MoE <- ifelse(is.na(r$moe), "–", ifelse(r$moe, sprintf("yes (%g/%g)", r$experts_used, r$experts), "no"))
  } else d$`Cloud usage` <- r$usage
  d$Capabilities <- vapply(r$capabilities, paste, "", collapse = " ")
  d$Licence <- r$licence_label
  d$`Days since update` <- round(r$days_since_update)
  d$Flags <- flags
  d
}

export_table <- function(v, run_on) {
  d <- display_table(v, run_on)
  d$Model <- v$ranked$name
  d$Licence_class <- v$ranked$licence_class
  d$Cloud_API_name <- v$ranked$api_name
  if (run_on == "local") {
    d$Memory_low_GB <- round(v$ranked$mem_low_gb, 2); d$Memory_high_GB <- round(v$ranked$mem_gb, 2)
    d$VRAM_share <- round(v$ranked$vram_share, 3)
    d$Active_params_B <- round(v$ranked$active_b, 3); d$Total_params_B <- round(v$ranked$total_b, 3)
    d$Architecture <- v$ranked$arch
  }
  d
}

model_detail <- function(name, v, res) {
  r <- v$ranked[v$ranked$name == name, ]
  sig <- v$signals[name, ]
  sig_rows <- lapply(v$applicable, function(k) htmltools::tags$tr(
    htmltools::tags$td(SIGNALS[[k]]),
    htmltools::tags$td(class = "num", if (is.na(sig[[k]])) "missing" else sprintf("%.2f", sig[[k]])),
    htmltools::tags$td(class = "num", sprintf("%.2f", v$weights[[k]])),
    htmltools::tags$td(class = "num", sprintf("%.3f", v$contrib[name, k]))))
  tags <- r$tags[[1]]
  htmltools::div(class = "detail",
    htmltools::p(ollama_link(name, "Open on ollama.com"), htmltools::span(class = "fine", " · ", r$description)),
    htmltools::h5("Signals"),
    htmltools::tags$table(class = "table table-sm",
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Signal"), htmltools::tags$th(class = "num", "Normalised"),
        htmltools::tags$th(class = "num", "Weight"), htmltools::tags$th(class = "num", "Contribution"))),
      htmltools::tags$tbody(sig_rows)),
    htmltools::p(class = "fine", sprintf("Composite %.3f = contributions %.3f + missing-evidence value %.3f. Coverage %s.",
      r$composite, sum(v$contrib[name, ]), v$imputed[[name]], fmt_pct(r$coverage))),
    htmltools::h5("Chosen tag"),
    htmltools::p(if (is.na(r$tag)) "None (the tag list could not be read)." else
      sprintf("%s (%s): %s, context window %s, input %s.", r$tag, r$tag_note, if (res$run_on == "cloud") paste0("cloud usage '", r$usage %||% "unknown", "'") else paste("download", r$tag_size_label),
              r$tag_context_label, r$tag_input %||% "–")),
    if (res$run_on == "cloud") htmltools::p(class = "fine", sprintf("Name for direct Ollama Cloud API calls: %s.", r$api_name %||% "not found in https://ollama.com/api/tags")),
    if (res$run_on == "local") htmltools::tagList(
      htmltools::h5("Architecture and memory"),
      if (is.na(r$arch)) htmltools::p("The model file page of this tag could not be read, so its architecture and memory estimate are unknown.")
      else htmltools::tags$ul(
        htmltools::tags$li(sprintf("Architecture %s; parameters %s.", r$arch, params_label(r))),
        htmltools::tags$li(sprintf("Estimated memory at %s context: %s. Download %s plus the context (KV) cache%s; runtime buffers come on top.",
          fmt_context(res$opts$ctx_plan), memory_label(r), r$tag_size_label,
          if (isTRUE(r$kv_exact)) "" else ". The range spans a cache limited to the sliding window or compressed (lower) and a full cache (upper)")))),
    if (is.data.frame(tags) && nrow(tags)) htmltools::tags$details(
      htmltools::tags$summary(sprintf("All %d tags", nrow(tags))),
      htmltools::tags$table(class = "table table-sm",
        htmltools::tags$thead(htmltools::tags$tr(lapply(c("Tag", "Size", "Context", "Input"), htmltools::tags$th))),
        htmltools::tags$tbody(lapply(seq_len(nrow(tags)), function(i) htmltools::tags$tr(
          htmltools::tags$td(tags$tag[i], if (tags$latest[i]) htmltools::span(class = "fine", " (default)")),
          htmltools::tags$td(if (tags$cloud[i]) "cloud" else tags$size_label[i]),
          htmltools::tags$td(tags$context_label[i]), htmltools::tags$td(tags$input[i])))))),
    htmltools::h5("Licence"),
    htmltools::p(sprintf("%s (%s): %s%s", r$licence_label, r$licence_class, r$licence_note,
                         if (!is.na(r$licence_source)) sprintf(". Read from the licence file(s) of %s.", r$licence_source) else ".")),
    htmltools::h5("Caveats"),
    {
      cv <- model_caveats(r, res$run_on)
      if (length(cv)) htmltools::tags$ul(lapply(cv, htmltools::tags$li)) else htmltools::p("None triggered.")
    }
  )
}

method_panel <- function(res) {
  th <- THRESHOLDS
  htmltools::div(class = "method",
    htmltools::h3("Data sources"),
    htmltools::tags$ul(
      htmltools::tags$li("ollama.com/library: every model in Ollama's official library, with its capabilities, size labels, all-time pulls, number of tags and last update. Ollama has no catalog API, so the app reads this public page."),
      htmltools::tags$li("ollama.com/library/{model}/tags: each tag's download size (cloud tags have none), context window and input types."),
      htmltools::tags$li("ollama.com/search?c=cloud: the usage tier (Low, Medium, High or Extra High usage) of each cloud model."),
      htmltools::tags$li("ollama.com/api/tags: the names the Ollama Cloud API serves (used for cloud code and evaluation)."),
      htmltools::tags$li("registry.ollama.ai: the manifest of the chosen tag and its licence files. Cloud tags publish none, so cloud models use the licence of their default downloadable tag, if any."),
      htmltools::tags$li("ollama.com/library/{model}:{tag}/blobs/{digest}: the model file page of a downloadable tag (local searches). It lists the GGUF metadata (architecture, layers, attention heads, experts) and every weight tensor with its shape. Arrays are shown cut short, so per-layer values are partly hidden.")),
    htmltools::h3("Tag choice"),
    htmltools::tags$ul(
      htmltools::tags$li("A model is ranked on one tag. On your machine: with no memory limit, the default tag (the one `ollama run <model>` pulls), or, if it is below the minimum context window, the smallest tag that meets it; with a limit (VRAM + system RAM), the largest standard tag that fits, else the largest quantized tag that fits. Quantized and platform-specific tags (q4_K_M, q8_0, fp16, bf16, mxfp8, nvfp4, qat, mlx...) count as quantized. Tags must also meet the minimum context window."),
      htmltools::tags$li("Estimated memory = download size + context (KV) cache at the context you will run ('auto': Ollama's default, 4K below 24 GiB of VRAM, 32K up to 48 GiB, 256K above; never above the model's own context window or below your minimum). Cache = attention layers x KV heads x (key + value length) x 2 bytes per token, from the model file page. Models with a sliding window or compressed (MLA) attention get a range; the fit uses its upper end. Runtime buffers are not estimated, so leave some headroom. Where a tag lists a size range (several builds), the upper bound is used."),
      htmltools::tags$li("With VRAM given, a dense tag must fit in VRAM alone unless you let dense models use system RAM; a mixture-of-experts tag may use VRAM + RAM, because each token reads only its active experts."),
      htmltools::tags$li("Mixture of experts: the model file page lists an expert count above 1. This is checked per tag, since sizes of one model can differ (gemma4:latest is dense, gemma4:26b is a mixture of experts)."),
      htmltools::tags$li("On Ollama Cloud: the first cloud tag listed that meets the minimum context window.")),
    htmltools::h3("Signals (only what the model pages show)"),
    htmltools::tags$ul(
      htmltools::tags$li("Downloads: percentile rank of all-time pulls among the analysed models (log scale). Ollama shows no 30-day counts, so older models are favoured."),
      htmltools::tags$li("Task match: share of your preferred capabilities (tools, thinking, vision, audio) the model has. Used only when you choose some."),
      htmltools::tags$li("Context window: percentile rank of the chosen tag's context window."),
      htmltools::tags$li("Price: the cloud usage tier, Low 1, Medium 0.67, High 0.33, Extra High 0. Used only for Ollama Cloud searches; downloaded models have no usage price."),
      htmltools::tags$li("Speed (active parameters): percentile rank of fewer parameters used per token, a proxy for generation speed on the same hardware (log scale). Parameters are summed from the tensor shapes; expert tensors are scaled by the experts used per token. Local searches only. It measures no speed: quantization, memory bandwidth and the part in system RAM also matter."),
      htmltools::tags$li("Signals not used in a search get weight 0 and the other weights are re-normalised. No signal measures answer quality: Ollama pages publish no benchmark results.")),
    htmltools::h3("Rules"),
    htmltools::tags$ul(
      htmltools::tags$li("Licences are classified from the title of each licence file (data/licence_patterns.csv); acceptable-use policies are set aside and the most restrictive remaining class applies. Non-commercial licences are always excluded; other classes follow the constraints panel. A model with no licence file is 'needs review'."),
      htmltools::tags$li(sprintf("Eligible for the recommendation: at least %s of the applicable weight backed by data.", fmt_pct(th$min_coverage_eligible))),
      htmltools::tags$li(sprintf("Ties: composite margin below %.2f. Confidence High needs coverage of at least 85%%, first place in at least 3 of 4 alternative weightings (popularity-led, fit-led, equal, efficiency-led) and a margin of %.2f or more; Low if coverage is below the eligibility bar, the pick is first in at most 1 alternative weighting, or it is a tie.", th$tie_margin, th$clear_margin)),
      htmltools::tags$li(sprintf("Caveats: not updated for %d days; downloads above %s; generative models with a context window under %s; High or Extra High cloud usage.", th$stale_days, fmt_gb(th$large_size_gb), fmt_context(th$short_context)))),
    htmltools::h3("Evaluate on your data"),
    htmltools::tags$ul(
      htmltools::tags$li("Chat models: /api/chat at temperature 0; exact match, token F1 and ROUGE-L after normalising case, punctuation and articles. Embedding models: /api/embed; Spearman and Pearson correlation of cosine similarity with your scores."),
      htmltools::tags$li(sprintf("Targets on this server: %s.", paste(c(if (cloud_eval_enabled()) "Ollama Cloud with your own API key",
        if (local_eval_enabled()) sprintf("this deployment's Ollama server (%s)", local_ollama_url())), collapse = " and ") %||% "none"))),
    htmltools::h3("This run"),
    htmltools::p(sprintf("Mode: %s. Retrieved %s UTC. %d HTTP requests, %d answered from the shared cache (cache lifetime %g h). %.1f s.",
      res$meta$mode, format(res$meta$retrieved_at, "%Y-%m-%d %H:%M", tz = "UTC"),
      res$meta$requests, res$meta$cache_hits, cache_ttl_hours(), res$meta$seconds)),
    if (length(res$meta$errors)) htmltools::div(
      htmltools::p(sprintf("%d requests failed; the affected values are treated as missing:", length(res$meta$errors))),
      htmltools::tags$ul(lapply(utils::head(res$meta$errors, 20), htmltools::tags$li)))
  )
}

snippet_panel <- function(run_on) {
  langs <- if (run_on == "local") c(SNIPPET_LANGS, SERVER_LANG) else SNIPPET_LANGS
  htmltools::div(class = "card usepanel",
    htmltools::div(class = "card-body",
      htmltools::h3(class = "usehead", "Use this model in your pipeline"),
      htmltools::div(class = "usebar",
        shiny::selectInput("snip_model", "Model", width = "260px",
          choices = c("Recommended model" = "pick", "Runner-up" = "runner",
                      setNames("budget", if (run_on == "cloud") "Best option on a lower usage tier" else "Best option up to 8 GB"))),
        shiny::radioButtons("snip_lang", "Language", inline = TRUE, choices = langs),
        if (run_on == "cloud") shiny::radioButtons("snip_mode", "Run through", inline = TRUE, choices = SNIPPET_MODES)),
      # No ids: Shiny does not bind these fields, so their values stay in the browser.
      if (run_on == "local") shiny::conditionalPanel("input.snip_lang == 'ssh'", htmltools::div(class = "usebar sshbar",
        htmltools::tags$label("Server (user@host)", htmltools::tags$input(type = "text", class = "form-control omf-ssh-host",
          placeholder = SSH_PLACEHOLDERS[["host"]], autocomplete = "off", spellcheck = "false")),
        htmltools::tags$label("Model it runs now", htmltools::tags$input(type = "text", class = "form-control omf-ssh-current",
          placeholder = "e.g. gemma4:26b (see ollama ps)", autocomplete = "off", spellcheck = "false")))),
      shiny::uiOutput("snippet")))
}

snippet_view <- function(code, note, filename, ssh = FALSE) {
  htmltools::tagList(
    if (length(note) && nzchar(note)) htmltools::p(class = "fine snipnote", note),
    htmltools::div(class = "codewrap",
      htmltools::div(class = "codebar",
        htmltools::span(class = "fine", filename),
        htmltools::span(
          shiny::downloadButton("dl_snippet", "Download", class = "btn-sm btn-outline-secondary"),
          htmltools::tags$button(id = "copy-snippet", type = "button", class = "btn btn-sm btn-primary",
                                 onclick = "omfCopy()", "Copy code"))),
      # Built as one string: htmltools would add indentation inside <pre>.
      htmltools::HTML(paste0('<pre id="snippet-code"><code', if (isTRUE(ssh)) ' data-ssh="1"', '>', htmltools::htmlEscape(code), "</code></pre>"))))
}

eval_results_view <- function(ev, alignment, fake = FALSE) {
  s <- ev$summary
  metric_cols <- intersect(names(EVAL_METRIC_LABELS), names(s))
  disp <- data.frame(Model = s$model, Answered = sprintf("%d / %d", s$answered, s$n), check.names = FALSE)
  for (m in metric_cols) disp[[EVAL_METRIC_LABELS[[m]]]] <- round(s[[m]], 3)
  disp[["Seconds per call"]] <- round(s$seconds, 2)
  head_cells <- lapply(names(disp), function(n) htmltools::tags$th(class = if (n != "Model") "num", n))
  rows <- lapply(seq_len(nrow(disp)), function(i) htmltools::tags$tr(class = if (i == 1) "best",
    lapply(names(disp), function(n) htmltools::tags$td(class = if (n != "Model") "num", as.character(disp[[n]][i])))))
  htmltools::tagList(
    if (fake) htmltools::div(class = "testdata", "Developer test mode: outputs are synthetic, not real model responses."),
    htmltools::p(class = "lead small", alignment),
    htmltools::tags$table(class = "table table-sm evaltable", htmltools::tags$thead(htmltools::tags$tr(head_cells)), htmltools::tags$tbody(rows)),
    htmltools::p(class = "fine", sprintf("Primary metric: %s. Run %s UTC on %d examples, on %s; temperature 0 for chat models.",
      EVAL_METRIC_LABELS[[ev$primary]], format(ev$run_at, "%Y-%m-%d %H:%M", tz = "UTC"), ev$n,
      if (ev$target == "cloud") "Ollama Cloud" else "this deployment's Ollama server")),
    if (length(ev$errors)) htmltools::tags$details(htmltools::tags$summary(sprintf("%d error message(s)", length(ev$errors))),
      htmltools::tags$ul(lapply(utils::head(ev$errors, 20), htmltools::tags$li)))
  )
}
