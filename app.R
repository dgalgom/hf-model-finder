# HF Model Finder - rank public Hugging Face models for a task and recommend one.
# Run locally:  shiny::runApp()            (live Hugging Face data)
# Demo offline: HFMF_DEMO=1 R -e 'shiny::runApp()'
# See docs/DEPLOYMENT.md for configuration and deployment.

library(shiny)
library(bslib)

APP_DIR <- normalizePath(getwd())
options(hfmf.app_dir = APP_DIR)
# Files in R/ are sourced automatically by Shiny (>= 1.5); sourcing them here
# as well makes app.R runnable via source() for debugging.
if (!exists("run_pipeline")) for (f in list.files(file.path(APP_DIR, "R"), full.names = TRUE)) source(f)

DEMO_MODE <- identical(Sys.getenv("HFMF_DEMO"), "1")
VISITOR_TOKEN <- visitor_token_enabled()  # visitors may connect their own HF token, see R/visitor_token.R
EVAL_MODE <- eval_mode()           # off (default) | byo | server, see R/eval_access.R
EVAL_RUNS <- eval_run_log()        # server-wide count of server-billed evaluation runs
WORKERS <- as.integer(Sys.getenv("HFMF_WORKERS", "2"))
CACHE_DIR <- Sys.getenv("HFMF_CACHE_DIR", file.path(tempdir(), "hfmf-cache"))
TASKS <- load_tasks(APP_DIR)
LICENCES <- load_licences(APP_DIR)

# Searches run in background R processes so one user's search never freezes
# the app for other users of the same R process.
ASYNC <- WORKERS > 0 && requireNamespace("future", quietly = TRUE) && requireNamespace("promises", quietly = TRUE)
# promises < 1.3.3 creates futures in a way that newer {future} releases reject
# ("future::multisession() must never be called directly"), see promises NEWS 1.3.3.
if (ASYNC && utils::packageVersion("promises") < "1.3.3") {
  warning("promises ", utils::packageVersion("promises"), " is too old for background searches; ",
          "running synchronously. Fix: install.packages(c(\"promises\", \"future\")) and restart R.",
          call. = FALSE)
  ASYNC <- FALSE
}
if (ASYNC) future::plan(future::multisession, workers = WORKERS)

# One entry point for every background job (search, lineage, weights, evaluation).
bg_job <- function(what, args, app_dir, cache_dir, demo) {
  options(hfmf.app_dir = app_dir)
  env <- new.env()
  for (f in list.files(file.path(app_dir, "R"), full.names = TRUE)) sys.source(f, envir = env)
  # Call the sourced functions explicitly through `env` (not with(env, ...)),
  # so arguments such as `app_dir` cannot be shadowed by same-named helpers.
  if (what == "whoami") {
    return(env$check_hf_token(args$candidate, get = if (env$fake_token_enabled()) env$fake_whoami else env$whoami_request))
  }
  # args$hf_token: the visitor's token, or NULL for the server's mode and token.
  tok <- args$hf_token
  spec <- env$job_client_spec(demo, tok)
  client <- env$make_client(spec$mode, cache = if (spec$shared_cache) env$make_cache(cache_dir), hf_token = tok)
  switch(what,
    search  = env$run_pipeline(args$task, args$opts, client, env$load_tasks(app_dir), env$load_licences(app_dir)),
    lineage = env$fetch_lineage(client, args$id, args$per_relation),
    weights = env$verify_lineage_weights(args$lin, client,
                fetch = if (env$fake_weights_enabled()) env$fake_range_fetcher()
                        else function(url, from, to) env$http_range_fetcher(url, from, to, hf_token = tok),
                rows = args$rows),
    eval    = env$run_evaluation(args$models, args$task, args$data, args$opts,
                post_many = if (env$fake_eval_enabled()) env$fake_post_many(args$data)
                            else function(specs) env$live_post_many(specs, token = args$token)),
    stop("unknown job ", what))
}
# Detach from the app environment so the background worker receives only the
# function body and its arguments, not the whole app state.
environment(bg_job) <- globalenv()

theme <- bs_theme(
  version = 5, bg = "#ffffff", fg = "#151515", primary = "#c8371e", secondary = "#5c5852",
  # Self-hosted (www/fonts), so visitors' browsers never contact Google Fonts.
  base_font = font_collection("Schibsted Grotesk", "system-ui", "-apple-system", "Segoe UI", "Helvetica Neue", "Arial", "sans-serif"),
  heading_font = font_collection("Schibsted Grotesk", "system-ui", "-apple-system", "Segoe UI", "Helvetica Neue", "Arial", "sans-serif"),
  "border-radius" = "6px"
)

weight_slider <- function(key) {
  sliderInput(paste0("w_", key), SIGNALS[[key]], min = 0, max = 50, step = 5,
              value = 100 * DEFAULT_WEIGHTS[[key]], post = "%", ticks = FALSE)
}

ui <- page_sidebar(
  title = div(class = "brand", span(class = "brand-mark", "HF"), "Model Finder"),
  theme = theme,
  window_title = "HF Model Finder",
  # The main area holds a long, scrolling report. A fillable (fixed-height) main area
  # lets bslib >= 0.7 shrink the tabbed card to ~0 px, hiding every tab.
  fillable = FALSE,
  tags$head(
    tags$link(rel = "stylesheet", href = "fonts/schibsted-grotesk.css"),
    tags$link(rel = "stylesheet", href = "app.css"),
    tags$script(HTML("function hfmfCopy(){var el=document.getElementById('snippet-code');if(!el)return;var t=el.innerText;var b=document.getElementById('copy-snippet');function done(){b.textContent='Copied';setTimeout(function(){b.textContent='Copy code';},1500);}function fallback(){var ta=document.createElement('textarea');ta.value=t;ta.setAttribute('readonly','');ta.style.position='fixed';ta.style.opacity='0';document.body.appendChild(ta);ta.select();try{document.execCommand('copy');done();}catch(e){b.textContent='Select the code and copy it';}document.body.removeChild(ta);}if(navigator.clipboard&&window.isSecureContext){navigator.clipboard.writeText(t).then(done,fallback);}else{fallback();}}")),
    tags$script(HTML("Shiny.addCustomMessageHandler('scrollTo', function(id){var e=document.getElementById(id);if(e)e.scrollIntoView({behavior:'smooth',block:'start'});});")),
    tags$script(HTML("Shiny.addCustomMessageHandler('busy', function(m){var b=document.getElementById(m.id);if(!b)return;if(!b.dataset.label)b.dataset.label=b.textContent;b.disabled=m.on;b.textContent=m.on?m.text:b.dataset.label;});"))
  ),
  sidebar = sidebar(
    width = 330,
    selectizeInput("task", "Task", choices = task_choices(TASKS), selected = "text-generation"),
    textInput("keyword", "Keyword in model name (optional)", placeholder = "e.g. bio, finance, code"),
    actionButton("go", "Find the best model", class = "btn-primary w-100"),
    uiOutput("stale_note"),
    if (VISITOR_TOKEN) div(class = "token-box", uiOutput("token_box"), uiOutput("token_msg")),
    accordion(
      open = FALSE,
      accordion_panel(
        "Constraints", icon = NULL,
        checkboxGroupInput("licences", "Licences accepted for commercial use",
                           choices = setNames(names(LICENCE_CLASS_LABELS), LICENCE_CLASS_LABELS),
                           selected = DEFAULT_OPTIONS$licence_classes),
        helpText("Non-commercial and research-only licences are always excluded.", LICENCE_DISCLAIMER),
        radioButtons("language_mode", "English requirement", choices = LANGUAGE_MODES,
                     selected = DEFAULT_OPTIONS$language_mode),
        numericInput("max_params", "Max parameters (billions, blank = any)", value = NULL, min = 0.01, step = 1),
        checkboxGroupInput("relations", "Exclude derivative repos",
                           choices = c("Quantized copies" = "quantized", "Adapters (LoRA etc.)" = "adapter",
                                       "Merges" = "merge", "Fine-tunes" = "finetune"),
                           selected = DEFAULT_OPTIONS$exclude_relations),
        checkboxInput("exclude_gated", "Exclude gated repos (terms must be accepted)", FALSE),
        numericInput("min_downloads", "Min downloads in last 30 days", value = DEFAULT_OPTIONS$min_downloads, min = 0, step = 100),
        sliderInput("enrich_n", "Models to analyse in depth", min = 10, max = 50, step = 5,
                    value = DEFAULT_OPTIONS$enrich_n, ticks = FALSE)
      ),
      accordion_panel(
        "Signal weights",
        helpText("Weights are re-scaled to sum to 100%. Changes re-score instantly, without new requests."),
        lapply(names(SIGNALS), weight_slider),
        radioButtons("missing", "Missing evidence", choices = MISSING_LABELS, selected = "conservative"),
        actionLink("reset_w", "Reset weights")
      )
    ),
    uiOutput("mode_note"),
    actionLink("privacy", "Privacy & terms", class = "privacy-link")
  ),
  uiOutput("demo_banner"),
  uiOutput("main")
)

server <- function(input, output, session) {
  result <- reactiveVal(NULL)
  failure <- reactiveVal(NULL)
  busy <- reactiveVal(FALSE)

  # ---- visitor's own Hugging Face token (HFMF_VISITOR_TOKEN=1) ---------------
  # Held only in this session's memory: never rendered, logged or cached.
  hub_token <- reactiveVal(NULL)
  hub_user <- reactiveVal(NULL)     # list(name, role) from the token check
  token_msg <- reactiveVal(NULL)
  token_checks <- 0L
  # This session sees the offline demo unless the visitor connected a token.
  session_demo <- reactive(DEMO_MODE && is.null(hub_token()))

  output$demo_banner <- renderUI({
    if (!session_demo()) return(NULL)
    div(class = "demo-banner",
      "Demo data: real Hub values captured on 8 Dec 2026 for 21 text-generation models; benchmark ranks come from the OpenEvals leaderboard snapshot (March 2026); trending is an ordinal stand-in. See demo/PROVENANCE.md.",
      if (VISITOR_TOKEN) tagList(br(), strong("Want live results for any task? "), "Connect your Hugging Face token in the sidebar."))
  })

  output$mode_note <- renderUI(div(class = "mode-note",
    if (session_demo()) "Demo mode: offline snapshot (Text Generation only)."
    else if (!is.null(hub_user())) "Live data from huggingface.co, with your token."
    else "Live data from huggingface.co"))

  output$token_box <- renderUI({
    u <- hub_user()
    if (is.null(u)) {
      return(tagList(
        passwordInput("hf_token", "Your Hugging Face token (optional)", placeholder = "hf_..."),
        actionButton("hf_connect", if (DEMO_MODE) "Use live data with my token" else "Use my token", class = "btn-outline-primary btn-sm w-100"),
        p(class = "fine", "A read-only or fine-grained token from ", tags$a(href = "https://huggingface.co/settings/tokens", target = "_blank", rel = "noopener", .noWS = "after", "huggingface.co/settings/tokens"),
          ". It stays in this session's memory only and is never stored, cached or logged. See Privacy & terms.")))
    }
    tagList(
      p(class = "mb-1", "Connected to Hugging Face as ", strong(u$name), "."),
      if (fake_token_enabled()) div(class = "testdata", "Developer test mode: the token was not checked with Hugging Face."),
      if (!is.null(token_role_note(u$role))) p(class = "fine", token_role_note(u$role)),
      actionLink("hf_disconnect", "Disconnect and forget my token"))
  })
  output$token_msg <- renderUI({ m <- token_msg(); if (!is.null(m)) p(class = "errtext", m) })

  # Results from one data source must not be mixed with another's.
  reset_results <- function() {
    result(NULL); failure(NULL); lineage(NULL); lineage_msg(NULL); eval_result(NULL); eval_msg(NULL)
  }

  observeEvent(input$hf_connect, {
    if (!VISITOR_TOKEN || !is.null(hub_token())) return()
    cand <- trimws(input$hf_token %||% "")
    updateTextInput(session, "hf_token", value = "")  # do not leave the token in the page
    if (busy()) { token_msg("Wait for the current search to finish."); return() }
    if (!looks_like_hf_token(cand)) { token_msg(check_hf_token(cand)$message); return() }
    if (token_checks >= VISITOR_TOKEN_MAX_CHECKS) {
      token_msg("Too many token checks in this session. Reload the page to try again."); return()
    }
    token_checks <<- token_checks + 1L
    token_msg(NULL)
    run_bg("whoami", list(candidate = cand), "hf_connect", "Checking the token\u2026",
           on_ok = function(r) {
             if (!isTRUE(r$ok)) { token_msg(r$message); return() }
             hub_token(cand); hub_user(list(name = r$name, role = r$role)); reset_results()
           },
           on_err = function(m) token_msg("Could not check the token. Try again in a moment."))
  })

  observeEvent(input$hf_disconnect, {
    if (busy()) { token_msg("Wait for the current search to finish."); return() }
    hub_token(NULL); hub_user(NULL); token_msg(NULL); reset_results()
  })

  current_opts <- reactive({
    list(
      licence_classes = input$licences %||% character(),
      language_mode = input$language_mode,
      max_params_b = if (is.null(input$max_params) || is.na(input$max_params)) NA_real_ else input$max_params,
      exclude_gated = isTRUE(input$exclude_gated),
      exclude_relations = input$relations %||% character(),
      min_downloads = input$min_downloads %||% 0,
      enrich_n = as.integer(input$enrich_n),
      keyword = trimws(input$keyword %||% "")
    )
  })

  # Run a background job; keeps every session responsive while it runs.
  run_bg <- function(what, args, button, label, on_ok, on_err) {
    if (what != "whoami") args$hf_token <- isolate(hub_token())  # NULL: server's mode and token
    session$sendCustomMessage("busy", list(id = button, on = TRUE, text = label))
    done <- function() session$sendCustomMessage("busy", list(id = button, on = FALSE))
    if (ASYNC) {
      p <- promises::future_promise(
        bg_job(what, args, APP_DIR, CACHE_DIR, DEMO_MODE),
        globals = list(bg_job = bg_job, what = what, args = args, APP_DIR = APP_DIR,
                       CACHE_DIR = CACHE_DIR, DEMO_MODE = DEMO_MODE),
        packages = c("httr2", "jsonlite", "cachem", "curl", "rlang"), seed = NULL)
      p <- promises::then(p, onFulfilled = on_ok, onRejected = function(e) on_err(conditionMessage(e)))
      promises::finally(p, done)
      NULL  # do not return the promise
    } else {
      tryCatch(on_ok(bg_job(what, args, APP_DIR, CACHE_DIR, DEMO_MODE)),
               error = function(e) on_err(conditionMessage(e)), finally = done())
    }
  }

  observeEvent(input$go, {
    if (busy()) return()
    busy(TRUE); failure(NULL)
    run_bg("search", list(task = input$task, opts = current_opts()), "go", "Searching the Hub\u2026",
           on_ok = function(r) { result(r); busy(FALSE) },
           on_err = function(m) { failure(m); busy(FALSE) })
  })

  observeEvent(input$reset_w, {
    for (k in names(SIGNALS)) updateSliderInput(session, paste0("w_", k), value = 100 * DEFAULT_WEIGHTS[[k]])
    updateRadioButtons(session, "missing", selected = "conservative")
  })

  weights <- debounce(reactive({
    vapply(names(SIGNALS), function(k) as.numeric(input[[paste0("w_", k)]] %||% 0), numeric(1))
  }), 250)

  verdict <- reactive({
    req(result())
    build_verdict(result(), weights(), input$missing %||% "conservative")
  })

  output$stale_note <- renderUI({
    r <- result()
    if (is.null(r)) return(NULL)
    same <- identical(r$task, input$task) && identical(r$opts[names(current_opts())], current_opts())
    if (!same) div(class = "stale", "Task or constraints changed: press the button to update the results.")
  })

  output$main <- renderUI({
    if (!is.null(failure())) {
      return(div(class = "alert alert-danger", strong("The search failed. "), failure(),
                 p(class = "mb-0", if (VISITOR_TOKEN && is.null(hub_token())) "If this is a rate limit, wait a few minutes or connect your own Hugging Face token in the sidebar."
                                   else "If this is a rate limit, wait a few minutes and try again.")))
    }
    if (is.null(result())) {
      return(div(class = "empty",
        h1("Which public model should you use?"),
        p("Choose a task and press the button. The app pulls candidates from the Hugging Face Hub, filters them for commercial-use licences and English, scores them on seven signals (downloads, likes, trending, benchmark leaderboards, GitHub stars, maintenance and documentation) and explains its recommendation."),
        p(class = "fine", if (!is.null(hub_token())) "Expect 10 to 40 seconds per search: searches made with your token are not cached on the server."
                          else "Expect 10 to 40 seconds for a first search of a task; repeated searches use a shared cache.")))
    }
    r <- result()
    tagList(
      uiOutput("verdict_ui"),
      snippet_panel(),
      layout_column_wrap(width = 1/4, class = "kpis", fill = FALSE,
        value_box("Candidates retrieved", r$pool_size),
        value_box("Passed constraints", r$kept_size),
        value_box("Analysed in depth", nrow(r$models)),
        value_box("With benchmark ranks", sum(!is.na(r$models$bench_score)))),
      navset_card_tab(
        id = "tabs", full_screen = TRUE,
        nav_panel("Ranking",
          div(class = "tablebar", downloadButton("dl", "Download CSV", class = "btn-sm btn-outline-secondary"),
              span(class = "fine", "Click a row for the full scoring detail.")),
          DT::DTOutput("table")),
        nav_panel("Score breakdown", uiOutput("breakdown")),
        nav_panel("Evaluate on your data", uiOutput("eval_setup"), uiOutput("eval_results")),
        nav_panel("Lineage", uiOutput("lineage_setup"), uiOutput("lineage_view")),
        nav_panel("Excluded", p(class = "fine", "Every retrieved model that is not in the ranking, with the first rule it failed."),
                  DT::DTOutput("excluded")),
        nav_panel("Method & sources", uiOutput("method"))
      ),
      div(class = "runline", sprintf("%s \u00B7 retrieved %s UTC \u00B7 %d requests (%d cached)%s",
        TASKS$label[match(r$task, TASKS$id)], format(r$meta$retrieved_at, "%Y-%m-%d %H:%M", tz = "UTC"),
        r$meta$requests, r$meta$cache_hits,
        if (length(r$meta$errors)) sprintf(" \u00B7 %d failed requests (see Method)", length(r$meta$errors)) else ""))
    )
  })

  output$verdict_ui <- renderUI({
    v <- verdict(); r <- result()
    ev <- eval_result()
    et <- if (!is.null(v) && !is.null(ev) && identical(ev$task, r$task)) eval_alignment(ev, v$pick$id) else ""
    tagList(
      verdict_card(v, r, eval_text = et, lineage = lineage_pick_text(lineage(), if (!is.null(v)) v$pick$id else NA)),
      if (!is.null(v)) deeper_bar(v$pick$id, eval_supported(r$task) && (EVAL_MODE != "off" || fake_eval_enabled()),
                                  if (!eval_supported(r$task)) "not available for this task" else "turned off on this server"))
  })

  # "Go deeper" shortcuts: open the right tab (and start lineage mapping for the pick).
  go_tab <- function(tab) {
    nav_select("tabs", tab, session = session)
    session$sendCustomMessage("scrollTo", "tabs")
  }
  observeEvent(input$quick_lineage, {
    v <- verdict(); req(v)
    go_tab("Lineage")
    updateSelectizeInput(session, "lin_model", choices = unique(c(v$pick$id, ranked_ids())), selected = v$pick$id)
    lin <- lineage()
    if (is.null(lin) || !identical(lin$focus, v$pick$id)) {
      lineage_msg(NULL)
      run_bg("lineage", list(id = v$pick$id, per_relation = input$lin_n %||% LINEAGE$per_relation_default), "lin_go", "Mapping\u2026",
             on_ok = function(l) lineage(l), on_err = function(m) lineage_msg(m))
    }
  })
  observeEvent(input$quick_eval, go_tab("Evaluate on your data"))
  observeEvent(input$quick_ranking, go_tab("Ranking"))

  # Analysed models that the shared selectors offer (ranked order).
  ranked_ids <- reactive({ v <- verdict(); req(v); v$ranked$id })

  # ---- own-data evaluation ---------------------------------------------------
  eval_result <- reactiveVal(NULL)
  eval_msg <- reactiveVal(NULL)
  observeEvent(result(), { eval_result(NULL); eval_msg(NULL) })

  eval_data <- reactive({
    f <- input$eval_file; r <- result()
    req(f, r, eval_supported(r$task))
    read_eval_csv(f$datapath, r$task, max_rows = input$eval_rows %||% EVAL$max_rows_default)
  })

  output$eval_setup <- renderUI({
    r <- result(); v <- verdict(); req(r, v)
    if (!eval_supported(r$task)) {
      return(div(class = "panelnote", p(strong("Own-data evaluation is not available for this task yet. "),
        "It currently supports text generation, image-text-to-text (text prompts), text and zero-shot classification, summarization, translation, and embeddings/sentence similarity.")))
    }
    if (EVAL_MODE == "off" && !fake_eval_enabled()) {
      return(div(class = "panelnote", p(strong("Own-data evaluation is turned off on this server. "),
        "It sends your examples to Hugging Face Inference Providers, which bill a Hugging Face account, so public deployments leave it off. ",
        "To use it, run the app yourself with ", code("HFMF_EVAL_MODE=byo"), " and your own token (see docs/DEPLOYMENT.md in the project repository).")))
    }
    spec <- EVAL_TASKS[[r$task]]
    routes <- lapply(seq_len(nrow(v$ranked)), function(i) eval_route(v$ranked[i, ], r$task))
    ok <- vapply(routes, function(x) isTRUE(x$ok), logical(1))
    ids <- v$ranked$id
    elig <- ids[ok & v$ranked$eligible]
    default <- utils::head(c(elig, setdiff(ids[ok], elig)), 3)
    choices <- setNames(ids[ok], sprintf("#%d %s", v$ranked$rank[ok], ids[ok]))
    unavailable <- if (any(!ok)) sprintf("%d analysed model(s) cannot be called through Inference Providers for this task (for example %s: %s).",
                                          sum(!ok), ids[!ok][1], routes[!ok][[1]]$reason) else ""
    live_ok <- !session_demo() || fake_eval_enabled()
    tagList(
      if (fake_eval_enabled()) div(class = "testdata", "Developer test mode: evaluation outputs are synthetic."),
      layout_columns(col_widths = c(5, 7),
        div(
          h4(class = "usehead", "1. Your examples"),
          p(class = "fine", sprintf("CSV with columns %s.%s", paste(spec$cols, collapse = ", "),
            switch(spec$metric, label = " Labels must use the same names as the model's labels.",
                   text = " Answers are compared after lower-casing and removing punctuation and articles.",
                   similarity = " 'score' is your gold similarity (any numeric scale)."))),
          downloadButton("eval_template", "Download template", class = "btn-sm btn-outline-secondary"),
          fileInput("eval_file", NULL, accept = c(".csv", "text/csv"), buttonLabel = "Upload CSV", placeholder = "No file"),
          p(class = "fine", UPLOAD_NOTICE),
          sliderInput("eval_rows", "Rows to use", min = 10, max = EVAL$max_rows_limit, value = EVAL$max_rows_default, step = 10, ticks = FALSE),
          if (spec$route == "chat") tagList(
            checkboxInput("eval_answer_only", "Ask for the final answer only", TRUE),
            numericInput("eval_tokens", "Max new tokens", value = EVAL$max_new_tokens, min = 8, max = 2048, step = 8)),
          uiOutput("eval_data_check")),
        div(
          h4(class = "usehead", "2. Models to compare"),
          if (!length(choices)) p(class = "snipnote", "None of the analysed models is served by Inference Providers for this task.")
          else checkboxGroupInput("eval_models", NULL, choices = choices, selected = default),
          p(class = "fine", unavailable),
          h4(class = "usehead", "3. Run"),
          eval_run_controls(EVAL_MODE, connected_as = hub_user()$name),
          if (!live_ok) p(class = "snipnote", if (VISITOR_TOKEN) "The offline demo cannot call real models. Connect your Hugging Face token in the sidebar to evaluate."
                                              else "The offline demo cannot call real models. Run the app with live data to evaluate.")
          else actionButton("eval_go", "Run evaluation", class = "btn-primary"),
          uiOutput("eval_cost")))
    )
  })

  output$eval_template <- downloadHandler(
    filename = function() paste0("evaluation-template_", result()$task, ".csv"),
    content = function(file) utils::write.csv(eval_template(result()$task), file, row.names = FALSE))

  output$eval_data_check <- renderUI({
    d <- eval_data()
    if (length(d$errors)) return(p(class = "errtext", d$errors))
    tagList(p(class = "fine okline", sprintf("%d rows ready.", nrow(d$data))),
            if (length(d$warnings)) p(class = "fine", paste(d$warnings, collapse = " ")))
  })

  output$eval_cost <- renderUI({
    d <- tryCatch(eval_data(), error = function(e) NULL)
    n <- if (!is.null(d$data)) nrow(d$data) else 0
    m <- length(input$eval_models)
    if (!n || !m) return(NULL)
    calls <- if (EVAL_TASKS[[result()$task]]$route == "embed") m * ceiling(2 * n / EVAL$embed_batch) else n * m
    p(class = "fine", sprintf("This run makes about %d API calls (%d rows x %d models).", calls, n, m))
  })

  observeEvent(input$privacy, showModal(modalDialog(title = "Privacy & terms", size = "l", easyClose = TRUE,
    footer = modalButton("Close"), privacy_notice(EVAL_MODE, visitor_token = VISITOR_TOKEN))))

  eval_session_runs <- 0L  # server-mode runs started in this browser session
  observeEvent(input$eval_go, {
    d <- eval_data()
    if (length(d$errors)) { eval_msg(d$errors); return() }
    if (!isTRUE(input$eval_consent)) { eval_msg("Tick the confirmation box first."); return() }
    models <- utils::head(input$eval_models, EVAL$max_models)
    if (!length(models)) { eval_msg("Select at least one model."); return() }
    acc <- eval_access(EVAL_MODE, user_token = hub_token() %||% input$eval_token %||% "", session_runs = eval_session_runs,
                       recent_runs = EVAL_RUNS$recent(), fake = fake_eval_enabled())
    if (!acc$ok) { eval_msg(acc$message); return() }
    if (EVAL_MODE == "server" && !fake_eval_enabled()) {
      eval_session_runs <<- eval_session_runs + 1L
      EVAL_RUNS$add()
    }
    eval_msg(NULL)
    opts <- list(answer_only = isTRUE(input$eval_answer_only), max_new_tokens = input$eval_tokens %||% EVAL$max_new_tokens)
    run_bg("eval", list(models = models, task = result()$task, data = d$data, opts = opts, token = acc$token), "eval_go", "Evaluating\u2026",
           on_ok = function(ev) eval_result(ev), on_err = function(m) eval_msg(paste("Evaluation failed:", m)))
  })

  output$eval_results <- renderUI({
    msg <- eval_msg(); ev <- eval_result(); v <- verdict()
    tagList(
      if (!is.null(msg)) div(class = "alert alert-warning", msg),
      if (!is.null(ev) && !is.null(v)) div(class = "evalout",
        h4(class = "usehead", "Results"),
        eval_results_view(ev, v$pick$id, fake = fake_eval_enabled()),
        div(class = "tablebar", downloadButton("eval_dl", "Download per-example outputs", class = "btn-sm btn-outline-secondary")),
        DT::DTOutput("eval_examples"))
    )
  })

  output$eval_examples <- DT::renderDT({
    ev <- eval_result(); req(ev)
    DT::datatable(ev$examples, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })

  output$eval_dl <- downloadHandler(
    filename = function() sprintf("evaluation_%s_%s.csv", eval_result()$task, format(Sys.Date())),
    content = function(file) utils::write.csv(eval_result()$examples, file, row.names = FALSE))

  # ---- lineage network -------------------------------------------------------
  lineage <- reactiveVal(NULL)
  lineage_msg <- reactiveVal(NULL)

  output$lineage_setup <- renderUI({
    ids <- ranked_ids()
    current <- isolate(input$lin_model) %||% ids[1]
    tagList(
      div(class = "usebar",
        selectizeInput("lin_model", "Model", choices = ids, selected = if (current %in% ids) current else ids[1],
                       width = "340px", options = list(create = TRUE, placeholder = "owner/name")),
        sliderInput("lin_n", "Derivatives per relation", min = 3, max = 15, value = LINEAGE$per_relation_default, step = 1, ticks = FALSE, width = "220px"),
        div(class = "form-group", actionButton("lin_go", "Map lineage", class = "btn-primary"))),
      p(class = "fine", "Level 1: declared base models and derivatives from Hub metadata. Level 2: consistency checks from config.json and adapter_config.json. Click a node for details. Any repo id can be typed in the Model box."),
      if (session_demo()) p(class = "fine", "Demo data has the full family only for Qwen/Qwen3-8B (real Hub data, 8 Dec 2026)."))
  })

  observeEvent(input$lin_go, {
    id <- trimws(input$lin_model %||% "")
    if (!grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+$", id)) { lineage_msg("Enter a model id as owner/name."); return() }
    lineage_msg(NULL)
    run_bg("lineage", list(id = id, per_relation = input$lin_n), "lin_go", "Mapping\u2026",
           on_ok = function(l) lineage(l), on_err = function(m) lineage_msg(m))
  })

  output$lineage_view <- renderUI({
    msg <- lineage_msg(); lin <- lineage()
    if (!is.null(msg)) return(div(class = "alert alert-warning", msg))
    if (is.null(lin)) return(NULL)
    sm <- lineage_summary(lin)
    done <- !is.null(lin$weights_checked_at)
    elig <- lin$edges[lin$edges$weight_eligible, , drop = FALSE]
    hid <- lin$nodes$fingerprint[[which(lin$nodes$id == lin$focus)]]$dims[["hidden"]] %||% 4096
    if (is.na(hid)) hid <- 4096
    est <- estimate_weight_bytes(nrow(elig), input$w_rows %||% WEIGHTS$rows_default, hid)
    live_ok <- !session_demo() || fake_weights_enabled()
    tagList(
      p(class = "lead small", sprintf("%s: %d models, %d links. Metadata checks: %d consistent, %d with notes, %d inconsistent, %d not checkable.",
        lin$focus, sm$n_nodes, sm$n_edges, sm$counts[["consistent"]], sm$counts[["note"]], sm$counts[["inconsistent"]], sm$counts[["unchecked"]])),
      lineage_legend(done),
      div(class = "lineage-wrap", lineage_svg(lin)),
      div(class = "card usepanel weightpanel", div(class = "card-body",
        h4(class = "usehead", "Level 3: verify links with the weights"),
        if (fake_weights_enabled()) div(class = "testdata", "Developer test mode: weights are synthetic, not downloaded from the Hub."),
        p(class = "fine", sprintf("%d link(s) qualify (fine-tune or merge, same architecture, unquantized safetensors on both sides). The check reads each file's header and the first rows of %d matrices per model with range requests, then compares them. Estimated download: about %s.",
          nrow(elig), WEIGHTS$n_tensors, format_bytes(est))),
        if (!nrow(elig)) p(class = "fine", "Nothing to verify for this model.")
        else if (!live_ok) p(class = "snipnote", if (VISITOR_TOKEN) "The offline demo cannot download weights. Connect your Hugging Face token in the sidebar, or use jobs/verify_weights.R."
                                                 else "The offline demo cannot download weights. Run the app with live data, or use jobs/verify_weights.R.")
        else div(class = "usebar",
          sliderInput("w_rows", "Rows per matrix", min = 16, max = 256, value = WEIGHTS$rows_default, step = 16, ticks = FALSE, width = "220px"),
          div(class = "form-group", actionButton("w_go", sprintf("Verify %d link(s)", nrow(elig)), class = "btn-primary"))),
        if (done) p(class = "fine", sprintf("Checked %s UTC with %d rows per matrix. Thresholds: identical < %g; related \u2264 %.2f; not related \u2265 %.2f (independent weights give about 1.41).",
          format(lin$weights_checked_at, "%H:%M", tz = "UTC"), lin$weights_rows, WEIGHTS$identical_max, WEIGHTS$related_max, WEIGHTS$unrelated_min)))),
      div(class = "tablebar", downloadButton("lin_dl", "Download network (CSV)", class = "btn-sm btn-outline-secondary")),
      DT::DTOutput("lineage_table"))
  })

  observeEvent(input$w_go, {
    lin <- lineage(); req(lin)
    run_bg("weights", list(lin = lin, rows = input$w_rows %||% WEIGHTS$rows_default), "w_go", "Reading weights\u2026",
           on_ok = function(l) lineage(l), on_err = function(m) lineage_msg(paste("Weight check failed:", m)))
  })

  output$lineage_table <- DT::renderDT({
    lin <- lineage(); req(lin)
    d <- lineage_table(lin)
    DT::datatable(d, escape = setdiff(names(d), "Model"), rownames = FALSE, selection = "none",
                  options = list(pageLength = 15, scrollX = TRUE)) |>
      DT::formatRound(c("Downloads 30d", "Likes"), digits = 0)
  })

  output$lin_dl <- downloadHandler(
    filename = function() paste0("lineage_", gsub("[^A-Za-z0-9._-]+", "_", lineage()$focus), ".csv"),
    content = function(file) { d <- lineage_table(lineage()); d$Model <- lineage()$nodes$id; utils::write.csv(d, file, row.names = FALSE) })

  observeEvent(input$lineage_node, {
    lin <- lineage(); id <- input$lineage_node
    req(lin, id %in% lin$nodes$id)
    nd <- lin$nodes[lin$nodes$id == id, ]
    ed <- lin$edges[lin$edges$child == id, , drop = FALSE]
    showModal(modalDialog(title = id, easyClose = TRUE, size = "l",
      footer = tagList(if (id != lin$focus) actionButton("lin_recenter", "Map this model's lineage", class = "btn-primary"), modalButton("Close")),
      p(hf_link(id, "Open on Hugging Face")),
      tags$dl(class = "facts wide",
        tags$dt("Role"), tags$dd(if (nd$role == "focus") "selected model" else nd$role),
        tags$dt("Task"), tags$dd(nd$task %||% "\u2013"),
        tags$dt("Library"), tags$dd(nd$library %||% "\u2013"),
        tags$dt("Licence"), tags$dd(nd$licence %||% "\u2013"),
        tags$dt("Parameters"), tags$dd(fmt_params(nd$params_b)),
        tags$dt("Architecture"), tags$dd(fingerprint_label(nd$fingerprint[[1]]))),
      if (nrow(ed)) tagList(h5(sprintf("Link to %s (%s): %s", ed$parent[1], ed$relation[1], ed$status[1])),
                            tags$ul(lapply(ed$notes[[1]], tags$li)))))
    session$userData$recenter <- id
  })

  observeEvent(input$lin_recenter, {
    id <- session$userData$recenter; req(id)
    removeModal()
    updateSelectizeInput(session, "lin_model", choices = unique(c(id, ranked_ids())), selected = id)
    run_bg("lineage", list(id = id, per_relation = input$lin_n %||% LINEAGE$per_relation_default), "lin_go", "Mapping\u2026",
           on_ok = function(l) lineage(l), on_err = function(m) lineage_msg(m))
  })

  # ---- code snippet for the chosen model -----------------------------------
  snippet <- reactive({
    v <- verdict(); req(v)
    which <- input$snip_model %||% "pick"
    id <- switch(which, pick = v$pick$id,
                 runner = if (!is.null(v$runner_up)) v$runner_up$id else NA,
                 budget = v$budget_id %||% NA)
    note <- character()
    if (is.na(id)) {
      note <- if (which == "budget") "No eligible model at or under 10B parameters; showing the recommended model."
              else "There is no runner-up; showing the recommended model."
      id <- v$pick$id
    }
    row <- v$ranked[v$ranked$id == id, , drop = FALSE]
    task <- result()$task
    lang <- input$snip_lang %||% "python"
    mode <- input$snip_mode %||% "hosted"
    if (mode == "hosted" && !snippet_modes(row, task)[["hosted"]]) {
      note <- c(note, if (!hosted_supported(task))
        "Inference Providers does not offer this task, so the code runs the model locally."
        else "This model is not currently served by any Inference Provider, so the code runs it locally.")
      mode <- "local"
    }
    list(code = build_snippet(row, task, lang, mode), note = paste(note, collapse = " "),
         filename = paste0(gsub("[^A-Za-z0-9._-]+", "_", id), "_", mode, if (lang == "r") ".R" else ".py"))
  })

  output$snippet <- renderUI({
    s <- snippet()
    snippet_view(s$code, s$note, s$filename)
  })

  output$dl_snippet <- downloadHandler(
    filename = function() snippet()$filename,
    content = function(file) writeLines(snippet()$code, file, useBytes = TRUE)
  )
  output$breakdown <- renderUI({ v <- verdict(); if (!is.null(v)) breakdown_chart(v) })
  output$method <- renderUI(method_panel(result()))

  output$table <- DT::renderDT({
    v <- verdict(); req(v)
    d <- display_table(v)
    DT::datatable(d, escape = setdiff(names(d), "Model"), rownames = FALSE, selection = "single",
      options = list(pageLength = 15, scrollX = TRUE, order = list(list(0, "asc")),
                     columnDefs = list(list(className = "dt-right", targets = c(0, 2:11))))) |>
      DT::formatRound(c("Downloads 30d", "Likes", "GitHub stars"), digits = 0) |>
      DT::formatPercentage("Coverage", digits = 0)
  })

  observeEvent(input$table_rows_selected, {
    v <- verdict(); i <- input$table_rows_selected
    req(v, length(i) == 1)
    id <- v$ranked$id[i]
    showModal(modalDialog(title = id, size = "l", easyClose = TRUE, footer = modalButton("Close"),
                          model_detail(id, v, result())))
  })

  output$excluded <- DT::renderDT({
    r <- result(); req(r)
    x <- r$excluded
    d <- data.frame(Model = x$id, Reason = x$exclusion_reason, `Downloads 30d` = x$downloads,
                    Likes = x$likes, Licence = x$licence, check.names = FALSE)
    d <- d[order(-d$`Downloads 30d`), ]
    DT::datatable(d, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE)) |>
      DT::formatRound(c("Downloads 30d", "Likes"), digits = 0)
  })

  output$dl <- downloadHandler(
    filename = function() sprintf("hf-model-ranking_%s_%s.csv", result()$task, format(Sys.Date())),
    content = function(file) utils::write.csv(export_table(verdict()), file, row.names = FALSE)
  )
}

shinyApp(ui, server)
