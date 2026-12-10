# Model Finder for Ollama - rank the models of Ollama's public library for a
# task and recommend one, for your own machine or for Ollama Cloud.
# Run locally:  shiny::runApp("ollama")           (live data from ollama.com)
# Demo offline: OMF_DEMO=1 R -e 'shiny::runApp("ollama")'
# See README.md in this folder for configuration and the data sources.

library(shiny)
library(bslib)

APP_DIR <- normalizePath(getwd())
options(omf.app_dir = APP_DIR)
# Files in R/ are sourced automatically by Shiny (>= 1.5); sourcing them here
# as well makes app.R runnable via source() for debugging.
if (!exists("run_pipeline")) for (f in list.files(file.path(APP_DIR, "R"), full.names = TRUE)) source(f)

DEMO_MODE <- identical(Sys.getenv("OMF_DEMO"), "1")
WORKERS <- as.integer(Sys.getenv("OMF_WORKERS", "2"))
CACHE_DIR <- Sys.getenv("OMF_CACHE_DIR", file.path(tempdir(), "omf-cache"))
TASKS <- load_tasks(APP_DIR)
CONTEXT_CHOICES <- c("Any" = 0, "8K" = 8192, "32K" = 32768, "128K" = 131072, "256K" = 262144, "1M" = 1048576)
# Context the memory estimate plans for. "auto": what Ollama itself uses for
# the VRAM given (docs.ollama.com/context-length).
RUN_CTX_CHOICES <- c("Ollama's default for your VRAM" = "auto", "4K" = 4096, "8K" = 8192, "16K" = 16384,
                     "32K" = 32768, "64K" = 65536, "128K" = 131072, "256K" = 262144)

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

# One entry point for every background job (search, evaluation).
bg_job <- function(what, args, app_dir, cache_dir, demo) {
  options(omf.app_dir = app_dir)
  env <- new.env()
  for (f in list.files(file.path(app_dir, "R"), full.names = TRUE)) sys.source(f, envir = env)
  # Call the sourced functions explicitly through `env` (not with(env, ...)),
  # so arguments such as `app_dir` cannot be shadowed by same-named helpers.
  switch(what,
    search = {
      client <- env$make_client(if (demo) "demo" else "live", cache = if (!demo) env$make_cache(cache_dir))
      env$run_pipeline(args$opts, client, env$load_tasks(app_dir), env$load_licence_patterns(app_dir))
    },
    eval = {
      fake <- env$fake_eval_enabled()
      rows <- args$rows
      avail <- if (fake) env$fake_available(c(rows$api_name, rows$tag)) else env$eval_available(args$target)
      if (!isTRUE(avail$ok)) {
        stop(sprintf("Could not list the models on %s: %s",
                     if (args$target == "cloud") "Ollama Cloud" else "the Ollama server", avail$error), call. = FALSE)
      }
      nm <- lapply(seq_len(nrow(rows)), function(i) env$eval_model_name(rows[i, ], args$target, avail$names))
      called <- vapply(nm, function(x) x$name, "")
      ok <- !is.na(called)
      skipped <- if (any(!ok)) sprintf("%s skipped: %s", rows$name[!ok], vapply(nm[!ok], function(x) x$reason, "")) else character()
      if (!any(ok)) stop(paste(skipped, collapse = "; "), call. = FALSE)
      ev <- env$run_evaluation(called[ok], args$kind, args$data, args$target, args$opts,
              post_many = if (fake) env$fake_post_many(args$data)
                          else function(specs) env$live_post_many(specs, key = args$key))
      ev$errors <- c(skipped, ev$errors)
      ev$names <- setNames(rows$name[ok], called[ok])  # evaluated name -> library name
      ev
    },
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
  sliderInput(paste0("w_", key), SIGNALS[[key]], min = 0, max = 60, step = 5,
              value = 100 * DEFAULT_WEIGHTS[[key]], post = "%", ticks = FALSE)
}

ui <- page_sidebar(
  title = div(class = "brand", span(class = "brand-mark", "MF"), "Model Finder for Ollama"),
  theme = theme,
  window_title = "Model Finder for Ollama",
  # The main area holds a long, scrolling report. A fillable (fixed-height) main area
  # lets bslib >= 0.7 shrink the tabbed card to ~0 px, hiding every tab.
  fillable = FALSE,
  tags$head(
    tags$link(rel = "stylesheet", href = "fonts/schibsted-grotesk.css"),
    tags$link(rel = "stylesheet", href = "app.css"),
    tags$script(src = "server-snippet.js"),
    tags$script(HTML("function omfCopy(){var el=document.getElementById('snippet-code');if(!el)return;var t=el.innerText;var b=document.getElementById('copy-snippet');function done(){b.textContent='Copied';setTimeout(function(){b.textContent='Copy code';},1500);}function fallback(){var ta=document.createElement('textarea');ta.value=t;ta.setAttribute('readonly','');ta.style.position='fixed';ta.style.opacity='0';document.body.appendChild(ta);ta.select();try{document.execCommand('copy');done();}catch(e){b.textContent='Select the code and copy it';}document.body.removeChild(ta);}if(navigator.clipboard&&window.isSecureContext){navigator.clipboard.writeText(t).then(done,fallback);}else{fallback();}}")),
    tags$script(HTML("Shiny.addCustomMessageHandler('scrollTo', function(id){var e=document.getElementById(id);if(e)e.scrollIntoView({behavior:'smooth',block:'start'});});")),
    tags$script(HTML("Shiny.addCustomMessageHandler('busy', function(m){var b=document.getElementById(m.id);if(!b)return;if(!b.dataset.label)b.dataset.label=b.textContent;b.disabled=m.on;b.textContent=m.on?m.text:b.dataset.label;});"))
  ),
  sidebar = sidebar(
    width = 330,
    selectInput("task", "Task", choices = task_choices(TASKS), selected = DEFAULT_OPTIONS$task),
    radioButtons("run_on", "Run the model on", choices = RUN_ON, selected = DEFAULT_OPTIONS$run_on),
    textInput("keyword", "Keyword in model name (optional)", placeholder = "e.g. qwen, coder, embed"),
    actionButton("go", "Find the best model", class = "btn-primary w-100"),
    uiOutput("stale_note"),
    accordion(
      open = FALSE,
      accordion_panel(
        "Constraints", icon = NULL,
        checkboxGroupInput("licences", "Licences accepted for commercial use",
                           choices = setNames(names(LICENCE_CLASS_LABELS), LICENCE_CLASS_LABELS),
                           selected = DEFAULT_OPTIONS$licence_classes),
        helpText("Non-commercial and research-only licences are always excluded.", LICENCE_DISCLAIMER),
        conditionalPanel("input.run_on == 'cloud'",
          helpText("Cloud-only models publish no licence file on Ollama, so 'needs review' is ticked for cloud searches. Check each provider's terms.")),
        conditionalPanel("input.run_on == 'local'",
          div(class = "memrow",
            numericInput("vram_gb", "GPU VRAM (GB)", value = NULL, min = 0, step = 1),
            numericInput("ram_gb", "System RAM (GB)", value = NULL, min = 0, step = 1)),
          helpText("Blank = no limit. A tag must fit in VRAM + RAM by its estimated memory: download size plus the context cache."),
          selectInput("run_ctx", "Context you will run", choices = RUN_CTX_CHOICES, selected = DEFAULT_OPTIONS$run_ctx),
          checkboxInput("moe_only", "Mixture-of-experts models only", value = DEFAULT_OPTIONS$moe_only),
          checkboxInput("spill_dense", "Let dense models use system RAM (slower)", value = DEFAULT_OPTIONS$spill_dense),
          helpText("With VRAM given, dense models must fit in VRAM: a token reads all their weights, so the part in system RAM slows every token. A mixture of experts reads only its active experts, so it may use system RAM.")),
        selectInput("min_context", "Minimum context window", choices = CONTEXT_CHOICES, selected = 0),
        checkboxGroupInput("prefer", "Preferred extra capabilities (task match signal)", choices = PREFERABLE),
        numericInput("min_pulls", "Min pulls (all-time)", value = DEFAULT_OPTIONS$min_pulls, min = 0, step = 1000),
        sliderInput("enrich_n", "Models to analyse in depth", min = 10, max = 60, step = 5,
                    value = DEFAULT_OPTIONS$enrich_n, ticks = FALSE)
      ),
      accordion_panel(
        "Signal weights",
        helpText("Weights are re-scaled to sum to 100%. Changes re-score instantly, without new requests. Price counts only for Ollama Cloud searches, task match only when you prefer extra capabilities."),
        lapply(names(SIGNALS), weight_slider),
        radioButtons("missing", "Missing evidence", choices = MISSING_LABELS, selected = "conservative"),
        actionLink("reset_w", "Reset weights")
      )
    ),
    uiOutput("mode_note"),
    p(class = "fine", INDEPENDENCE_NOTICE),
    actionLink("privacy", "Privacy & terms", class = "privacy-link")
  ),
  uiOutput("demo_banner"),
  uiOutput("main")
)

server <- function(input, output, session) {
  result <- reactiveVal(NULL)
  failure <- reactiveVal(NULL)
  busy <- reactiveVal(FALSE)

  output$demo_banner <- renderUI({
    if (!DEMO_MODE) return(NULL)
    div(class = "demo-banner",
      "Demo data: an offline snapshot of ollama.com and its model registry captured on 10 Dec 2026. Pull counts, tags and cloud usage tiers are as they were then. See demo/PROVENANCE.md for what each search covers.")
  })

  output$mode_note <- renderUI(div(class = "mode-note",
    if (DEMO_MODE) "Demo mode: offline snapshot of ollama.com." else "Live data from ollama.com"))

  # Cloud-only models publish no licence file, so cloud searches accept
  # "needs review" by default. Undo that when the user switches back.
  added_review <- FALSE
  observeEvent(input$run_on, {
    sel <- input$licences %||% character()
    if (input$run_on == "cloud" && !"review" %in% sel) {
      updateCheckboxGroupInput(session, "licences", selected = c(sel, "review")); added_review <<- TRUE
    } else if (input$run_on == "local" && added_review) {
      updateCheckboxGroupInput(session, "licences", selected = setdiff(sel, "review")); added_review <<- FALSE
    }
  }, ignoreInit = TRUE)

  current_opts <- reactive({
    local <- identical(input$run_on, "local")
    gb <- function(x) if (!local || is.null(x) || is.na(x) || x <= 0) NA_real_ else as.numeric(x)
    list(
      task = input$task,
      run_on = input$run_on,
      prefer = input$prefer %||% character(),
      licence_classes = input$licences %||% character(),
      vram_gb = gb(input$vram_gb),
      ram_gb = gb(input$ram_gb),
      run_ctx = if (local) input$run_ctx %||% "auto" else "auto",
      moe_only = local && isTRUE(input$moe_only),
      spill_dense = local && isTRUE(input$spill_dense),
      min_context = as.numeric(input$min_context %||% 0),
      min_pulls = as.numeric(input$min_pulls %||% 0),
      enrich_n = as.integer(input$enrich_n),
      keyword = trimws(input$keyword %||% "")
    )
  })

  # Run a background job; keeps every session responsive while it runs.
  run_bg <- function(what, args, button, label, on_ok, on_err) {
    session$sendCustomMessage("busy", list(id = button, on = TRUE, text = label))
    done <- function() session$sendCustomMessage("busy", list(id = button, on = FALSE))
    if (ASYNC) {
      p <- promises::future_promise(
        bg_job(what, args, APP_DIR, CACHE_DIR, DEMO_MODE),
        globals = list(bg_job = bg_job, what = what, args = args, APP_DIR = APP_DIR,
                       CACHE_DIR = CACHE_DIR, DEMO_MODE = DEMO_MODE),
        packages = c("httr2", "jsonlite", "cachem", "curl", "rlang", "xml2"), seed = NULL)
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
    run_bg("search", list(opts = current_opts()), "go", "Reading ollama.com…",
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
    cur <- current_opts()
    if (!identical(r$opts[names(cur)], cur)) div(class = "stale", "Task or constraints changed: press the button to update the results.")
  })

  output$main <- renderUI({
    if (!is.null(failure())) {
      return(div(class = "alert alert-danger", strong("The search failed. "), failure(),
                 p(class = "mb-0", "If ollama.com is slow or rate-limiting, wait a few minutes and try again.")))
    }
    if (is.null(result())) {
      return(div(class = "empty",
        h1("Which Ollama model should you use?"),
        p("Choose a task and where the model will run, then press the button. The app reads Ollama's public model library, picks the tag that fits your memory and context needs, filters out licences that do not allow commercial use, scores the models on what their pages show (pulls, capabilities, context window and, for Ollama Cloud, the usage tier) and explains its recommendation."),
        p(class = "fine", "Expect 5 to 30 seconds for a first search; repeated searches use a shared cache.")))
    }
    r <- result()
    tagList(
      uiOutput("verdict_ui"),
      snippet_panel(r$run_on),
      layout_column_wrap(width = 1/4, class = "kpis", fill = FALSE,
        value_box(if (nzchar(r$opts$keyword)) "Library models matching the keyword" else "Models in the library", r$pool_size),
        value_box("Passed task and pull filters", r$kept_size),
        value_box("Ranked", nrow(r$models)),
        value_box("Excluded", nrow(r$excluded))),
      navset_card_tab(
        id = "tabs", full_screen = TRUE,
        nav_panel("Ranking",
          div(class = "tablebar", downloadButton("dl", "Download CSV", class = "btn-sm btn-outline-secondary"),
              span(class = "fine", "Click a row for the full scoring detail and every tag.")),
          DT::DTOutput("table")),
        nav_panel("Score breakdown", uiOutput("breakdown")),
        nav_panel("Evaluate on your data", uiOutput("eval_setup"), uiOutput("eval_results")),
        nav_panel("Excluded", p(class = "fine", "Every library model that is not in the ranking, with the first rule it failed."),
                  DT::DTOutput("excluded")),
        nav_panel("Method & sources", uiOutput("method"))
      ),
      div(class = "runline", sprintf("%s · %s · retrieved %s UTC · %d requests (%d cached)%s",
        TASKS$label[match(r$task, TASKS$id)], names(RUN_ON)[match(r$run_on, RUN_ON)],
        format(r$meta$retrieved_at, "%Y-%m-%d %H:%M", tz = "UTC"),
        r$meta$requests, r$meta$cache_hits,
        if (length(r$meta$errors)) sprintf(" · %d failed requests (see Method)", length(r$meta$errors)) else ""))
    )
  })

  # ---- own-data evaluation: availability --------------------------------------
  eval_kind_now <- reactive({ r <- result(); req(r); eval_kind(r$task, TASKS) })
  # NULL when evaluation is possible, otherwise the reason.
  eval_block <- reactive({
    r <- result(); req(r)
    if (is.na(eval_kind_now())) return("not available for this task")
    if (fake_eval_enabled()) return(NULL)
    if (r$run_on == "cloud" && !cloud_eval_enabled()) return("Ollama Cloud evaluation is turned off on this server")
    if (r$run_on == "local" && !local_eval_enabled()) return("this server has no Ollama server of its own")
    if (DEMO_MODE) return("not available on the offline demo")
    NULL
  })

  output$verdict_ui <- renderUI({
    v <- verdict(); r <- result()
    ev <- eval_result()
    et <- if (!is.null(v) && !is.null(ev) && identical(ev$search_id, r$meta$retrieved_at)) eval_alignment(ev, v$pick$name, ev$names) else ""
    tagList(
      verdict_card(v, r, eval_text = et),
      if (!is.null(v)) deeper_bar(is.null(eval_block()), eval_block() %||% ""))
  })

  go_tab <- function(tab) {
    nav_select("tabs", tab, session = session)
    session$sendCustomMessage("scrollTo", "tabs")
  }
  observeEvent(input$quick_eval, go_tab("Evaluate on your data"))
  observeEvent(input$quick_ranking, go_tab("Ranking"))

  # ---- own-data evaluation ------------------------------------------------------
  eval_result <- reactiveVal(NULL)
  eval_msg <- reactiveVal(NULL)
  # The visitor's Ollama API key: kept only in this session's memory, never
  # rendered back, logged or cached. Sent only with evaluation requests.
  api_key <- reactiveVal(NULL)
  observeEvent(result(), { eval_result(NULL); eval_msg(NULL) })

  eval_data <- reactive({
    f <- input$eval_file
    req(f, !is.na(eval_kind_now()))
    read_eval_csv(f$datapath, eval_kind_now(), max_rows = input$eval_rows %||% EVAL$max_rows_default)
  })

  output$eval_setup <- renderUI({
    r <- result(); v <- verdict(); req(r, v)
    kind <- eval_kind_now()
    if (is.na(kind)) {
      return(div(class = "panelnote", p(strong("Own-data evaluation is not available for this task. "),
        "It supports chat and text models (through /api/chat) and embedding models (through /api/embed). Decision and audio models need inputs this page does not collect.")))
    }
    if (r$run_on == "local" && !local_eval_enabled() && !fake_eval_enabled()) {
      return(div(class = "panelnote", p(strong("Evaluating downloadable models needs an Ollama server next to this app. "),
        "This deployment has none. Run the app on your own machine with ", code("OMF_LOCAL_OLLAMA=1"),
        " (and ", code("OMF_OLLAMA_URL"), " if Ollama is not at ", code(OLLAMA_LOCAL_DEFAULT), "), pull the models you want to compare, and evaluate here. ",
        "Or search for Ollama Cloud models to evaluate them with your own Ollama API key.")))
    }
    if (r$run_on == "cloud" && !cloud_eval_enabled() && !fake_eval_enabled()) {
      return(div(class = "panelnote", p(strong("Ollama Cloud evaluation is turned off on this server."))))
    }
    spec <- EVAL_KINDS[[kind]]
    rk <- v$ranked
    callable <- if (r$run_on == "cloud") !is.na(rk$api_name) else !is.na(rk$tag)
    elig <- rk$name[callable & rk$eligible]
    default <- utils::head(c(elig, setdiff(rk$name[callable], elig)), 3)
    choices <- setNames(rk$name[callable], sprintf("#%d %s (%s)", rk$rank[callable], rk$name[callable],
                        if (r$run_on == "cloud") rk$api_name[callable] else rk$tag[callable]))
    unavailable <- if (any(!callable)) sprintf("%d ranked model(s) have no %s and cannot be evaluated here.",
                                               sum(!callable), if (r$run_on == "cloud") "name on the Ollama Cloud API" else "chosen tag") else ""
    live_ok <- !DEMO_MODE || fake_eval_enabled()
    tagList(
      if (fake_eval_enabled()) div(class = "testdata", "Developer test mode: evaluation outputs are synthetic."),
      layout_columns(col_widths = c(5, 7),
        div(
          h4(class = "usehead", "1. Your examples"),
          p(class = "fine", sprintf("CSV with columns %s.%s", paste(spec$cols, collapse = ", "),
            switch(spec$metric,
                   text = " Answers are compared after lower-casing and removing punctuation and articles.",
                   similarity = " 'score' is your gold similarity (any numeric scale)."))),
          downloadButton("eval_template", "Download template", class = "btn-sm btn-outline-secondary"),
          fileInput("eval_file", NULL, accept = c(".csv", "text/csv"), buttonLabel = "Upload CSV", placeholder = "No file"),
          p(class = "fine", UPLOAD_NOTICE),
          sliderInput("eval_rows", "Rows to use", min = 10, max = EVAL$max_rows_limit, value = EVAL$max_rows_default, step = 10, ticks = FALSE),
          if (kind == "chat") tagList(
            checkboxInput("eval_answer_only", "Ask for the final answer only", TRUE),
            numericInput("eval_tokens", "Max new tokens", value = EVAL$max_new_tokens, min = 8, max = 2048, step = 8)),
          uiOutput("eval_data_check")),
        div(
          h4(class = "usehead", sprintf("2. Models to compare (up to %d)", EVAL$max_models)),
          if (!length(choices)) p(class = "snipnote", "None of the ranked models can be called for this evaluation.")
          else checkboxGroupInput("eval_models", NULL, choices = choices, selected = default),
          p(class = "fine", unavailable),
          h4(class = "usehead", "3. Run"),
          if (r$run_on == "cloud") uiOutput("key_box")
          else p(class = "fine", sprintf("Runs on this deployment's Ollama server (%s). Models that are not installed there are skipped; install them with ollama pull.", local_ollama_url())),
          checkboxInput("eval_consent", if (r$run_on == "cloud")
            "I confirm my examples may be sent to Ollama Cloud and that usage counts against my Ollama account."
            else "I confirm my examples may be sent to this deployment's Ollama server.", FALSE),
          if (!live_ok) p(class = "snipnote", "The offline demo cannot call real models. Run the app with live data to evaluate.")
          else actionButton("eval_go", "Run evaluation", class = "btn-primary"),
          uiOutput("eval_cost")))
    )
  })

  output$key_box <- renderUI({
    if (fake_eval_enabled()) return(p(class = "fine", "Developer test mode: no API key is needed."))
    if (!is.null(api_key())) {
      return(p(class = "fine", "Your Ollama API key is held in this session's memory. ", actionLink("forget_key", "Forget my key")))
    }
    tagList(
      passwordInput("eval_key", "Your Ollama API key"),
      p(class = "fine", "Create one at ", tags$a(href = "https://ollama.com/settings/keys", target = "_blank", rel = "noopener", .noWS = "after", "ollama.com/settings/keys"),
        ". It stays in this session's memory only and is never stored, cached or logged. See Privacy & terms."))
  })
  observeEvent(input$forget_key, api_key(NULL))

  output$eval_template <- downloadHandler(
    filename = function() paste0("evaluation-template_", eval_kind_now(), ".csv"),
    content = function(file) utils::write.csv(eval_template(eval_kind_now()), file, row.names = FALSE))

  output$eval_data_check <- renderUI({
    d <- eval_data()
    if (length(d$errors)) return(p(class = "errtext", d$errors))
    tagList(p(class = "fine okline", sprintf("%d rows ready.", nrow(d$data))),
            if (length(d$warnings)) p(class = "fine", paste(d$warnings, collapse = " ")))
  })

  output$eval_cost <- renderUI({
    d <- tryCatch(eval_data(), error = function(e) NULL)
    n <- if (!is.null(d$data)) nrow(d$data) else 0
    m <- min(length(input$eval_models), EVAL$max_models)
    if (!n || !m) return(NULL)
    calls <- if (eval_kind_now() == "embed") m * ceiling(2 * n / EVAL$embed_batch) else n * m
    p(class = "fine", sprintf("This run makes about %d API calls (%d rows x %d models).", calls, n, m))
  })

  observeEvent(input$privacy, showModal(modalDialog(title = "Privacy & terms", size = "l", easyClose = TRUE,
    footer = modalButton("Close"), privacy_notice())))

  observeEvent(input$eval_go, {
    r <- result(); v <- verdict(); req(r, v)
    if (!is.null(eval_block())) { eval_msg(paste("Evaluation is", eval_block())); return() }
    d <- eval_data()
    if (length(d$errors)) { eval_msg(d$errors); return() }
    if (!isTRUE(input$eval_consent)) { eval_msg("Tick the confirmation box first."); return() }
    sel <- input$eval_models %||% character()
    if (!length(sel)) { eval_msg("Select at least one model."); return() }
    if (length(sel) > EVAL$max_models) { eval_msg(sprintf("Select at most %d models.", EVAL$max_models)); return() }
    key <- NULL
    if (r$run_on == "cloud" && !fake_eval_enabled()) {
      if (is.null(api_key())) {
        cand <- trimws(input$eval_key %||% "")
        updateTextInput(session, "eval_key", value = "")  # do not leave the key in the page
        if (!looks_like_api_key(cand)) { eval_msg("Enter your Ollama API key (from ollama.com/settings/keys)."); return() }
        api_key(cand)
      }
      key <- api_key()
    }
    eval_msg(NULL)
    rows <- v$ranked[match(sel, v$ranked$name), c("name", "tag", "api_name"), drop = FALSE]
    opts <- list(answer_only = isTRUE(input$eval_answer_only), max_new_tokens = input$eval_tokens %||% EVAL$max_new_tokens)
    search_id <- r$meta$retrieved_at
    run_bg("eval", list(rows = rows, kind = eval_kind_now(), data = d$data, target = r$run_on, opts = opts, key = key),
           "eval_go", "Evaluating…",
           on_ok = function(ev) { ev$search_id <- search_id; eval_result(ev) },
           on_err = function(m) {
             if (grepl("authentication required", m, fixed = TRUE)) api_key(NULL)  # let the user enter it again
             eval_msg(paste("Evaluation failed:", m))
           })
  })

  output$eval_results <- renderUI({
    msg <- eval_msg(); ev <- eval_result(); v <- verdict()
    tagList(
      if (!is.null(msg)) div(class = "alert alert-warning", msg),
      if (!is.null(ev) && !is.null(v)) div(class = "evalout",
        h4(class = "usehead", "Results"),
        eval_results_view(ev, eval_alignment(ev, v$pick$name, ev$names), fake = fake_eval_enabled()),
        div(class = "tablebar", downloadButton("eval_dl", "Download per-example outputs", class = "btn-sm btn-outline-secondary")),
        DT::DTOutput("eval_examples"))
    )
  })

  output$eval_examples <- DT::renderDT({
    ev <- eval_result(); req(ev)
    DT::datatable(ev$examples, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })

  output$eval_dl <- downloadHandler(
    filename = function() sprintf("evaluation_%s_%s.csv", eval_result()$kind, format(Sys.Date())),
    content = function(file) utils::write.csv(eval_result()$examples, file, row.names = FALSE))

  # ---- code snippet for the chosen model -----------------------------------
  snippet <- reactive({
    v <- verdict(); r <- result(); req(v, r)
    which <- input$snip_model %||% "pick"
    name <- switch(which, pick = v$pick$name,
                   runner = if (!is.null(v$runner_up)) v$runner_up$name else NA,
                   budget = v$budget_name %||% NA)
    note <- character()
    if (is.na(name)) {
      note <- if (which == "budget") sprintf("There is no eligible %s; showing the recommended model.",
                                             if (r$run_on == "cloud") "model on a lower usage tier" else paste("model with a download of", fmt_gb(THRESHOLDS$budget_size_gb), "or less"))
              else "There is no runner-up; showing the recommended model."
      name <- v$pick$name
    }
    row <- v$ranked[v$ranked$name == name, , drop = FALSE]
    kind <- snippet_kind(r$task, TASKS)
    lang <- input$snip_lang %||% "cli"
    if (lang == "ssh" && r$run_on == "cloud") lang <- "cli"
    mode <- if (r$run_on == "cloud") input$snip_mode %||% "local" else "local"
    if (lang == "ssh") note <- c(note, "Run these on the server behind your chat app. Fill in the server and the model it runs now: the page puts them into the code shown and copied, nothing is sent to this app's server. The downloaded file keeps the placeholders.") else if (kind == "decision") note <- c(note, "Decision models are used from the command line; the same code is shown for every language.")
    if (mode == "cloud" && is.na(row$api_name)) {
      note <- c(note, "This model is not in the Ollama Cloud API's model list (ollama.com/api/tags); the code uses its cloud tag, which may not work for direct API calls.")
    }
    base <- if (mode == "cloud" && !is.na(row$api_name)) row$api_name else if (is.na(row$tag)) row$name else row$tag
    list(code = build_snippet(row, kind, lang, mode), note = paste(note, collapse = " "),
         filename = paste0(gsub("[^A-Za-z0-9._-]+", "_", base), "_", if (lang == "ssh") "server" else mode, snippet_ext(lang)), ssh = lang == "ssh")
  })

  output$snippet <- renderUI({
    s <- snippet()
    snippet_view(s$code, s$note, s$filename, s$ssh)
  })

  output$dl_snippet <- downloadHandler(
    filename = function() snippet()$filename,
    content = function(file) writeLines(snippet()$code, file, useBytes = TRUE)
  )
  output$breakdown <- renderUI({ v <- verdict(); if (!is.null(v)) breakdown_chart(v) })
  output$method <- renderUI(method_panel(result()))

  output$table <- DT::renderDT({
    v <- verdict(); r <- result(); req(v, r)
    d <- display_table(v, r$run_on)
    num <- which(names(d) %in% c("Rank", "Score", "Coverage", "Pulls", "Task match", "Context pct", "Days since update")) - 1
    DT::datatable(d, escape = setdiff(names(d), "Model"), rownames = FALSE, selection = "single",
      options = list(pageLength = 15, scrollX = TRUE, order = list(list(0, "asc")),
                     columnDefs = list(list(className = "dt-right", targets = num)))) |>
      DT::formatRound("Pulls", digits = 0) |>
      DT::formatPercentage("Coverage", digits = 0)
  })

  observeEvent(input$table_rows_selected, {
    v <- verdict(); i <- input$table_rows_selected
    req(v, length(i) == 1)
    name <- v$ranked$name[i]
    showModal(modalDialog(title = name, size = "l", easyClose = TRUE, footer = modalButton("Close"),
                          model_detail(name, v, result())))
  })

  output$excluded <- DT::renderDT({
    r <- result(); req(r)
    x <- r$excluded
    lic <- if (!is.null(x$licence_label)) x$licence_label else rep(NA_character_, nrow(x))
    d <- data.frame(Model = x$name, Reason = x$exclusion_reason, Pulls = x$pulls,
                    Capabilities = vapply(x$capabilities, paste, "", collapse = " "),
                    Licence = lic, check.names = FALSE)
    d <- d[order(-d$Pulls), ]
    DT::datatable(d, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE)) |>
      DT::formatRound("Pulls", digits = 0)
  })

  output$dl <- downloadHandler(
    filename = function() sprintf("ollama-model-ranking_%s_%s_%s.csv", result()$task, result()$run_on, format(Sys.Date())),
    content = function(file) utils::write.csv(export_table(verdict(), result()$run_on), file, row.names = FALSE)
  )
}

shinyApp(ui, server)
