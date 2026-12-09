#!/usr/bin/env Rscript
# Live smoke test: runs the same code paths as the app against the real Hub and
# writes a shareable report. The token itself is never printed or saved.
#
# Usage (from the hf-model-finder folder, after setting HF_TOKEN in ~/.Renviron):
#   Rscript tests/live/smoke_live.R                      # stages 0-4, no billed calls
#   Rscript tests/live/smoke_live.R --eval-model ID      # adds stage 5 (billed, 6 tiny requests)
# Options:
#   --task text-generation   task for the search stage
#   --lineage Qwen/Qwen3-8B  model for the lineage and weights stages
#   --per-relation 3         derivatives per relation type in the lineage
#   --rows 16                rows read per weight matrix
#   --demo                   offline dry run with demo/fixtures.json (stages 4-5 skipped)
# Output: live_report_<time>.txt (send this) and live_report_<time>.rds (full objects).

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(paste0("--", name), args)
  if (is.na(i) || i == length(args)) default else args[i + 1]
}
DEMO <- "--demo" %in% args
TASK <- opt("task", "text-generation")
LINEAGE_ID <- opt("lineage", "Qwen/Qwen3-8B")
PER_REL <- as.integer(opt("per-relation", "3"))
ROWS <- as.integer(opt("rows", "16"))
EVAL_MODEL <- opt("eval-model")

APP_DIR <- normalizePath(".")
if (!file.exists(file.path(APP_DIR, "R", "pipeline.R"))) stop("Run this script from the hf-model-finder folder.")
options(hfmf.app_dir = APP_DIR)
for (f in list.files(file.path(APP_DIR, "R"), full.names = TRUE)) source(f)

stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
txt_file <- paste0("live_report_", stamp, ".txt")
rds_file <- paste0("live_report_", stamp, ".rds")
lines <- character(); objects <- list()

redact <- function(x) gsub("(hf_|github_pat_|ghp_)[A-Za-z0-9_]+", "\\1<redacted>", x)
say <- function(...) {
  s <- redact(paste0(...))
  lines <<- c(lines, s); cat(s, "\n", sep = "")
}
stage <- function(name, expr) {
  say("\n== ", name, " ==")
  t0 <- Sys.time()
  out <- tryCatch(expr, error = function(e) { say("FAILED: ", conditionMessage(e)); NULL })
  say(sprintf("(%.1f s)", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  invisible(out)
}

# A fresh cache so every request in this run really goes to the network.
client <- make_client(if (DEMO) "demo" else "live", cache = make_cache(file.path(tempdir(), paste0("hfmf-smoke-", stamp))))

# ---- 0. Environment -----------------------------------------------------------
stage("0. Environment", {
  say("R ", R.version$major, ".", R.version$minor, " on ", R.version$platform, if (DEMO) "  [DEMO DRY RUN]" else "")
  pk <- c("shiny", "bslib", "httr2", "curl", "jsonlite", "cachem", "DT", "future", "promises", "parallelly", "globals")
  v <- vapply(pk, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "missing"), "")
  say(paste(sprintf("%s %s", pk, v), collapse = ", "))
  tok <- Sys.getenv("HF_TOKEN")
  say("HF_TOKEN set: ", nzchar(tok), "; starts with hf_: ", startsWith(tok, "hf_"),
      "; GITHUB_PAT set: ", nzchar(Sys.getenv("GITHUB_PAT", Sys.getenv("GITHUB_TOKEN"))))
  if (!DEMO && nzchar(tok)) {
    me <- httr2::request(paste0(HF_ENDPOINT, "/api/whoami-v2")) |>
      httr2::req_auth_bearer_token(tok) |> httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform()
    say("whoami-v2 status: ", httr2::resp_status(me),
        if (httr2::resp_status(me) == 200) paste0(" (token is valid for user ", httr2::resp_body_json(me)$name, ")") else " (token rejected)")
  }
})

# ---- 1. Background workers (the bug fixed on 9 Dec) -----------------------------
stage("1. Background workers (future + promises)", {
  if (utils::packageVersion("promises") < "1.3.3") stop("promises < 1.3.3: the app will fall back to synchronous mode")
  old <- future::plan(future::multisession, workers = 2); on.exit(future::plan(old), add = TRUE)
  pid <- NULL; err <- NULL
  promises::then(promises::future_promise(Sys.getpid(), seed = NULL),
                 onFulfilled = function(v) pid <<- v, onRejected = function(e) err <<- conditionMessage(e))
  deadline <- Sys.time() + 60
  while (is.null(pid) && is.null(err) && Sys.time() < deadline) later::run_now(0.2)
  if (!is.null(err)) stop(err)
  if (is.null(pid)) stop("no answer from the worker within 60 s")
  say("OK: worker PID ", pid, " (main PID ", Sys.getpid(), ")")
})

# ---- 2. Search + verdict ------------------------------------------------------------
res <- stage(paste0("2. Search and verdict: ", TASK), {
  r <- run_pipeline(TASK, list(), client, load_tasks(APP_DIR), load_licences(APP_DIR))
  objects$search <- r
  say(sprintf("Pool %d, after filters %d, analysed %d, excluded %d", r$pool_size, r$kept_size, nrow(r$models), nrow(r$excluded)))
  say(sprintf("Requests %d, cache hits %d, pipeline time %.1f s", r$meta$requests, r$meta$cache_hits, r$meta$seconds))
  if (length(r$meta$errors)) say("Request errors: ", paste(utils::head(r$meta$errors, 5), collapse = " | "))
  v <- build_verdict(r, DEFAULT_WEIGHTS, "conservative")
  objects$verdict <- v
  if (is.null(v)) stop("no verdict (no models left after filters)")
  say("Pick: ", v$pick$id, " | confidence: ", v$confidence, " | fallback: ", v$fallback)
  say(v$headline)
  top <- utils::head(v$ranked[, intersect(c("id", "composite", "downloads", "likes", "n_benchmarks"), names(v$ranked))], 5)
  say(paste(utils::capture.output(print(top, row.names = FALSE)), collapse = "\n"))
  r
})

# ---- 3. Lineage (levels 1-2) ------------------------------------------------------
lin <- stage(paste0("3. Lineage: ", LINEAGE_ID), {
  l <- fetch_lineage(client, LINEAGE_ID, PER_REL)
  objects$lineage <- l
  sm <- lineage_summary(l)
  say(sprintf("%d models, %d links: %d consistent, %d notes, %d inconsistent, %d not checkable",
              sm$n_nodes, sm$n_edges, sm$counts[["consistent"]], sm$counts[["note"]],
              sm$counts[["inconsistent"]], sm$counts[["unchecked"]]))
  l
})

# ---- 4. Weight verification (level 3) ------------------------------------------------
if (DEMO) say("\n== 4-5 skipped in --demo (they need live access) ==")
if (!DEMO && !is.null(lin)) stage(sprintf("4. Weight verification (%d rows per matrix)", ROWS), {
  l <- verify_lineage_weights(lin, client, http_range_fetcher, ROWS)
  objects$weights <- l
  e <- l$edges[l$edges$weight_eligible, , drop = FALSE]
  if (!nrow(e)) say("No weight-checkable links (need safetensors on both sides).") else
    say(paste(utils::capture.output(print(data.frame(child = e$child, relation = e$relation, verdict = e$weight_verdict,
      distance = round(e$weight_distance, 4), matrices = e$weight_tensors), row.names = FALSE)), collapse = "\n"))
})

# ---- 5. Own-data evaluation (opt-in, billed) ----------------------------------------
if (!DEMO && !is.null(EVAL_MODEL)) stage(paste0("5. Evaluation (billed): ", EVAL_MODEL), {
  d <- data.frame(
    input = c("What is the capital of France? Answer with one word.",
              "How many legs does a spider have? Answer with a number.",
              "What is 7 times 8? Answer with a number.",
              "Which planet is known as the Red Planet? Answer with one word.",
              "What is the chemical symbol for gold? Answer with the symbol only.",
              "In which continent is Kenya? Answer with one word."),
    expected = c("Paris", "8", "56", "Mars", "Au", "Africa"), stringsAsFactors = FALSE)
  ev <- run_evaluation(EVAL_MODEL, "text-generation", d, list(answer_only = TRUE, max_new_tokens = EVAL$max_new_tokens))
  objects$eval <- ev
  say(paste(utils::capture.output(print(ev$summary, row.names = FALSE)), collapse = "\n"))
  if (length(ev$errors)) say("Errors: ", paste(ev$errors, collapse = " | "))
})

writeLines(lines, txt_file)
saveRDS(objects, rds_file)
cat("\nWritten:", txt_file, "and", rds_file, "\n")
