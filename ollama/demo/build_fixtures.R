# Rebuilds demo/fixtures.json.gz: the recorded responses behind the offline demo
# (OMF_DEMO=1). Run from the app folder:  Rscript demo/build_fixtures.R
#
# It runs the searches listed in DEMO_SEARCHES against live ollama.com and
# registry.ollama.ai, records every successful response, and stores:
#   - HTML pages minified (scripts, styles, SVG icons and comments removed,
#     white space between tags dropped). The parsers are checked to give
#     identical results on the original and the minified page before a page
#     is stored.
#   - model file pages (ollama.com/library/{tag}/blobs/{digest}) reduced to the
#     rows the app reads: GGUF metadata (key, value; tokenizer rows dropped) and
#     tensors (name, shape). Checked to parse identically before storing.
#   - licence files cut to HTTP$licence_chars characters, the most the app reads.
#   - JSON responses (registry manifests, the cloud model list) unchanged.
# Requests the demo searches do not make are answered with "not available in
# demo data" (see demo/PROVENANCE.md for what that means in the app).

options(omf.app_dir = normalizePath("."))
for (f in list.files("R", full.names = TRUE)) source(f)

tasks <- load_tasks()
patterns <- load_licence_patterns()

MACHINES <- list(c(4, 8), c(8, 16), c(16, 32), c(24, 64))
DEMO_SEARCHES <- c(
  # Every task, both targets, the widest analysis the app offers.
  unlist(lapply(tasks$id, function(t) lapply(c("local", "cloud"), function(r)
    list(task = t, run_on = r, enrich_n = 60L, min_pulls = 0))), recursive = FALSE),
  # Common machines (GPU VRAM, system RAM) for the generative tasks.
  unlist(lapply(c("chat", "tools", "thinking", "vision"), function(t) lapply(MACHINES, function(m)
    list(task = t, run_on = "local", enrich_n = 60L, min_pulls = 0, vram_gb = m[1], ram_gb = m[2]))), recursive = FALSE),
  # Mixture-of-experts only, on a small GPU with plenty of system RAM.
  lapply(c("chat", "tools", "thinking"), function(t)
    list(task = t, run_on = "local", enrich_n = 60L, min_pulls = 0, vram_gb = 8, ram_gb = 32, moe_only = TRUE)),
  list(list(task = "embedding", run_on = "local", enrich_n = 60L, min_pulls = 0, vram_gb = 2)),
  # Minimum context windows without a memory limit.
  lapply(c(32768, 131072), function(cx) list(task = "chat", run_on = "local", enrich_n = 60L, min_pulls = 0, min_context = cx))
)

minify_html <- function(x) {
  doc <- xml2::read_html(x)
  # Mobile-only duplicates of each row, copy buttons, page chrome and icons.
  drop <- xml2::xml_find_all(doc, paste(
    "//*[contains(concat(' ', normalize-space(@class), ' '), ' md:hidden ')]",
    "//button", "//script", "//style", "//*[local-name()='svg']", "//head/*[not(self::title)]",
    "//nav", "//footer", "//comment()", sep = " | "))
  xml2::xml_remove(drop)
  x <- as.character(doc)
  x <- gsub(">[ \t\r\n]+<", "><", x, perl = TRUE)
  gsub("[ \t\r\n]{2,}", " ", x, perl = TRUE)
}

# The parser a page goes through, to check that minifying changes nothing.
page_parser <- function(url) {
  if (grepl("/library$", url)) return(parse_library)
  if (grepl("/library/[^/]+/tags$", url)) { nm <- sub("^.*/library/([^/]+)/tags$", "\\1", url); return(function(h) parse_tags(h, nm)) }
  if (grepl("/search$", url)) return(parse_search_cards)
  NULL
}

is_weights_page <- function(url) startsWith(url, paste0(OLLAMA_SITE, "/library/")) && grepl("/blobs/[0-9a-f]+$", url)

# Model file page -> only the rows parse_weights_page() reads, in its layout.
reduce_weights_page <- function(x) {
  p <- parse_weights_page(x)
  e <- function(v) htmltools::htmlEscape(v)
  small <- paste0("<html><body><ul>",
    paste0('<li class="grid-cols-8"><div><div>', e(names(p$meta)), "</div></div><div>", e(unname(p$meta)), "</div></li>", collapse = ""),
    "</ul><ul>",
    paste0('<li class="grid-cols-8"><div><div>', e(p$tensors$name), "</div></div><div></div><div>", e(p$tensors$shape), "</div></li>", collapse = ""),
    "</ul></body></html>")
  if (!identical(p, parse_weights_page(small))) stop("Reducing changes the parse of a model file page")
  small
}

recorded <- new.env()
recorder <- function(specs) {
  out <- vector("list", length(specs))
  keys <- vapply(specs, request_key, "")
  todo <- which(!vapply(keys, exists, logical(1), envir = recorded, inherits = FALSE))
  if (length(todo)) {
    fresh <- live_transport_many(specs[todo])
    for (j in seq_along(todo)) {
      s <- specs[[todo[j]]]; r <- fresh[[j]]
      if (isTRUE(r$ok) && identical(s$type %||% "text", "text")) {
        if (is_weights_page(s$url)) {
          r$value <- reduce_weights_page(r$value)
        } else if (grepl("/blobs/", s$url)) {
          r$value <- substr(r$value, 1, HTTP$licence_chars)
        } else {
          small <- minify_html(r$value)
          p <- page_parser(s$url)
          if (!is.null(p) && !identical(p(r$value), p(small))) stop("Minifying changes the parse of ", s$url)
          r$value <- small
        }
      }
      assign(keys[todo[j]], r, envir = recorded)
    }
  }
  for (i in seq_along(specs)) out[[i]] <- get(keys[i], envir = recorded)
  out
}

client <- make_client("live", cache = NULL, transport_many = recorder)
summary_rows <- list()
for (o in DEMO_SEARCHES) {
  # Licence classes do not change which requests are made; accepting all of
  # them makes the "ranked" counts below cover every candidate.
  o$licence_classes <- names(LICENCE_CLASS_LABELS)
  res <- run_pipeline(o, client, tasks, patterns)
  v <- build_verdict(res, DEFAULT_WEIGHTS)
  summary_rows[[length(summary_rows) + 1]] <- data.frame(
    task = o$task, run_on = o$run_on, vram_gb = o$vram_gb %||% NA, ram_gb = o$ram_gb %||% NA,
    moe_only = isTRUE(o$moe_only), min_context = o$min_context %||% NA,
    ranked = nrow(res$models), pick = if (is.null(v)) NA else v$pick$name, tag = if (is.null(v)) NA else v$pick$tag)
}
summary_df <- do.call(rbind, summary_rows)
print(summary_df, row.names = FALSE)

keys <- sort(ls(recorded))
ok <- vapply(keys, function(k) isTRUE(get(k, envir = recorded)$ok), logical(1))
cat(sprintf("%d requests recorded, %d successful, %d failed (failed ones are not stored).\n", length(keys), sum(ok), sum(!ok)))
if (any(!ok)) print(vapply(keys[!ok], function(k) get(k, envir = recorded)$error, ""))
responses <- setNames(lapply(keys[ok], function(k) get(k, envir = recorded)$value), keys[ok])

fx <- list(captured_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
           searches = summary_df, responses = responses)
out <- file.path("demo", "fixtures.json.gz")
con <- gzfile(out, "wb")
writeLines(enc2utf8(as.character(jsonlite::toJSON(fx, auto_unbox = TRUE, null = "null", digits = NA, dataframe = "rows"))), con, useBytes = TRUE)
close(con)
cat(sprintf("Wrote %s (%s).\n", out, format_bytes(file.size(out))))
