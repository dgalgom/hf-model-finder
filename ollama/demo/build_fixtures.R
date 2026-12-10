# Rebuilds demo/fixtures.json.gz: the recorded responses behind the offline demo
# (OMF_DEMO=1). Run from the app folder:  Rscript demo/build_fixtures.R
#
# It runs the searches listed in DEMO_SEARCHES against live ollama.com and
# registry.ollama.ai, records every successful response, and stores:
#   - HTML pages minified (scripts, styles, SVG icons and comments removed,
#     white space between tags dropped). The parsers are checked to give
#     identical results on the original and the minified page before a page
#     is stored.
#   - licence files cut to HTTP$licence_chars characters, the most the app reads.
#   - JSON responses (registry manifests, the cloud model list) unchanged.
# Requests the demo searches do not make are answered with "not available in
# demo data" (see demo/PROVENANCE.md for what that means in the app).

options(omf.app_dir = normalizePath("."))
for (f in list.files("R", full.names = TRUE)) source(f)

tasks <- load_tasks()
patterns <- load_licence_patterns()

DEMO_SEARCHES <- c(
  # Every task, both targets, the widest analysis the app offers.
  unlist(lapply(tasks$id, function(t) lapply(c("local", "cloud"), function(r)
    list(task = t, run_on = r, enrich_n = 60L, min_pulls = 0))), recursive = FALSE),
  # Common memory limits for the generative tasks.
  unlist(lapply(c("chat", "tools", "thinking", "vision"), function(t) lapply(c(4, 8, 16, 32), function(m)
    list(task = t, run_on = "local", enrich_n = 60L, min_pulls = 0, memory_gb = m))), recursive = FALSE),
  list(list(task = "embedding", run_on = "local", enrich_n = 60L, min_pulls = 0, memory_gb = 1)),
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
        if (grepl("/blobs/", s$url)) {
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
    task = o$task, run_on = o$run_on, memory_gb = o$memory_gb %||% NA, min_context = o$min_context %||% NA,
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
