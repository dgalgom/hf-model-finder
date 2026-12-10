app_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
options(omf.app_dir = app_root)
for (f in list.files(file.path(app_root, "R"), full.names = TRUE)) source(f, local = FALSE)

# Recorded pages from the demo snapshot (real ollama.com responses, see demo/PROVENANCE.md).
demo_responses <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      con <- gzfile(file.path(app_root, "demo", "fixtures.json.gz"), "rb")
      on.exit(close(con))
      cache <<- jsonlite::fromJSON(paste(readLines(con, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
                                   simplifyVector = FALSE)$responses
    }
    cache
  }
})
demo_page <- function(key) demo_responses()[[key]]

# A tag table shaped like parse_tags() output.
fake_tags <- function(tag, size_gb, context = 131072, latest = FALSE, cloud = FALSE) {
  n <- length(tag)
  data.frame(tag = tag, size_label = ifelse(is.na(size_gb), "", paste0(size_gb, "GB")), size_gb = size_gb,
             context_label = fmt_context(rep_len(context, n)), context = rep_len(context, n), input = "Text",
             latest = rep_len(latest, n), cloud = rep_len(cloud, n), stringsAsFactors = FALSE)
}
