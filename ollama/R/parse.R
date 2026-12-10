# Parsers for ollama.com pages and registry manifests.
#
# ollama.com has no catalog API, so the catalog is read from the public pages.
# Each parser relies on the structure checked on 10 Dec 2026 (see
# docs in README "Data sources") and fails loudly rather than guessing: if the
# markup changes, parse_library() stops with a clear error instead of
# returning a silently wrong catalog.

CAPABILITY_BADGE_CLASS <- "bg-indigo-50"   # tools, thinking, vision, embedding, decision, audio
CLOUD_BADGE_CLASS <- "bg-cyan-50"
SIZE_BADGE_CLASS <- "bg-[#ddf4ff]"

# Text with non-breaking spaces and runs of white space collapsed.
squish <- function(x) trimws(gsub("[[:space:]\u00a0]+", " ", x))

xml_text1 <- function(node, xpath) {
  n <- xml2::xml_find_first(node, xpath)
  if (inherits(n, "xml_missing")) NA_character_ else squish(xml2::xml_text(n))
}

badges_of <- function(node, cls) {
  b <- xml2::xml_find_all(node, sprintf(".//span[contains(@class, 'rounded-md') and contains(@class, '%s')]", cls))
  trimws(xml2::xml_text(b))
}

# GET /library: every model in the official library, with its description,
# capability badges, size labels, pulls, number of tags and last update.
parse_library <- function(html) {
  doc <- xml2::read_html(html)
  items <- xml2::xml_find_all(doc, "//li[a[starts-with(@href, '/library/')]/div/h2]")
  if (!length(items)) stop("Could not read the Ollama library page: its layout may have changed.", call. = FALSE)
  rows <- lapply(items, function(li) {
    a <- xml2::xml_find_first(li, "./a")
    name <- sub("^/library/", "", xml2::xml_attr(a, "href"))
    meta <- xml2::xml_find_all(li, ".//p[contains(@class, 'text-neutral-500')]/span")
    meta_txt <- squish(xml2::xml_text(meta))
    pulls <- sub("\\s*Pulls$", "", meta_txt[grepl("Pulls$", meta_txt)][1])
    tags <- sub("\\s*Tags?$", "", meta_txt[grepl("Tags?$", meta_txt)][1])
    upd <- xml2::xml_attr(meta[grepl("^Updated", meta_txt)][1], "title")
    caps <- badges_of(li, CAPABILITY_BADGE_CLASS)
    list(name = name,
         description = xml_text1(li, ".//p[contains(@class, 'break-words')]"),
         capabilities = caps,
         cloud = length(badges_of(li, CLOUD_BADGE_CLASS)) > 0,
         sizes = badges_of(li, SIZE_BADGE_CLASS),
         pulls = parse_count(pulls), n_tags = parse_count(tags),
         updated = parse_page_time(upd %||% NA))
  })
  rows <- rows[vapply(rows, function(r) valid_name(r$name), logical(1))]
  data.frame(
    name = vapply(rows, `[[`, "", "name"),
    description = vapply(rows, function(r) r$description %||% NA_character_, ""),
    capabilities = I(lapply(rows, `[[`, "capabilities")),
    cloud = vapply(rows, `[[`, logical(1), "cloud"),
    sizes = I(lapply(rows, `[[`, "sizes")),
    pulls = vapply(rows, `[[`, numeric(1), "pulls"),
    n_tags = vapply(rows, `[[`, numeric(1), "n_tags"),
    updated = do.call(base::c, lapply(rows, `[[`, "updated")),
    stringsAsFactors = FALSE)
}

# GET /library/{name}/tags: one row per tag with its download size ("-" for
# cloud tags), context window, input types and whether it is the default tag.
parse_tags <- function(html, name) {
  doc <- xml2::read_html(html)
  rows <- xml2::xml_find_all(doc, "//div[contains(@class, 'md:flex')][.//input[contains(@class, 'command')]]")
  out <- lapply(rows, function(r) {
    tag <- xml2::xml_attr(xml2::xml_find_first(r, ".//input[contains(@class, 'command')]"), "value")
    cells <- xml2::xml_find_all(r, ".//div[contains(@class, 'grid-cols-12')]/*[contains(@class, 'col-span-2')]")
    txt <- squish(xml2::xml_text(cells))
    latest <- length(xml2::xml_find_all(r, ".//span[contains(@class, 'rounded-full') and normalize-space(.)='latest']")) > 0
    list(tag = tag, size = txt[1] %||% NA, context = txt[2] %||% NA, input = txt[3] %||% NA, latest = latest)
  })
  out <- out[vapply(out, function(x) valid_name(x$tag) && startsWith(x$tag, paste0(name, ":")), logical(1))]
  if (!length(out)) {
    return(data.frame(tag = character(), size_label = character(), size_gb = numeric(), context_label = character(),
                      context = numeric(), input = character(), latest = logical(), cloud = logical(), stringsAsFactors = FALSE))
  }
  d <- data.frame(
    tag = vapply(out, `[[`, "", "tag"),
    size_label = vapply(out, function(x) as.character(x$size), ""),
    context_label = vapply(out, function(x) as.character(x$context), ""),
    input = vapply(out, function(x) as.character(x$input), ""),
    latest = vapply(out, `[[`, logical(1), "latest"),
    stringsAsFactors = FALSE)
  d$size_gb <- parse_size_gb(d$size_label)
  d$context <- parse_context(d$context_label)
  d$cloud <- grepl("(:|-)cloud$", d$tag)
  d <- d[!duplicated(d$tag), , drop = FALSE]
  d[, c("tag", "size_label", "size_gb", "context_label", "context", "input", "latest", "cloud")]
}

# GET /search?c=cloud (and its htmx pages): cloud cards carry the usage tier
# ("Low usage" ... "Extra High usage") and the context window.
parse_search_cards <- function(html) {
  doc <- xml2::read_html(html)
  cards <- xml2::xml_find_all(doc, "//li[a[starts-with(@href, '/library/')]/div/h2]")
  rows <- lapply(cards, function(li) {
    name <- sub("^/library/", "", xml2::xml_attr(xml2::xml_find_first(li, "./a"), "href"))
    usage <- xml2::xml_attr(xml2::xml_find_first(li, ".//span[contains(@title, 'usage')]"), "title")
    ctx <- xml_text1(li, ".//span[@title='Context window']")
    list(name = name, usage = usage, context_label = ctx)
  })
  rows <- rows[vapply(rows, function(r) valid_name(r$name), logical(1))]
  nxt <- xml2::xml_attr(xml2::xml_find_first(doc, "//*[@hx-get][contains(@hx-get, 'page=')]"), "hx-get")
  list(
    cards = data.frame(name = vapply(rows, `[[`, "", "name"),
                       usage = vapply(rows, function(r) r$usage %||% NA_character_, ""),
                       context_label = vapply(rows, function(r) r$context_label %||% NA_character_, ""),
                       stringsAsFactors = FALSE),
    next_page = if (is.na(nxt)) NA_integer_ else as.integer(sub(".*page=([0-9]+).*", "\\1", nxt)))
}

# Registry manifest -> digests of the licence files (zero, one or several).
licence_digests <- function(manifest) {
  layers <- manifest[["layers"]] %||% list()
  d <- vapply(layers, function(l) if (identical(l[["mediaType"]], "application/vnd.ollama.image.license")) as.character(l[["digest"]]) else NA_character_, "")
  d <- d[!is.na(d)]
  d[grepl("^sha256:[0-9a-f]{64}$", d)]
}
