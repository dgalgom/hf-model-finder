test_that("pct_rank handles ties, NA and single values", {
  expect_equal(pct_rank(c(1, 2, 3)), c(0, 0.5, 1))
  expect_equal(pct_rank(c(5, 5, 1)), c(0.75, 0.75, 0))
  expect_equal(pct_rank(c(NA, 3, 1)), c(NA, 1, 0))
  expect_equal(pct_rank(c(NA, 7)), c(NA, 1))
  expect_true(all(is.na(pct_rank(c(NA_real_, NA_real_)))))
})

test_that("formatting helpers", {
  expect_equal(fmt_count(c(1500, 2.5e6, NA)), c("1.5k", "2.5M", "\u2013"))
  expect_equal(fmt_params(c(0.137, 7.6, NA)), c("137M", "7.6B", "unknown"))
  expect_equal(ordinal_pct(c(0.93)), "93rd percentile")
  expect_equal(ordinal_pct(0.11), "11th percentile")
  expect_equal(collapse_and(c("a", "b", "c")), "a, b and c")
})

test_that("licences are classified from the Hub identifier list", {
  lic <- load_licences()
  expect_equal(classify_licence(c("apache-2.0", "MIT", "cc-by-nc-4.0", "llama3.1", "gpl-3.0", "qwen", NA), lic),
               c("permissive", "permissive", "non-commercial", "conditional", "copyleft", "review", "review"))
  expect_true(all(lic$class %in% c("permissive", "copyleft", "conditional", "non-commercial", "review")))
  expect_false(anyDuplicated(lic$id) > 0)
})

test_that("task list is the official one with language relevance", {
  t <- load_tasks()
  expect_true(all(c("text-generation", "image-classification", "automatic-speech-recognition") %in% t$id))
  expect_true(t$language_relevant[t$id == "text-generation"])
  expect_false(t$language_relevant[t$id == "image-classification"])
  expect_true(t$language_relevant[t$id == "text-to-image"])
  expect_false("other" %in% t$id)
})

test_that("parse_model extracts licence, language, relations and size", {
  m <- parse_model(fake_model("org/a", relation = "quantized", base = "org/base", params_b = 8,
                              language = c("en", "zh"), extra_tags = c("arxiv:1", "dataset:x/y", "eval-results")))
  expect_equal(m$licence, "apache-2.0")
  expect_equal(m$language[[1]], c("en", "zh"))
  expect_equal(m$relation, "quantized")
  expect_equal(m$base_model, "org/base")
  expect_equal(m$params_b, 8)
  expect_true(m$has_paper && m$declares_datasets && m$eval_tag)
  # no card language -> only positive tag evidence is used
  raw <- fake_model("org/b", language = character())
  raw$cardData$language <- NULL
  expect_length(parse_model(raw)$language[[1]], 0)
  # gated "manual" -> TRUE
  expect_true(parse_model(fake_model("org/c", gated = "manual"))$gated)
})

test_that("parse_models de-duplicates and survives malformed items", {
  items <- list(fake_model("a/x"), fake_model("a/x"), list(nonsense = TRUE), fake_model("b/y"))
  df <- parse_models(items)
  expect_equal(df$id, c("a/x", "b/y"))
  expect_equal(nrow(parse_models(list())), 0)
})

test_that("eval results parse wrapped, flat and invalid entries", {
  items <- list(
    list(filename = "a.yaml", data = list(dataset = list(id = "cais/hle", task_id = "default"), value = 20.9, verifyToken = "tok")),
    list(dataset = list(id = "Idavidrein/gpqa", task_id = "gpqa_diamond"), value = 0.41),
    list(filename = "bad.yaml", error = "invalid"))
  e <- parse_eval_results(items)
  expect_equal(e$dataset_id, c("cais/hle", "Idavidrein/gpqa"))
  expect_equal(e$verified, c(TRUE, FALSE))
  expect_equal(nrow(parse_eval_results(NULL)), 0)
})

test_that("GitHub repo detection needs affinity with the model", {
  readme <- paste(
    '<img src="https://raw.githubusercontent.com/openai/gpt-oss/main/docs/gpt-oss-20b.svg">',
    "trained on the [harmony format](https://github.com/openai/harmony) and [harmony](https://github.com/openai/harmony)",
    "see https://github.com/openai/gpt-oss/tree/main and https://github.com/vllm-project/vllm")
  expect_equal(extract_github_repo(readme, "openai/gpt-oss-20b"), "openai/gpt-oss")
  expect_true(is.na(extract_github_repo("uses https://github.com/huggingface/transformers", "acme/thing")))
  expect_true(is.na(extract_github_repo("see https://github.com/someone/unrelated", "acme/thing")))
  expect_true(is.na(extract_github_repo(NA, "acme/thing")))
})

test_that("parallel batches work with the installed httr2 (pool was removed after 1.0.x)", {
  # httr2 1.0.x cannot mock parallel requests; without this the test would hit the network.
  skip_if_not("mock" %in% names(formals(httr2::req_perform_parallel)), "httr2 < 1.1 cannot mock parallel requests")
  httr2::local_mocked_responses(function(req) {
    if (grepl("missing", req$url)) return(httr2::response(404L))
    httr2::response_json(body = list(url = req$url))
  })
  specs <- list(list(url = paste0(HF_ENDPOINT, "/api/models/a/b")),
                list(url = paste0(HF_ENDPOINT, "/api/models/missing")))
  res <- live_transport_many(specs)
  expect_length(res, 2)
  expect_true(res[[1]]$ok)
  expect_equal(res[[1]]$value$url, specs[[1]]$url)
  expect_false(res[[2]]$ok)
  expect_equal(res[[2]]$status, 404L)
})

test_that("privacy notice reflects the evaluation mode and optional operator details", {
  off <- as.character(privacy_notice("off", 6, list(operator = "", contact = "")))
  expect_false(grepl("is run by", off, fixed = TRUE))
  expect_false(grepl("router.huggingface.co", off, fixed = TRUE))
  expect_match(off, "sets no cookies", fixed = TRUE)
  expect_match(off, "not legal advice", fixed = TRUE)
  byo <- as.character(privacy_notice("byo", 6, list(operator = "Acme <Labs>", contact = "privacy@example.org")))
  expect_match(byo, "router.huggingface.co", fixed = TRUE)
  expect_match(byo, "not stored, cached or logged", fixed = TRUE)
  expect_match(byo, "is run by Acme &lt;Labs&gt;.", fixed = TRUE)   # operator text is escaped
  expect_match(byo, "Contact: privacy@example.org", fixed = TRUE)
  expect_match(as.character(privacy_notice("server", 6, list(operator = "", contact = ""))), "billed to its account", fixed = TRUE)
})

test_that("the UI loads no fonts from third parties", {
  app <- readLines(file.path(app_root, "app.R"))
  expect_false(any(grepl("font_google", app, fixed = TRUE)))
  css <- readLines(file.path(app_root, "www", "fonts", "schibsted-grotesk.css"))
  urls <- regmatches(css, regexpr("url\\([^)]*\\)", css))
  expect_length(urls, 6)
  expect_true(all(startsWith(urls, "url(./")))
  files <- sub("^url\\(\\./(.*)\\)$", "\\1", urls)
  expect_true(all(file.exists(file.path(app_root, "www", "fonts", files))))
})
