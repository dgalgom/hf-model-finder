snip_row <- function(id = "org/model", library = "transformers", warm = TRUE, task = "text-generation",
                     tags = character(), auto_model = "AutoModelForCausalLM", gguf = character(),
                     params_b = 7, gated = FALSE, mask = NA) {
  m <- fake_model(id, params_b = params_b, gated = gated, extra_tags = tags)
  m$library_name <- library
  m$pipeline_tag <- task
  if (warm) m$inference <- "warm"
  if (!is.na(auto_model)) m$transformersInfo <- list(auto_model = auto_model)
  if (!is.na(mask)) m$mask_token <- mask
  r <- annotate_pool(parse_models(list(m)), load_licences())
  r$gguf_files <- I(list(gguf))
  r
}

all_variants <- function() {
  tasks <- load_tasks()$id
  out <- list()
  for (task in tasks) {
    out[[length(out) + 1]] <- list(task = task, row = snip_row(task = task, tags = "conversational"))
    out[[length(out) + 1]] <- list(task = task, row = snip_row(task = task, auto_model = "AutoModelForSeq2SeqLM"))
  }
  c(out, list(
    list(task = "text-generation", row = snip_row(tags = character())),            # non-chat LLM
    list(task = "feature-extraction", row = snip_row(library = "sentence-transformers", task = "feature-extraction")),
    list(task = "text-ranking", row = snip_row(library = "sentence-transformers", task = "text-ranking")),
    list(task = "text-to-image", row = snip_row(library = "diffusers", task = "text-to-image")),
    list(task = "image-to-image", row = snip_row(library = "diffusers", task = "image-to-image")),
    list(task = "text-generation", row = snip_row(library = "llama.cpp", tags = "gguf",
                                                 gguf = c("m-BF16.gguf", "m-Q4_K_M.gguf", "mmproj-m.gguf"))),
    list(task = "text-generation", row = snip_row(library = "llama.cpp", tags = "gguf")),
    list(task = "image-classification", row = snip_row(library = "timm", task = "image-classification", auto_model = NA)),
    list(task = "fill-mask", row = snip_row(task = "fill-mask", mask = "<mask>"))
  ))
}

test_that("strategies and file choice", {
  expect_equal(local_strategy(snip_row(library = "sentence-transformers", task = "text-ranking"), "text-ranking"), "cross_encoder")
  expect_equal(local_strategy(snip_row(library = "sentence-transformers", task = "sentence-similarity"), "sentence-similarity"), "sentence_transformers")
  expect_equal(local_strategy(snip_row(task = "summarization", auto_model = "AutoModelForSeq2SeqLM"), "summarization"), "seq2seq")
  expect_equal(local_strategy(snip_row(task = "translation", auto_model = "AutoModelForQuestionAnswering"), "translation"), "automodel")
  expect_equal(local_strategy(snip_row(library = "timm", auto_model = NA), "image-classification"), "download")
  expect_equal(pick_gguf_file(c("m-BF16.gguf", "m-Q8_0.gguf", "m-Q4_K_M.gguf", "mmproj-m-Q4_K_M.gguf")), "m-Q4_K_M.gguf")
  expect_true(is.na(pick_gguf_file(c("mmproj-x.gguf"))))
})

test_that("hosted mode needs a provider and a supported task, else falls back to local", {
  served <- snip_row(warm = TRUE)
  expect_true(snippet_modes(served, "text-generation")[["hosted"]])
  expect_false(snippet_modes(served, "depth-estimation")[["hosted"]])
  expect_false(snippet_modes(snip_row(warm = FALSE), "text-generation")[["hosted"]])
  code <- build_snippet(snip_row(warm = FALSE), "text-generation", "python", "hosted")
  expect_match(code, "runs on your machine", fixed = TRUE)
  expect_match(build_snippet(served, "text-generation", "r", "hosted"), "router.huggingface.co/v1/chat/completions", fixed = TRUE)
  expect_match(build_snippet(served, "feature-extraction", "python", "hosted"), "/v1/embeddings", fixed = TRUE)
  expect_match(build_snippet(snip_row(params_b = 685), "text-generation", "python", "local"), "WARNING: 685.0B parameters")
  expect_match(build_snippet(snip_row(gated = "manual"), "text-generation", "r", "local"), "Gated model")
})

test_that("every generated R snippet parses", {
  for (v in all_variants()) for (mode in c("hosted", "local")) {
    code <- build_snippet(v$row, v$task, "r", mode)
    res <- tryCatch({ parse(text = code); TRUE }, error = function(e) conditionMessage(e))
    expect(isTRUE(res), sprintf("R snippet for %s / %s / %s failed to parse: %s", v$task, v$row$library, mode, res))
  }
})

test_that("every generated Python snippet compiles and binds to the real client signatures", {
  py <- Sys.which("python3")
  skip_if(!nzchar(py), "python3 not available")
  ok <- system2(py, c("-c", shQuote("import huggingface_hub, transformers")), stdout = FALSE, stderr = FALSE) == 0
  skip_if(!ok, "huggingface_hub / transformers not installed for the semantic check")
  dir <- tempfile("snips"); dir.create(dir)
  files <- character()
  for (v in all_variants()) for (mode in c("hosted", "local")) {
    f <- file.path(dir, sprintf("%03d_%s_%s.py", length(files), gsub("[^a-z0-9]", "_", v$task), mode))
    writeLines(build_snippet(v$row, v$task, "python", mode), f)
    files <- c(files, f)
  }
  checker <- file.path(app_root, "tests", "python", "check_snippets.py")
  out <- system2(py, c(shQuote(checker), shQuote(files)), stdout = TRUE, stderr = TRUE)
  out <- out[grepl("^(OK|FAIL) ", out)]
  expect_length(out, length(files))
  fails <- out[startsWith(out, "FAIL")]
  expect(length(fails) == 0, paste(c("Python snippet failures:", fails), collapse = "\n"))
})

test_that("R hosted snippets handle real-shaped API responses", {
  withr_env <- Sys.getenv("HF_TOKEN"); on.exit(Sys.setenv(HF_TOKEN = withr_env))
  Sys.setenv(HF_TOKEN = "hf_test")
  served <- snip_row(warm = TRUE)

  chat <- build_snippet(served, "text-generation", "r", "hosted")
  mock_chat <- function(req) {
    body <- req$body$data
    stopifnot(identical(body$model, "org/model"), req$url == "https://router.huggingface.co/v1/chat/completions")
    httr2::response_json(body = list(choices = list(list(message = list(role = "assistant", content = "mocked reply")))))
  }
  out <- capture.output(httr2::with_mocked_responses(mock_chat, eval(parse(text = chat), envir = new.env())))
  expect_match(paste(out, collapse = ""), "mocked reply")

  emb <- build_snippet(served, "feature-extraction", "r", "hosted")
  mock_emb <- function(req) httr2::response_json(body = list(data = list(
    list(embedding = list(1, 0)), list(embedding = list(0.8, 0.6)), list(embedding = list(0, 1)))))
  out <- capture.output(httr2::with_mocked_responses(mock_emb, eval(parse(text = emb), envir = new.env())))
  expect_true(any(grepl("0.8", out)))
})

test_that("snippets embed the model id safely and use the exact GGUF file", {
  g <- snip_row(library = "llama.cpp", tags = "gguf", gguf = c("x-BF16.gguf", "x-Q4_K_M.gguf"))
  expect_match(build_snippet(g, "text-generation", "python", "local"), 'filename="x-Q4_K_M.gguf"', fixed = TRUE)
  expect_match(build_snippet(g, "text-generation", "r", "local"), 'filename = "x-Q4_K_M.gguf"', fixed = TRUE)
  weird <- snip_row(id = 'org/a"b')
  expect_silent(parse(text = build_snippet(weird, "text-generation", "r", "local")))
})
