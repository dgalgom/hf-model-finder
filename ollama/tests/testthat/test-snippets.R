row <- data.frame(name = "qwen3", tag = "qwen3:8b", api_name = NA_character_)
crow <- data.frame(name = "gpt-oss", tag = "gpt-oss:20b-cloud", api_name = "gpt-oss:20b")

test_that("every language and mode produces code with the right model name", {
  for (kind in c("chat", "embed")) for (lang in SNIPPET_LANGS) {
    loc <- build_snippet(row, kind, lang, "local")
    expect_match(loc, "qwen3:8b", fixed = TRUE)
    cl <- build_snippet(crow, kind, lang, "cloud")
    if (lang %in% c("python", "r", "curl")) {
      expect_match(cl, "gpt-oss:20b'|gpt-oss:20b\\\"|gpt-oss:20b\"")
      expect_match(cl, "OLLAMA_API_KEY", fixed = TRUE)
    }
  }
  expect_match(build_snippet(crow, "chat", "cli", "local"), "ollama signin && ollama pull gpt-oss:20b-cloud", fixed = TRUE)
  expect_match(build_snippet(row, "decision", "python", "local"), "--ask", fixed = TRUE)
})

test_that("R snippets parse and Python snippets compile", {
  for (kind in c("chat", "embed")) for (mode in c("local", "cloud")) {
    r <- if (mode == "cloud") crow else row
    expect_silent(parse(text = build_snippet(r, kind, "r", mode)))
    py <- Sys.which("python3")
    if (nzchar(py)) {
      f <- tempfile(fileext = ".py"); writeLines(build_snippet(r, kind, "python", mode), f)
      expect_equal(system2(py, c("-m", "py_compile", f), stdout = FALSE, stderr = FALSE), 0)
    }
  }
})

test_that("the snippet kind follows the task", {
  t <- load_tasks()
  expect_equal(snippet_kind("embedding", t), "embed")
  expect_equal(snippet_kind("decision", t), "decision")
  expect_equal(snippet_kind("vision", t), "chat")
})

test_that("the server snippet switches the model with placeholders the browser fills", {
  row <- data.frame(name = "deepseek-r1", tag = "deepseek-r1:14b", api_name = NA)
  code <- build_snippet(row, "chat", "ssh", "local")
  expect_match(code, "ssh user@server", fixed = TRUE)
  expect_match(code, "ollama pull deepseek-r1:14b", fixed = TRUE)
  expect_match(code, "ollama stop CURRENT_MODEL", fixed = TRUE)
  expect_match(code, '"keep_alive": -1', fixed = TRUE)
  expect_match(code, "Base Model: deepseek-r1:14b", fixed = TRUE)
  expect_identical(snippet_ext("ssh"), ".sh")
  # Every command line parses as shell.
  bash <- Sys.which("bash")
  if (nzchar(bash)) {
    f <- tempfile(fileext = ".sh"); writeLines(code, f)
    expect_equal(system2(bash, c("-n", f), stdout = FALSE, stderr = FALSE), 0)
  }
})
