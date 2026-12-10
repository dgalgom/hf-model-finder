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
