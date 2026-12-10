test_that("uploaded CSVs are validated", {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(input = c("a", "b", NA), expected = c("x", "y", "z")), f, row.names = FALSE)
  d <- read_eval_csv(f, "chat")
  expect_equal(nrow(d$data), 2)
  expect_match(d$warnings, "dropped")
  utils::write.csv(data.frame(text_a = "a", text_b = "b"), f, row.names = FALSE)
  expect_match(read_eval_csv(f, "embed")$errors, "Missing column")
  utils::write.csv(data.frame(text_a = "a", text_b = "b", score = "high"), f, row.names = FALSE)
  expect_match(read_eval_csv(f, "embed")$errors, "numeric")
})

test_that("text metrics behave as documented", {
  expect_equal(token_f1("The Lisbon", "lisbon"), 1)
  expect_equal(token_f1("Paris", "Lisbon"), 0)
  expect_equal(rouge_l("a b c d", "a c d"), rouge_l("a c d", "a b c d"))
  expect_equal(cosine(c(1, 0), c(0, 1)), 0)
})

test_that("evaluation runs end to end with the test doubles", {
  d <- data.frame(input = paste("question", 1:12), expected = paste("answer", 1:12))
  ev <- run_evaluation(c("m1:8b", "m2:7b"), "chat", d, "cloud", list(), post_many = fake_post_many(d))
  expect_equal(nrow(ev$summary), 2)
  expect_true(all(ev$summary$answered == 12))
  expect_equal(ev$primary, "token_f1")
  expect_true(all(c("m1:8b", "m2:7b") %in% names(ev$examples)))
  txt <- eval_alignment(ev, "m1", c("m1:8b" = "m1", "m2:7b" = "m2"))
  expect_match(txt, "On your 12 examples")
  e <- data.frame(text_a = c("a", "b", "c", "d"), text_b = c("w", "x", "y", "z"), score = 1:4)
  ee <- run_evaluation("emb:v1", "embed", e, "local", list(), post_many = fake_post_many(e))
  expect_equal(ee$primary, "spearman")
  expect_equal(ee$summary$answered, 4)
})

test_that("models map to names the evaluation target serves", {
  r <- data.frame(name = "gpt-oss", tag = "gpt-oss:20b-cloud", api_name = "gpt-oss:20b")
  expect_equal(eval_model_name(r, "cloud", "gpt-oss:20b")$name, "gpt-oss:20b")
  expect_true(is.na(eval_model_name(r, "cloud", "other")$name))
  l <- data.frame(name = "qwen3", tag = "qwen3:8b", api_name = NA)
  expect_equal(eval_model_name(l, "local", c("qwen3:8b", "x"))$name, "qwen3:8b")
  expect_match(eval_model_name(l, "local", "x")$reason, "ollama pull qwen3:8b")
})

test_that("API keys are only checked for obvious mistakes", {
  expect_true(looks_like_api_key("0123456789abcdef0123456789abcdef.ABCDEFGH"))
  expect_false(looks_like_api_key("short"))
  expect_false(looks_like_api_key("has a space in the middle of it"))
})
