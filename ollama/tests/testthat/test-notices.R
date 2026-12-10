test_that("the privacy notice reflects the evaluation settings", {
  on <- as.character(privacy_notice(cache_hours = 6, info = list(operator = "", contact = ""), cloud_eval = TRUE, local_eval = FALSE))
  off <- as.character(privacy_notice(cache_hours = 6, info = list(operator = "Acme", contact = "x@example.org"), cloud_eval = FALSE, local_eval = FALSE))
  expect_match(on, "API key")
  expect_false(grepl("API key", off))
  expect_match(off, "run by Acme")
  expect_match(on, "not made, endorsed or supported by Ollama")
})
