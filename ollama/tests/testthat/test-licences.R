pat <- load_licence_patterns()
cls <- function(txt) classify_licence_text(txt, pat)$class

test_that("licence titles map to classes", {
  expect_equal(cls("Apache License\nVersion 2.0, January 2004"), "permissive")
  expect_equal(cls("MIT License\n\nCopyright (c) 2023 DeepSeek"), "permissive")
  expect_equal(cls("LLAMA 3.1 COMMUNITY LICENSE AGREEMENT"), "conditional")
  expect_equal(cls("Gemma Terms of Use\nLast modified: March 24, 2025"), "conditional")
  expect_equal(cls("Attribution-NonCommercial 4.0 International"), "non-commercial")
  expect_equal(cls("Some bespoke terms nobody has seen before"), "review")
  expect_equal(cls(""), "review")
})

test_that("a model gets its most restrictive licence and use policies are set aside", {
  m <- classify_model_licence(c("Apache License Version 2.0", "Attribution-NonCommercial 4.0 International"), pat)
  expect_equal(m$class, "non-commercial")
  aup <- "Llama 3.2 Acceptable Use Policy\nMeta is committed to..."
  expect_equal(classify_model_licence(c("LLAMA 3.2 COMMUNITY LICENSE AGREEMENT", aup), pat)$class, "conditional")
  expect_equal(classify_model_licence(aup, pat)$label, "Only a use policy published")
  expect_equal(classify_model_licence(character(), pat)$label, "No licence published")
})
