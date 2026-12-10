tasks <- load_tasks()
pat <- load_licence_patterns()
demo_run <- function(...) run_pipeline(list(...), make_client("demo"), tasks, pat)

test_that("the default demo search ranks local chat models", {
  r <- demo_run()
  expect_equal(r$run_on, "local")
  expect_length(r$meta$errors, 0)
  expect_gt(nrow(r$models), 5)
  expect_true(all(!is.na(r$models$tag)))
  expect_true(all(r$models$licence_class %in% DEFAULT_OPTIONS$licence_classes))
  expect_false(any(unlist(r$models$capabilities) %in% c("embedding", "decision")))
  expect_true(all(!is.na(r$excluded$exclusion_reason)))
  expect_equal(nrow(r$models) + nrow(r$excluded), r$pool_size)
  expect_equal(r$applicable, c("downloads", "context"))
})

test_that("non-commercial licences are excluded whatever the licence choice", {
  r <- demo_run(enrich_n = 60L, min_pulls = 0, licence_classes = names(LICENCE_CLASS_LABELS))
  expect_false(any(r$models$licence_class == "non-commercial"))
  expect_true(any(grepl("^non-commercial licence", r$excluded$exclusion_reason)))
})

test_that("a memory limit keeps only tags whose download fits", {
  r <- demo_run(memory_gb = 8, enrich_n = 60L, min_pulls = 0)
  expect_true(all(r$models$tag_size_gb <= 8))
  expect_true(any(grepl("fits in 8", r$excluded$exclusion_reason)))
})

test_that("cloud searches rank cloud models with usage tiers and API names", {
  r <- demo_run(run_on = "cloud", enrich_n = 60L, min_pulls = 0, licence_classes = names(LICENCE_CLASS_LABELS), prefer = "tools")
  expect_gt(nrow(r$models), 5)
  expect_true(all(r$models$cloud))
  expect_true(all(grepl("(:|-)cloud$", r$models$tag)))
  expect_true(all(r$models$usage %in% names(PRICE_TIERS)))
  expect_gt(mean(!is.na(r$models$api_name)), 0.8)
  expect_equal(r$applicable, c("downloads", "tasks", "context", "price"))
})

test_that("the keyword filter applies before ranking", {
  r <- demo_run(keyword = "qwen")
  expect_true(all(grepl("qwen", r$models$name)))
  expect_true(all(grepl("qwen", r$excluded$name)))
})
