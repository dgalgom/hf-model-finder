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
  expect_equal(r$applicable, c("downloads", "context", "speed"))
})

test_that("non-commercial licences are excluded whatever the licence choice", {
  r <- demo_run(enrich_n = 60L, min_pulls = 0, licence_classes = names(LICENCE_CLASS_LABELS))
  expect_false(any(r$models$licence_class == "non-commercial"))
  expect_true(any(grepl("^non-commercial licence", r$excluded$exclusion_reason)))
})

test_that("VRAM + RAM limits the estimated memory, and dense tags must fit in VRAM", {
  r <- demo_run(vram_gb = 8, ram_gb = 16, enrich_n = 60L, min_pulls = 0)
  m <- r$models
  expect_gt(nrow(m), 5)
  expect_true(all(!is.na(m$mem_gb)))
  expect_true(all(m$mem_gb <= 24))
  expect_true(all(m$mem_gb[!m$moe] <= 8))
  expect_true(all(m$mem_low_gb <= m$mem_gb))
  expect_true(all(m$mem_gb >= m$tag_size_gb))
  expect_equal(m$vram_share, pmin(1, 8 / m$mem_gb))
  expect_true(all(m$active_b <= m$total_b + 1e-9))
  expect_true(any(grepl("^dense model larger than your 8", r$excluded$exclusion_reason)))
  expect_equal(r$opts$ctx_plan, 4096)
})

test_that("the mixture-of-experts filter keeps only MoE tags", {
  r <- demo_run(vram_gb = 8, ram_gb = 32, moe_only = TRUE, enrich_n = 60L, min_pulls = 0)
  expect_gt(nrow(r$models), 2)
  expect_true(all(r$models$moe))
  expect_true(all(r$models$active_b < r$models$total_b))
  expect_true(any(r$excluded$exclusion_reason == "no mixture-of-experts tag"))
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
