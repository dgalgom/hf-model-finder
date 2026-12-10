res <- run_pipeline(list(enrich_n = 60L, min_pulls = 0), make_client("demo"), load_tasks(), load_licence_patterns())

test_that("the verdict names an eligible pick and explains it", {
  v <- build_verdict(res, DEFAULT_WEIGHTS)
  expect_true(v$pick$eligible)
  expect_equal(v$pick$name, v$ranked$name[1])
  expect_true(v$confidence %in% c("High", "Moderate", "Low"))
  expect_match(v$why, "^Main drivers: ")
  expect_equal(nrow(v$robustness_table), length(SCENARIOS))
  expect_true(any(grepl("not the quality of the answers", v$caveats)))
  # Contributions add up to the composite (no missing evidence here).
  expect_equal(unname(sum(v$contrib[v$pick$name, ]) + v$imputed[[v$pick$name]]), v$pick$composite)
  expect_equal(unname(v$weights[c("tasks", "price")]), c(0, 0))
})

test_that("weights change the ranking without new requests", {
  a <- build_verdict(res, c(downloads = 1, tasks = 0, context = 0, price = 0))
  b <- build_verdict(res, c(downloads = 0, tasks = 0, context = 1, price = 0))
  expect_equal(a$pick$name, a$ranked$name[which.max(a$ranked$pulls)])
  expect_equal(max(b$ranked$tag_context[b$ranked$eligible]), b$pick$tag_context)
})

test_that("an empty result gives no verdict", {
  empty <- res; empty$models <- res$models[0, ]
  expect_null(build_verdict(empty, DEFAULT_WEIGHTS))
})
