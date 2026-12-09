NOW <- as.POSIXct("2026-12-08 12:00:00", tz = "UTC")

fake_transport <- function(table) {
  calls <- new.env(); calls$n <- 0L
  f <- function(url, query = list(), type = "json") {
    calls$n <- calls$n + 1L
    key <- demo_key(url, query)
    if (!is.null(table[[key]])) list(ok = TRUE, status = 200L, value = table[[key]])
    else if (identical(key, "boom")) list(ok = FALSE, status = 429L, value = NULL, error = "rate limit")
    else list(ok = FALSE, status = 404L, value = NULL, error = "not found")
  }
  attr(f, "calls") <- calls
  f
}

test_that("client caches successes and 404s but not transient failures", {
  cache <- cachem::cache_mem()
  n <- 0L
  tr <- function(url, query = list(), type = "json") {
    n <<- n + 1L
    if (grepl("ok", url)) list(ok = TRUE, status = 200L, value = list(a = 1))
    else if (grepl("missing", url)) list(ok = FALSE, status = 404L, value = NULL, error = "not found")
    else list(ok = FALSE, status = 429L, value = NULL, error = "rate limit")
  }
  cl <- make_client("live", cache = cache, transport = tr)
  cl$get("https://huggingface.co/ok"); r <- cl$get("https://huggingface.co/ok")
  expect_true(r$cached)
  cl$get("https://huggingface.co/missing"); cl$get("https://huggingface.co/missing")
  cl$get("https://huggingface.co/limited"); cl$get("https://huggingface.co/limited")
  expect_equal(n, 4L)                 # ok x1, missing x1, limited x2
  expect_equal(cl$stats$cache_hits, 2L)
  expect_length(cl$stats$errors, 2L)  # only the transient failures are reported
})

test_that("leaderboard ranks become percentiles; small boards are ignored", {
  lb_big <- lapply(1:11, function(i) list(rank = i, modelId = paste0("o/m", i), value = 100 - i, verified = i == 1))
  lb_small <- lapply(1:3, function(i) list(rank = i, modelId = paste0("o/m", i), value = 1))
  cl <- make_client("live", transport = fake_transport(list(
    `leaderboard:b/big` = lb_big, `leaderboard:b/small` = lb_small)))
  models <- data.frame(id = c("o/m1", "o/m6", "o/m11", "o/none"), stringsAsFactors = FALSE)
  evals <- data.frame(model_id = c("o/m1", "o/m6", "o/m1"), dataset_id = c("b/big", "b/big", "b/small"),
                      task_id = NA, value = 1, verified = FALSE, stringsAsFactors = FALSE)
  b <- benchmark_signal(models, evals, cl)
  expect_equal(b$score, c(1, 0.5, 0, NA))  # m11 is on the board without its own eval entry
  expect_equal(b$n_benchmarks, c(1L, 1L, 1L, 0L))
  expect_true(all(b$detail$dataset_id == "b/big"))
})

test_that("demo pipeline end to end: exclusions, scoring and verdict", {
  cl <- make_client("demo")
  res <- run_pipeline("text-generation", list(), cl, load_tasks(), load_licences(), now = NOW)
  expect_equal(res$pool_size, 21)
  ex <- setNames(res$excluded$exclusion_reason, res$excluded$id)
  expect_match(ex[["meta-llama/Llama-3.1-8B-Instruct"]], "conditional: llama3.1")
  expect_match(ex[["facebook/opt-125m"]], "review: other")
  expect_match(ex[["prism-ml/Ternary-Bonsai-2.5-27B-GGUF"]], "quantized")
  expect_equal(nrow(res$models), 16)
  expect_equal(sum(!is.na(res$models$bench_score)), 5)
  expect_length(res$meta$errors, 0)

  v <- build_verdict(res, DEFAULT_WEIGHTS, "conservative")
  expect_equal(v$pick$id, "deepseek-ai/DeepSeek-V3.2")
  expect_true(v$confidence %in% c("Low", "Moderate", "High"))
  expect_match(v$budget, "^Best option at or under 10B")
  expect_true(any(grepl("685.4B parameters", v$caveats)))
  # official instruct fine-tune by the same org is not flagged as third-party
  expect_false(any(grepl("Third-party derivative", v$caveats)))
  # ranking is complete and ordered
  expect_equal(v$ranked$rank, seq_len(nrow(v$ranked)))
  expect_true(all(diff(v$ranked$composite[v$ranked$eligible]) <= 1e-12))

  # changing weights re-scores without touching the network
  before <- cl$stats$requests
  v2 <- build_verdict(res, SCENARIOS[["popularity-led"]], "conservative")
  expect_equal(cl$stats$requests, before)
  expect_false(identical(v$pick$id, v2$pick$id) && identical(v$ranked$id, v2$ranked$id))

  # widening the licence classes brings Llama back in
  res2 <- run_pipeline("text-generation", list(licence_classes = c("permissive", "copyleft", "conditional")),
                       make_client("demo"), load_tasks(), load_licences(), now = NOW)
  expect_true("meta-llama/Llama-3.1-8B-Instruct" %in% res2$models$id)
})

test_that("verdict reports a tie and High confidence when warranted", {
  base <- list(n_evals = 0L, github_repo = NA_character_, github_stars = NA_real_, doc_score = 1,
               days_since_update = 10, bench_score = NA_real_)
  mk <- function(id, d, l, b) {
    m <- annotate_pool(parse_models(list(fake_model(id, downloads = d, likes = l))), load_licences())
    for (k in names(base)) m[[k]] <- base[[k]]
    m$bench_score <- b
    m$doc_checks <- I(list(c(licence_declared = TRUE)))
    m
  }
  models <- rbind(mk("o/best", 9e6, 9000, 0.99), mk("o/mid", 5e6, 2000, 0.5), mk("o/low", 1e5, 10, 0.1))
  res <- list(models = models, language_relevant = TRUE,
              bench_detail = data.frame(model_id = "o/best", dataset_id = "b/x", rank = 1, n = 50, pct = 0.99,
                                        value = 1, verified = TRUE))
  v <- build_verdict(res, DEFAULT_WEIGHTS)
  expect_equal(v$pick$id, "o/best")
  expect_equal(v$confidence, "High")
  expect_match(v$robustness, "4 of 4")

  tie <- models
  tie$downloads[2] <- tie$downloads[1]; tie$likes[2] <- tie$likes[1]; tie$bench_score[2] <- 0.98
  v2 <- build_verdict(utils::modifyList(res, list(models = tie)), DEFAULT_WEIGHTS)
  expect_match(v2$headline, "effectively tied")
})
