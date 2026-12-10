test_that("text helpers handle the formats ollama.com uses", {
  expect_equal(squish("46.4M  Pulls "), "46.4M Pulls")
  expect_equal(parse_count(c("46.4M", "1.2K", "950", "2B", NA)), c(46.4e6, 1200, 950, 2e9, NA))
  expect_equal(parse_size_gb(c("5.2GB", "350MB", "6.6GB - 9.5GB", "", NA)), c(5.2, 0.35, 9.5, NA, NA))
  expect_equal(parse_context(c("128K", "1M", "8K", "")), c(131072, 1048576, 8192, NA))
  expect_equal(fmt_context(131072), "128K")
  expect_true(valid_name("qwen3:8b") && valid_name("gpt-oss") && !valid_name("../etc") && !valid_name("a b"))
  t <- parse_page_time("Oct 10, 2025 8:18 PM UTC")
  expect_equal(format(t, "%Y-%m-%d %H:%M", tz = "UTC"), "2025-10-10 20:18")
})

test_that("the library page parses into one row per model", {
  lib <- parse_library(demo_page("https://ollama.com/library"))
  expect_gt(nrow(lib), 200)
  expect_false(anyNA(lib$pulls))
  expect_false(anyNA(lib$n_tags))
  expect_false(anyNA(lib$updated))
  expect_false(anyDuplicated(lib$name) > 0)
  expect_true(all(valid_name(lib$name)))
  expect_gt(sum(lib$cloud), 10)
  caps <- unique(unlist(lib$capabilities))
  expect_true(all(c("tools", "thinking", "vision", "embedding") %in% caps))
  expect_error(parse_library("<html><body><p>nothing</p></body></html>"), "layout may have changed")
})

test_that("a tags page gives size, context and the default tag", {
  t <- parse_tags(demo_page("https://ollama.com/library/deepseek-r1/tags"), "deepseek-r1")
  expect_gt(nrow(t), 5)
  expect_true(all(startsWith(t$tag, "deepseek-r1:")))
  expect_true(any(t$latest))
  local <- t[!t$cloud, ]
  expect_false(anyNA(local$size_gb))
  expect_false(anyNA(t$context))
  # Cloud tags have no download size.
  g <- parse_tags(demo_page("https://ollama.com/library/gpt-oss/tags"), "gpt-oss")
  expect_true(any(g$cloud))
  expect_true(all(is.na(g$size_gb[g$cloud])))
})

test_that("cloud search cards give usage tiers and the next page", {
  p1 <- parse_search_cards(demo_page("https://ollama.com/search?c=cloud"))
  expect_equal(nrow(p1$cards), 20)
  expect_equal(p1$next_page, 2L)
  expect_true(all(p1$cards$usage %in% names(PRICE_TIERS)))
  p2 <- parse_search_cards(demo_page("https://ollama.com/search?page=2&c=cloud [HX-Request: true]"))
  expect_gt(nrow(p2$cards), 0)
  expect_true(is.na(p2$next_page))
})

test_that("licence layers are read from a registry manifest", {
  dg <- function(ch) paste0("sha256:", strrep(ch, 64))
  m <- list(layers = list(
    list(mediaType = "application/vnd.ollama.image.model", digest = dg("a")),
    list(mediaType = "application/vnd.ollama.image.license", digest = dg("b")),
    list(mediaType = "application/vnd.ollama.image.license", digest = dg("c")),
    list(mediaType = "application/vnd.ollama.image.license", digest = "sha256:../../etc")))
  # Malformed digests are dropped, so they never reach a URL.
  expect_equal(licence_digests(m), c(dg("b"), dg("c")))
  expect_length(licence_digests(list(layers = list())), 0)
})
