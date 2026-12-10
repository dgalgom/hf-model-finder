tags <- fake_tags(
  c("m:latest", "m:8b", "m:8b-q8_0", "m:4b", "m:70b", "m:cloud", "m:8b-mlx"),
  c(5, 5, 9, 2.5, 43, NA, 5.5),
  context = c(32768, 32768, 32768, 32768, 131072, 262144, 32768),
  latest = c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE),
  cloud = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE))

test_that("quantized and platform-specific tags are recognised", {
  expect_true(all(is_quant_tag(c("m:8b-q4_K_M", "m:8b-q8_0", "m:fp16", "m:8b-bf16", "m:8b-mxfp8", "m:8b-nvfp4", "m:4b-it-qat", "m:8b-mlx", "m:iq2_xs"))))
  expect_false(any(is_quant_tag(c("m:8b", "m:latest", "m:e4b", "m:70b-instruct", "m:cloud"))))
})

test_that("without a memory limit the default tag is used", {
  ch <- choose_tag(tags, "local")
  expect_equal(ch$row$tag, "m:8b")
  expect_equal(ch$note, "default tag")
})

test_that("with a memory limit the largest standard tag that fits is used", {
  expect_equal(choose_tag(tags, "local", memory_gb = 8)$row$tag, "m:8b")
  expect_equal(choose_tag(tags, "local", memory_gb = 3)$row$tag, "m:4b")
  ch <- choose_tag(tags, "local", memory_gb = 1)
  expect_null(ch$row)
  expect_match(ch$reason, "smallest download: 2.5")
  q <- fake_tags(c("q:7b-q4_K_M", "q:7b-q8_0"), c(4, 8), latest = c(TRUE, FALSE))
  expect_equal(choose_tag(q, "local", memory_gb = 6)$row$tag, "q:7b-q4_K_M")
})

test_that("a context minimum without a memory limit takes the smallest tag that meets it", {
  ch <- choose_tag(tags, "local", min_context = 131072)
  expect_equal(ch$row$tag, "m:70b")
  big <- fake_tags(c("b:8b", "b:32b", "b:235b"), c(5, 20, 142), context = c(40960, 131072, 131072), latest = c(TRUE, FALSE, FALSE))
  expect_equal(choose_tag(big, "local", min_context = 131072)$row$tag, "b:32b")
  expect_match(choose_tag(big, "local", min_context = 131072)$note, "smallest standard tag")
  expect_null(choose_tag(big, "local", memory_gb = 10, min_context = 131072)$row)
})

test_that("cloud searches use the cloud tag", {
  expect_equal(choose_tag(tags, "cloud")$row$tag, "m:cloud")
  expect_null(choose_tag(tags, "cloud", min_context = 1048576)$row)
  only_cloud <- fake_tags("c:cloud", NA, cloud = TRUE)
  expect_match(choose_tag(only_cloud, "local")$reason, "only available on Ollama Cloud")
})

test_that("cloud tags map to the names the cloud API serves", {
  api <- c("gpt-oss:20b", "gpt-oss:120b", "gemma4:31b", "deepseek-v4-pro:0813", "glm-5")
  expect_equal(cloud_api_name(c("gpt-oss:20b-cloud", "gpt-oss:120b-cloud", "gemma4:cloud", "deepseek-v4-pro:cloud", "glm-5:cloud", "missing:cloud", NA), api),
               c("gpt-oss:20b", "gpt-oss:120b", "gemma4:31b", "deepseek-v4-pro:0813", "glm-5", NA, NA))
})
