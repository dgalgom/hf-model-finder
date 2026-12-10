test_that("signals that do not apply get no weight", {
  w <- normalise_weights(DEFAULT_WEIGHTS, c("downloads", "context"))
  expect_equal(unname(w[c("tasks", "price")]), c(0, 0))
  expect_equal(sum(w), 1)
  expect_equal(unname(w["downloads"] / w["context"]), 0.35 / 0.20)
  expect_equal(unname(w["speed"]), 0)
  expect_equal(sum(normalise_weights(c(downloads = 0, tasks = 0, context = 0, price = 0), "downloads")), 1)
})

test_that("missing evidence follows the policy and lowers coverage", {
  sig <- rbind(a = c(downloads = 1, tasks = NA, context = 0.5, price = NA),
               b = c(downloads = 0, tasks = NA, context = NA, price = NA))
  app <- c("downloads", "context")
  w <- c(downloads = 0.5, tasks = 0.2, context = 0.5, price = 0.1)
  s <- score_models(sig, w, "conservative", app)
  expect_equal(unname(s$coverage), c(1, 0.5))
  expect_equal(unname(s$composite), c(0.75, 0 + 0.25 * 0.5))
  n <- score_models(sig, w, "neutral", app)
  expect_equal(unname(n$composite[2]), 0.25)
  ig <- score_models(sig, w, "ignore", app)
  expect_equal(unname(ig$composite[2]), 0)
  expect_equal(unname(eligible(s$coverage)), c(TRUE, FALSE))
})

test_that("price is the cloud usage tier and context is a percentile", {
  m <- data.frame(name = c("x", "y", "z"), pulls = c(10, 1000, 1e6), task_match = NA,
                  tag_context = c(8192, 131072, 262144), price_tier = c(1, 4, NA))
  s <- signal_matrix(m)
  expect_equal(unname(s[, "price"]), c(1, 0, NA))
  expect_equal(unname(s[, "downloads"]), c(0, 0.5, 1))
  expect_equal(unname(s[, "context"]), c(0, 0.5, 1))
})
