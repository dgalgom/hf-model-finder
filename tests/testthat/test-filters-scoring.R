pool_of <- function(...) annotate_pool(parse_models(list(...)), load_licences())

test_that("filters exclude non-commercial always and follow the options", {
  p <- pool_of(
    fake_model("a/ok"),
    fake_model("a/nc", licence = "cc-by-nc-4.0"),
    fake_model("a/llama", licence = "llama3.1"),
    fake_model("a/zh", language = "zh"),
    fake_model("a/undeclared", language = character()),
    fake_model("a/multi", language = "multilingual"),
    fake_model("a/quant", relation = "quantized", base = "a/ok"),
    fake_model("a/big", params_b = 400),
    fake_model("a/tiny", downloads = 10))
  opts <- utils::modifyList(DEFAULT_OPTIONS, list(licence_classes = c("permissive", "non-commercial"),
                                                  max_params_b = 100))
  f <- apply_filters(p, opts, language_relevant = TRUE)
  expect_setequal(f$kept$id, c("a/ok", "a/undeclared", "a/multi"))
  expect_match(f$excluded$exclusion_reason[f$excluded$id == "a/nc"], "non-commercial")
  expect_match(f$excluded$exclusion_reason[f$excluded$id == "a/llama"], "conditional")
  expect_match(f$excluded$exclusion_reason[f$excluded$id == "a/zh"], "language")
  expect_match(f$excluded$exclusion_reason[f$excluded$id == "a/quant"], "quantized")
  expect_match(f$excluded$exclusion_reason[f$excluded$id == "a/big"], "larger than")

  strict <- apply_filters(p, utils::modifyList(opts, list(language_mode = "en_only")), TRUE)
  expect_false(any(c("a/undeclared", "a/multi") %in% strict$kept$id))
  # language rule does not apply to e.g. vision tasks
  expect_true("a/zh" %in% apply_filters(p, opts, language_relevant = FALSE)$kept$id)
})

test_that("download anomaly flag uses likes per million downloads", {
  p <- pool_of(fake_model("a/bot", downloads = 3.5e6, likes = 1), fake_model("a/real", downloads = 3.5e6, likes = 900))
  expect_equal(p$download_anomaly, c(TRUE, FALSE))
})

sig_fixture <- function() {
  s <- matrix(c(1, 1, NA, 0.9, NA, 1, 0.5,
                0, 0, 0.5, 0.2, 0.5, 0.5, 0.5),
              nrow = 2, byrow = TRUE, dimnames = list(c("m1", "m2"), names(SIGNALS)))
  s
}

test_that("composite: missing-evidence policies and coverage", {
  s <- sig_fixture()
  w <- DEFAULT_WEIGHTS
  cons <- score_models(s, w, "conservative")
  expect_equal(unname(cons$coverage), c(1 - w[["trending"]] - w[["github"]], 1))
  manual <- sum((s[1, ] * w)[!is.na(s[1, ])]) + 0.25 * (w[["trending"]] + w[["github"]])
  expect_equal(unname(cons$composite[1]), manual)
  expect_equal(unname(rowSums(cons$contrib)[1] + cons$imputed[1]), unname(cons$composite[1]))

  ign <- score_models(s, w, "ignore")
  expect_equal(unname(ign$composite[1]), sum((s[1, ] * w)[!is.na(s[1, ])]) / unname(cons$coverage[1]))
  expect_equal(unname(ign$imputed), c(0, 0))

  neu <- score_models(s, w, "neutral")
  expect_gt(neu$composite[1], cons$composite[1])
})

test_that("weights are re-scaled and zero weights fall back to equal", {
  expect_equal(sum(normalise_weights(DEFAULT_WEIGHTS * 3)), 1)
  z <- normalise_weights(setNames(rep(0, 7), names(SIGNALS)))
  expect_equal(unname(z), rep(1 / 7, 7))
  expect_equal(sum(DEFAULT_WEIGHTS), 1)
  for (s in SCENARIOS) expect_equal(sum(s), 1, tolerance = 1e-9)
})
