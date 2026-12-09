test_that("HFMF_EVAL_MODE parsing defaults to off", {
  expect_equal(eval_mode(""), "off")
  expect_equal(eval_mode(" BYO "), "byo")
  expect_equal(eval_mode("server"), "server")
  expect_warning(m <- eval_mode("on"), "not one of")
  expect_equal(m, "off")
})

test_that("off mode never allows a run", {
  a <- eval_access("off", user_token = "hf_abcdefghij", server_token = "hf_server12345")
  expect_false(a$ok)
  expect_equal(a$token, "")
  expect_match(a$message, "turned off")
})

test_that("byo mode uses the visitor's token only, never the server's", {
  srv <- "hf_server12345"
  expect_false(eval_access("byo", user_token = "", server_token = srv)$ok)
  expect_false(eval_access("byo", user_token = NULL, server_token = srv)$ok)
  expect_match(eval_access("byo", user_token = "not-a-token", server_token = srv)$message, "start with hf_")
  expect_false(eval_access("byo", user_token = "hf_ab cd efgh", server_token = srv)$ok)
  a <- eval_access("byo", user_token = "  hf_visitor6789  ", server_token = srv)
  expect_true(a$ok)
  expect_equal(a$token, "hf_visitor6789")
  # Server limits do not apply to the visitor's own token.
  expect_true(eval_access("byo", user_token = "hf_visitor6789", session_runs = 99, recent_runs = 99)$ok)
})

test_that("server mode needs HF_TOKEN and enforces per-session and per-hour limits", {
  lim <- list(per_session = 2L, per_hour = 5L)
  expect_match(eval_access("server", server_token = "", limits = lim)$message, "HF_TOKEN is not set")
  a <- eval_access("server", user_token = "hf_visitor6789", server_token = "hf_server12345", limits = lim)
  expect_true(a$ok)
  expect_equal(a$token, "hf_server12345")
  expect_match(eval_access("server", server_token = "hf_server12345", session_runs = 2, limits = lim)$message, "limit of 2")
  expect_match(eval_access("server", server_token = "hf_server12345", recent_runs = 5, limits = lim)$message, "5 evaluation runs per hour")
})

test_that("developer fake mode is allowed without any token", {
  a <- eval_access("off", fake = TRUE)
  expect_true(a$ok)
  expect_equal(a$token, "")
  expect_true(eval_access("server", server_token = "", fake = TRUE)$ok)
  # byo still validates the form in fake mode
  expect_false(eval_access("byo", user_token = "", fake = TRUE)$ok)
  expect_true(eval_access("byo", user_token = "hf_visitor6789", fake = TRUE)$ok)
})

test_that("limits come from the environment, with safe fallbacks", {
  old <- Sys.getenv(c("HFMF_EVAL_MAX_RUNS_PER_SESSION", "HFMF_EVAL_MAX_RUNS_PER_HOUR"))
  on.exit(do.call(Sys.setenv, as.list(old)))
  Sys.setenv(HFMF_EVAL_MAX_RUNS_PER_SESSION = "1", HFMF_EVAL_MAX_RUNS_PER_HOUR = "x")
  expect_equal(eval_limits(), list(per_session = 1L, per_hour = 20L))
})

test_that("the server-wide run log only counts the last hour", {
  log <- eval_run_log()
  log$add(now = 1000); log$add(now = 4000); log$add(now = 4500)
  expect_equal(log$recent(now = 4700), 2L)
  expect_equal(log$recent(now = 9000), 0L)
})

test_that("evaluation requests carry exactly the token passed in, and results never contain it", {
  skip_if_not(exists("req_get_headers", asNamespace("httr2")), "needs httr2 >= 1.1 to read request headers")
  seen <- character()
  httr2::local_mocked_responses(function(req) {
    seen <<- c(seen, httr2::req_get_headers(req, "reveal")$Authorization %||% "<none>")
    httr2::response_json(body = list(choices = list(list(message = list(content = "Paris")))))
  })
  withr_old <- Sys.getenv("HF_TOKEN"); on.exit(Sys.setenv(HF_TOKEN = withr_old))
  Sys.setenv(HF_TOKEN = "hf_serverSECRET1")
  d <- data.frame(input = c("Capital of France?", "Capital of Italy?"), expected = c("Paris", "Rome"))

  post <- function(specs) live_post_many(specs, token = "hf_visitorSECRET2")
  ev <- run_evaluation("acme/model", "text-generation", d, list(), post_many = post)
  expect_true(all(seen == "Bearer hf_visitorSECRET2"))
  dump <- paste(utils::capture.output(str(ev, nchar.max = 1e6, list.len = 1e6)), collapse = "\n")
  expect_false(grepl("SECRET", dump))

  # An explicit empty or NULL token sends none: it must not fall back to HF_TOKEN.
  seen <- character()
  invisible(live_post_many(list(list(url = "https://router.huggingface.co/v1/chat/completions", body = list())), token = ""))
  invisible(live_post_many(list(list(url = "https://router.huggingface.co/v1/chat/completions", body = list())), token = NULL))
  expect_equal(seen, c("<none>", "<none>"))
})

test_that("run controls match the evaluation mode", {
  byo <- as.character(eval_run_controls("byo"))
  expect_match(byo, 'id="eval_token"', fixed = TRUE)
  expect_match(byo, 'type="password"', fixed = TRUE)
  expect_match(byo, "billed to my Hugging Face account", fixed = TRUE)
  srv <- as.character(eval_run_controls("server", list(per_session = 3L, per_hour = 20L)))
  expect_false(grepl("eval_token", srv, fixed = TRUE))
  expect_match(srv, "3 run(s) per session and 20 per hour", fixed = TRUE)
  off_bar <- as.character(deeper_bar("a/b", FALSE, "turned off on this server"))
  expect_match(off_bar, "turned off on this server")
  expect_match(off_bar, 'id="quick_eval"[^>]*disabled|disabled[^>]*id="quick_eval"')
  expect_false(grepl('id="quick_eval"[^>]*disabled|disabled[^>]*id="quick_eval"', as.character(deeper_bar("a/b", TRUE))))
})
