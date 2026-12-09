# Visitors' own Hugging Face tokens (R/visitor_token.R and the HTTP client).

with_server_token <- function(value, code) {
  old <- Sys.getenv("HF_TOKEN", NA)
  on.exit(if (is.na(old)) Sys.unsetenv("HF_TOKEN") else Sys.setenv(HF_TOKEN = old))
  Sys.setenv(HF_TOKEN = value)
  force(code)
}

test_that("Hub requests use the visitor's token when given, never the server's", {
  with_server_token("hf_serverSECRET1", {
    hf <- paste0(HF_ENDPOINT, "/api/models")
    expect_equal(auth_headers(hf)$Authorization, "Bearer hf_serverSECRET1")
    expect_equal(auth_headers(hf, hf_token = "hf_visitorSECRET2")$Authorization, "Bearer hf_visitorSECRET2")
    # An explicit empty token means anonymous, not "fall back to the server's".
    expect_null(auth_headers(hf, hf_token = "")$Authorization)
    # The Hugging Face token is never sent to GitHub.
    gh <- auth_headers(paste0(GH_ENDPOINT, "/repos/a/b"), hf_token = "hf_visitorSECRET2")
    expect_false(grepl("hf_", paste(unlist(gh), collapse = " ")))
  })
})

test_that("a live client built with a visitor token sends it on every request", {
  skip_if_not("mock" %in% names(formals(httr2::req_perform_parallel)), "httr2 < 1.1 cannot mock parallel requests")
  skip_if_not(exists("req_get_headers", asNamespace("httr2")), "needs httr2 >= 1.1 to read request headers")
  seen <- character()
  httr2::local_mocked_responses(function(req) {
    seen <<- c(seen, httr2::req_get_headers(req, "reveal")$Authorization %||% "<none>")
    httr2::response_json(body = list(ok = TRUE))
  })
  with_server_token("hf_serverSECRET1", {
    client <- make_client("live", hf_token = "hf_visitorSECRET2")
    client$get_many(list(list(url = paste0(HF_ENDPOINT, "/api/models/a/b")),
                         list(url = paste0(HF_ENDPOINT, "/api/models/c/d"))))
    client$get(paste0(HF_ENDPOINT, "/api/models/e/f"))
  })
  expect_length(seen, 3)
  expect_true(all(seen == "Bearer hf_visitorSECRET2"))
})

test_that("jobs with a visitor token are live and never use the shared cache", {
  expect_equal(job_client_spec(TRUE, NULL), list(mode = "demo", shared_cache = TRUE))
  expect_equal(job_client_spec(FALSE, NULL), list(mode = "live", shared_cache = TRUE))
  expect_equal(job_client_spec(TRUE, "hf_visitorSECRET2"), list(mode = "live", shared_cache = FALSE))
  expect_equal(job_client_spec(FALSE, "hf_visitorSECRET2"), list(mode = "live", shared_cache = FALSE))
})

test_that("tokens are checked before use, and the result never contains the token", {
  calls <- 0L
  reply <- function(res) function(token) { calls <<- calls + 1L; res }
  tok <- "hf_visitorSECRET2abc"

  r <- check_hf_token("", get = reply(NULL))
  expect_false(r$ok); expect_match(r$message, "Paste")
  r <- check_hf_token("not a token", get = reply(NULL))
  expect_false(r$ok); expect_match(r$message, "does not look like")
  expect_equal(calls, 0L)  # malformed input never reaches Hugging Face

  r <- check_hf_token(tok, get = reply(list(ok = FALSE, status = 401L)))
  expect_false(r$ok); expect_match(r$message, "rejected")
  r <- check_hf_token(tok, get = reply(list(ok = FALSE, status = 429L)))
  expect_false(r$ok); expect_match(r$message, "rate-limiting")
  r <- check_hf_token(tok, get = reply(list(ok = FALSE, status = NA_integer_)))
  expect_false(r$ok); expect_match(r$message, "Could not reach")
  r <- check_hf_token(tok, get = reply(list(ok = TRUE, status = 200L, value = list(type = "user"))))
  expect_false(r$ok); expect_match(r$message, "unexpected")

  ok <- check_hf_token(paste0(" ", tok, " "), get = reply(list(ok = TRUE, status = 200L,
    value = list(name = "ada", auth = list(accessToken = list(role = "fineGrained", displayName = "x"))))))
  expect_true(ok$ok)
  expect_equal(ok$name, "ada")
  expect_equal(ok$role, "fineGrained")
  expect_false(any(grepl(tok, unlist(ok), fixed = TRUE)))

  no_role <- check_hf_token(tok, get = reply(list(ok = TRUE, status = 200L, value = list(name = "ada"))))
  expect_true(no_role$ok); expect_true(is.na(no_role$role))
})

test_that("whoami_request asks whoami-v2 once, with the given token", {
  skip_if_not(exists("req_get_headers", asNamespace("httr2")), "needs httr2 >= 1.1 to read request headers")
  seen <- list()
  httr2::local_mocked_responses(function(req) {
    seen[[length(seen) + 1L]] <<- list(url = req$url, auth = httr2::req_get_headers(req, "reveal")$Authorization)
    httr2::response(401L)
  })
  with_server_token("hf_serverSECRET1", r <- whoami_request("hf_visitorSECRET2"))
  expect_length(seen, 1L)  # a 401 is final: no retries
  expect_equal(seen[[1]]$url, WHOAMI_URL)
  expect_equal(seen[[1]]$auth, "Bearer hf_visitorSECRET2")
  expect_false(r$ok)
  expect_equal(r$status, 401L)
})

test_that("role notes advise on write and fine-grained tokens", {
  expect_match(token_role_note("write"), "fine-grained token")
  expect_match(token_role_note("fineGrained"), "Inference Providers")
  expect_null(token_role_note("read"))
  expect_null(token_role_note(NA_character_))
})

test_that("private repos are parsed and left out of the ranking", {
  pool <- parse_models(list(
    list(id = "me/secret", private = TRUE, pipeline_tag = "text-generation", downloads = 1e6,
         tags = list("license:apache-2.0", "en")),
    list(id = "org/public", private = FALSE, pipeline_tag = "text-generation", downloads = 1e6,
         tags = list("license:apache-2.0", "en")),
    list(id = "org/no-field", pipeline_tag = "text-generation", downloads = 1e6,
         tags = list("license:apache-2.0", "en"))))
  expect_equal(pool$private, c(TRUE, FALSE, FALSE))
  expect_true("private" %in% LIST_EXPAND)
  pool <- annotate_pool(pool, load_licences(app_dir()))
  f <- apply_filters(pool, modifyList(DEFAULT_OPTIONS, list(min_downloads = 0, max_params_b = NA_real_)),
                     language_relevant = TRUE)
  expect_false("me/secret" %in% f$kept$id)
  expect_equal(f$excluded$exclusion_reason[f$excluded$id == "me/secret"], "private repo")
  expect_true(all(c("org/public", "org/no-field") %in% f$kept$id))
})

test_that("the privacy notice explains visitor tokens only when they are enabled", {
  off <- as.character(privacy_notice("off", visitor_token = FALSE))
  on <- as.character(privacy_notice("byo", visitor_token = TRUE))
  expect_false(grepl("connect your Hugging Face token", off, fixed = TRUE))
  expect_match(off, "Nothing that identifies you", fixed = TRUE)
  expect_match(on, "If you connect your Hugging Face token", fixed = TRUE)
  expect_match(on, "not put in the shared cache", fixed = TRUE)
  expect_match(on, "Unless you connect your own token", fixed = TRUE)
})

test_that("evaluation reuses a connected token instead of asking for it again", {
  connected <- as.character(eval_run_controls("byo", connected_as = "ada"))
  expect_false(grepl("eval_token", connected, fixed = TRUE))
  expect_match(connected, "account ada", fixed = TRUE)
  expect_match(connected, "eval_consent", fixed = TRUE)
  expect_match(as.character(eval_run_controls("byo")), "eval_token", fixed = TRUE)
})

test_that("the developer fake token check is off unless HFMF_FAKE_TOKEN=1", {
  old <- Sys.getenv("HFMF_FAKE_TOKEN", NA)
  on.exit(if (is.na(old)) Sys.unsetenv("HFMF_FAKE_TOKEN") else Sys.setenv(HFMF_FAKE_TOKEN = old))
  Sys.unsetenv("HFMF_FAKE_TOKEN")
  expect_false(fake_token_enabled())
  Sys.setenv(HFMF_FAKE_TOKEN = "1")
  expect_true(fake_token_enabled())
  expect_true(check_hf_token("hf_anythingGoes123", get = fake_whoami)$ok)
})
