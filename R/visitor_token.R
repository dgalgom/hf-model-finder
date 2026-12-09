# Visitor tokens: let each visitor connect their own Hugging Face token.
#
# HFMF_VISITOR_TOKEN=1 adds a "Your Hugging Face token" box to the sidebar.
# A session with a connected token gets live Hub data (even when the server runs
# the offline demo for everyone else), its Hub requests carry the visitor's token
# (their rate limits, their gated-repo access), and, with HFMF_EVAL_MODE=byo,
# evaluation runs are billed to the visitor's account.
#
# The token is held only in that session's memory and in the background process
# running its job. It is never written to disk, the shared cache or logs, and
# responses fetched with it are not put in the shared cache either, so nothing a
# visitor's token can see (private or gated repos) reaches other visitors.

visitor_token_enabled <- function() identical(Sys.getenv("HFMF_VISITOR_TOKEN"), "1")

# Maximum token checks per browser session. The Hub's whoami endpoint is
# deliberately rate-limited, and this also stops the server being used as an
# oracle for guessing tokens.
VISITOR_TOKEN_MAX_CHECKS <- 5L

WHOAMI_URL <- paste0(HF_ENDPOINT, "/api/whoami-v2")

# One GET to whoami-v2 with the given token; returns the client's usual result
# list(ok, status, value, error). Never retried: a 401 is final and the endpoint
# is strictly rate-limited.
whoami_request <- function(token) {
  req <- build_request(WHOAMI_URL, retry = FALSE, hf_token = token) |> httr2::req_timeout(15)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  handle_response(resp, "json")
}

# Check a token before using it. The Hub answers public requests made with an
# invalid token as if they were anonymous, so without this check a mistyped
# token would silently give anonymous results.
# Returns list(ok, name, role, message); the token itself is never returned.
check_hf_token <- function(token, get = whoami_request) {
  fail <- function(msg) list(ok = FALSE, name = NA_character_, role = NA_character_, message = msg)
  tok <- trimws(token %||% "")
  if (!nzchar(tok)) return(fail("Paste your Hugging Face token first."))
  if (!looks_like_hf_token(tok)) return(fail("That does not look like a Hugging Face user access token (they start with hf_)."))
  res <- get(tok)
  if (!isTRUE(res$ok)) {
    st <- as.integer(res$status)
    return(fail(if (identical(st, 401L)) "Hugging Face rejected this token: it is invalid, expired or revoked."
                else if (identical(st, 429L)) "Hugging Face is rate-limiting token checks. Wait a few minutes and try again."
                else "Could not reach Hugging Face to check the token. Try again in a moment."))
  }
  name <- res$value[["name"]]
  if (!is.character(name) || length(name) != 1L || !nzchar(name)) return(fail("Hugging Face returned an unexpected answer for this token."))
  role <- res$value[["auth"]][["accessToken"]][["role"]]
  list(ok = TRUE, name = name, role = if (is.character(role) && length(role) == 1L) role else NA_character_,
       message = NULL)
}

# Advice shown after connecting, based on the token's role.
token_role_note <- function(role) {
  if (identical(role, "write")) {
    return("This is a write token. It works, but a fine-grained token with only the permissions you need is safer.")
  }
  if (identical(role, "fineGrained")) {
    return("Fine-grained token. For 'Evaluate on your data' it needs the 'Make calls to Inference Providers' permission.")
  }
  NULL
}

# Which client a background job uses. A visitor token always means live data and
# no shared cache; otherwise the server-wide mode and cache apply.
job_client_spec <- function(server_demo, hf_token = NULL) {
  if (!is.null(hf_token)) return(list(mode = "live", shared_cache = FALSE))
  list(mode = if (isTRUE(server_demo)) "demo" else "live", shared_cache = TRUE)
}
