# Who pays for own-data evaluation, and when a run may start.
#
# HFMF_EVAL_MODE:
#   off     (default) evaluation is disabled, so visitors of a public deployment
#           can never run up charges on anyone's account;
#   byo     "bring your own token": each visitor pastes their own Hugging Face
#           token, which is used for their run only and is never stored, cached
#           or logged; usage is billed to the visitor;
#   server  the server's HF_TOKEN is used and every run is billed to it. Use it
#           only behind a login (e.g. Posit Connect access control), and keep the
#           per-session and per-hour limits below.

EVAL_MODES <- c("off", "byo", "server")

eval_mode <- function(value = Sys.getenv("HFMF_EVAL_MODE", "off")) {
  m <- tolower(trimws(value %||% ""))
  if (!nzchar(m)) return("off")
  if (!m %in% EVAL_MODES) {
    warning(sprintf("HFMF_EVAL_MODE=%s is not one of %s; evaluation is turned off.",
                    value, paste(EVAL_MODES, collapse = ", ")), call. = FALSE)
    return("off")
  }
  m
}

# Limits for server mode. Read at call time so a restart picks up new values.
eval_limits <- function() {
  int_env <- function(name, default) {
    v <- suppressWarnings(as.integer(Sys.getenv(name, as.character(default))))
    if (is.na(v) || v < 0L) default else v
  }
  list(per_session = int_env("HFMF_EVAL_MAX_RUNS_PER_SESSION", 3L),
       per_hour    = int_env("HFMF_EVAL_MAX_RUNS_PER_HOUR", 20L))
}

# Hugging Face user access tokens start with "hf_" and contain no whitespace.
looks_like_hf_token <- function(x) is.character(x) && length(x) == 1L && grepl("^hf_[A-Za-z0-9]{8,}$", x)

# Decide whether an evaluation run may start, and with which token.
# Returns list(ok = <lgl>, token = <chr>, message = <chr or NULL>). Pure function:
# the caller supplies the counters, so every rule is unit-testable.
eval_access <- function(mode, user_token = "", server_token = Sys.getenv("HF_TOKEN"),
                        session_runs = 0L, recent_runs = 0L, fake = FALSE, limits = eval_limits()) {
  deny <- function(msg) list(ok = FALSE, token = "", message = msg)
  allow <- function(tok) list(ok = TRUE, token = tok, message = NULL)
  # Developer mode: synthetic outputs, nothing is called or billed. In byo mode the
  # token is still checked (and then unused) so that the form can be tested.
  if (isTRUE(fake) && mode != "byo") return(allow(""))
  switch(mode,
    off = deny("Evaluation is turned off on this server. Run the app yourself with HFMF_EVAL_MODE=byo to use your own token (see docs/DEPLOYMENT.md in the project repository)."),
    byo = {
      tok <- trimws(user_token %||% "")
      if (!nzchar(tok)) return(deny("Paste your Hugging Face token first."))
      if (!looks_like_hf_token(tok)) return(deny("That does not look like a Hugging Face token (they start with hf_)."))
      allow(tok)
    },
    server = {
      if (!nzchar(server_token)) return(deny("HF_TOKEN is not set on the server. Set a fine-grained token with 'Make calls to Inference Providers' permission and restart."))
      if (session_runs >= limits$per_session)
        return(deny(sprintf("This session has reached its limit of %d evaluation run(s).", limits$per_session)))
      if (recent_runs >= limits$per_hour)
        return(deny(sprintf("This server has reached its limit of %d evaluation runs per hour. Try again later.", limits$per_hour)))
      allow(server_token)
    },
    deny("Unknown evaluation mode."))
}

# Server-wide log of run start times (seconds), shared by all sessions of one R
# process. Only server-mode runs are recorded: they are the ones billed to the server.
eval_run_log <- function() {
  log <- new.env(parent = emptyenv())
  log$times <- numeric()
  list(
    recent = function(now = as.numeric(Sys.time()), window = 3600) {
      log$times <- log$times[log$times > now - window]
      length(log$times)
    },
    add = function(now = as.numeric(Sys.time())) log$times <- c(log$times, now)
  )
}
