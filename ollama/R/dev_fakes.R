# Developer test doubles for checking the evaluation screens without an Ollama
# server or an API key. Enabled only by OMF_FAKE_EVAL=1; every screen that shows
# their output carries a "Developer test mode" banner. Never used in normal
# (live or demo) operation.

fake_eval_enabled <- function() identical(Sys.getenv("OMF_FAKE_EVAL"), "1")

# Every name passed in is "available" on the fake server.
fake_available <- function(names) list(ok = TRUE, names = unique(stats::na.omit(names)), error = "")

# Deterministic per-model "skill": answers correctly with a model-specific rate.
fake_post_many <- function(d) {
  force(d)
  function(specs) lapply(specs, function(s) {
    model <- s$body$model
    skill <- 0.45 + (strtoi(substr(rlang::hash(model), 1, 4), 16L) %% 50) / 100
    if (!is.null(s$body$messages)) {
      q <- s$body$messages[[1]]$content
      i <- which(vapply(d$input, function(x) startsWith(q, x), logical(1)))[1]
      ok <- (strtoi(substr(rlang::hash(paste(model, q)), 1, 4), 16L) %% 100) / 100 < skill
      ans <- if (!is.na(i) && ok) d$expected[i] else "I am not sure."
      return(list(ok = TRUE, status = 200L, value = list(message = list(role = "assistant", content = ans)), seconds = 0.4))
    }
    vecs <- lapply(s$body$input, function(t) { set.seed(strtoi(substr(rlang::hash(paste(model, t)), 1, 6), 16L)); as.list(stats::rnorm(8)) })
    list(ok = TRUE, status = 200L, value = list(model = model, embeddings = vecs), seconds = 0.2)
  })
}
