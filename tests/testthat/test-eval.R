test_that("text metrics follow their standard definitions", {
  expect_equal(normalise_answer("The  Capital, of France!"), "capital of france")
  expect_equal(token_f1("Lisbon", "lisbon"), 1)
  expect_equal(token_f1("the city of Lisbon", "Lisbon"), 2 * (1/3) * 1 / (1/3 + 1))  # p = 1/3 (articles dropped), r = 1
  expect_equal(token_f1("", "x"), 0)
  expect_equal(lcs_length(c("a", "b", "c", "d"), c("a", "c", "d")), 3)
  expect_equal(rouge_l("w x y z", "w y z"), 2 * (3/4) * 1 / (3/4 + 1))
  expect_equal(macro_f1(c("x", "x", "y"), c("x", "y", "y")), mean(c(2 * 1 / (2 + 1 + 0), 2 * 1 / (2 + 0 + 1))))
})

test_that("CSV validation reports missing columns and caps rows", {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(Input = paste("q", 1:5), Expected = c("a", "b", "a", NA, "b")), f, row.names = FALSE)
  r <- read_eval_csv(f, "text-classification", max_rows = 3)
  expect_length(r$errors, 0)
  expect_equal(nrow(r$data), 3)
  expect_match(paste(r$warnings, collapse = " "), "dropped")
  expect_match(paste(r$warnings, collapse = " "), "first 3")
  bad <- read_eval_csv(f, "sentence-similarity")
  expect_match(bad$errors, "Missing column")
  for (t in names(EVAL_TASKS)) {
    tf <- tempfile(fileext = ".csv"); utils::write.csv(eval_template(t), tf, row.names = FALSE)
    expect_length(read_eval_csv(tf, t)$errors, 0)
  }
})

test_that("routes follow the provider mapping", {
  row <- data.frame(id = "o/m", inference_warm = TRUE)
  row$providers <- I(list(data.frame(provider = "deepinfra", task = "conversational", status = "live")))
  expect_true(eval_route(row, "text-generation")$ok)
  expect_false(eval_route(row, "text-classification")$ok)                 # needs hf-inference
  row$providers <- I(list(data.frame(provider = "hf-inference", task = "text-classification", status = "live")))
  expect_true(eval_route(row, "text-classification")$ok)
  row$providers <- I(list(data.frame(provider = "hf-inference", task = "text-classification", status = "error")))
  expect_false(eval_route(row, "text-classification")$ok)
  expect_false(eval_route(row, "image-classification")$ok)
})

test_that("responses in documented shapes are parsed", {
  expect_equal(parse_eval_response("text-generation", list(choices = list(list(message = list(content = "Lisbon"))))), "Lisbon")
  cls <- list(list(label = "NEG", score = 0.2), list(label = "POS", score = 0.8))
  expect_equal(parse_eval_response("text-classification", cls), "POS")
  expect_equal(parse_eval_response("text-classification", list(cls)), "POS")             # [[...]] nesting
  expect_equal(parse_eval_response("zero-shot-classification", list(labels = list("b", "a"), scores = list(0.9, 0.1))), "b")
  expect_equal(parse_eval_response("summarization", list(list(summary_text = "short"))), "short")
  expect_equal(parse_eval_response("translation", list(translation_text = "merci")), "merci")
})

fake_post <- function(answer_fn) function(specs) lapply(specs, function(s) {
  v <- answer_fn(s)
  if (is.null(v)) list(ok = FALSE, status = 500L, value = NULL, error = "boom", seconds = 0.1)
  else list(ok = TRUE, status = 200L, value = v, seconds = 0.2)
})

test_that("classification run scores models and reports alignment", {
  d <- data.frame(input = c("good", "bad", "great", "awful"), expected = c("positive", "negative", "positive", "negative"))
  post <- fake_post(function(s) {
    m <- sub("^.*/models/", "", s$url)
    right <- if (grepl("good|great", s$body$inputs)) "positive" else "negative"
    lab <- if (m == "o/perfect") right else if (s$body$inputs == "awful") NULL else "positive"
    if (is.null(lab)) return(NULL)
    list(list(label = toupper(lab), score = 0.9))
  })
  ev <- run_evaluation(c("o/always-pos", "o/perfect"), "text-classification", d, post_many = post)
  expect_equal(ev$summary$model[1], "o/perfect")
  expect_equal(ev$summary$accuracy[1], 1)
  expect_equal(ev$summary$answered[2], 3)                       # one failed call
  expect_equal(ev$summary$accuracy[2], 2 / 3)
  expect_match(eval_alignment(ev, "o/perfect"), "agrees")
  expect_match(eval_alignment(ev, "o/always-pos"), "differs")
  expect_match(eval_alignment(ev, "o/perfect"), "fewer than 30")
})

test_that("chat and embedding runs build the documented requests", {
  d <- data.frame(input = c("Capital of Portugal?", "2+2?"), expected = c("Lisbon", "4"))
  seen <- list()
  post <- fake_post(function(s) {
    seen[[length(seen) + 1]] <<- s
    ans <- if (grepl("Portugal", s$body$messages[[1]]$content)) "Lisbon." else "It is 5"
    list(choices = list(list(message = list(content = ans))))
  })
  ev <- run_evaluation("o/chat", "text-generation", d, list(answer_only = TRUE, max_new_tokens = 32), post_many = post)
  expect_equal(seen[[1]]$url, "https://router.huggingface.co/v1/chat/completions")
  expect_equal(seen[[1]]$body$temperature, 0)
  expect_match(seen[[1]]$body$messages[[1]]$content, "only the final answer")
  expect_equal(ev$summary$exact_match, 0.5)

  s <- data.frame(text_a = c("a", "a", "b"), text_b = c("b", "c", "c"), score = c(5, 1, 2))
  vec <- list(a = c(1, 0), b = c(0.9, 0.1), c = c(0, 1))
  post2 <- fake_post(function(s) {
    expect_equal(s$url, "https://router.huggingface.co/v1/embeddings")
    list(data = lapply(seq_along(s$body$input), function(i) list(index = i - 1, embedding = as.list(vec[[s$body$input[[i]]]]))))
  })
  ev2 <- run_evaluation("o/emb", "sentence-similarity", s, post_many = post2)
  expect_equal(unname(ev2$summary$spearman), 1)
})
