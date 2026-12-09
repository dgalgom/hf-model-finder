# Ready-to-run code for the recommended model, in R or Python, either through
# Hugging Face Inference Providers ("hosted") or on the user's machine ("local").
#
# Every call pattern was checked against the library versions below (Dec 2026):
#   huggingface_hub 2.6.0 (InferenceClient task methods), transformers 5.27.0
#   (pipeline task list), sentence-transformers 6.3.0, diffusers 0.43.0,
#   llama-cpp-python 0.3.38, and the Inference Providers docs (router endpoints).
# R uses httr2 for the OpenAI-compatible endpoints and reticulate for Python
# libraries (there is no native R runtime for Hub models).

SAMPLE_IMAGE <- "https://huggingface.co/datasets/huggingface/documentation-images/resolve/main/pipeline-cat-chonk.jpeg"
SAMPLE_AUDIO <- "https://huggingface.co/datasets/Narsil/asr_dummy/resolve/main/1.flac"
SAMPLE_DOC   <- "https://huggingface.co/spaces/impira/docquery/resolve/main/invoice.png"
ROUTER       <- "https://router.huggingface.co/v1"

# Tasks with a transformers 5.x pipeline (SUPPORTED_TASKS + alias), excluding
# those that need inputs we cannot provide generically (video, paired images...).
PIPELINE_TASKS <- c(
  "audio-classification", "automatic-speech-recognition", "depth-estimation",
  "document-question-answering", "feature-extraction", "fill-mask", "image-classification",
  "image-feature-extraction", "image-segmentation", "image-text-to-text", "mask-generation",
  "object-detection", "table-question-answering", "text-classification", "text-generation",
  "text-to-audio", "text-to-speech", "token-classification", "zero-shot-audio-classification",
  "zero-shot-classification", "zero-shot-image-classification", "zero-shot-object-detection"
)

# Hosted tasks (Inference Providers task list) -> how to call them.
HOSTED_CHAT <- c("text-generation", "image-text-to-text")
HOSTED_EMBED <- c("feature-extraction", "sentence-similarity")
HOSTED_METHODS <- c(
  "text-classification" = "text_classification", "token-classification" = "token_classification",
  "summarization" = "summarization", "translation" = "translation",
  "question-answering" = "question_answering", "zero-shot-classification" = "zero_shot_classification",
  "fill-mask" = "fill_mask", "table-question-answering" = "table_question_answering",
  "text-to-image" = "text_to_image", "text-to-video" = "text_to_video",
  "image-classification" = "image_classification", "image-segmentation" = "image_segmentation",
  "object-detection" = "object_detection", "image-to-image" = "image_to_image",
  "automatic-speech-recognition" = "automatic_speech_recognition",
  "audio-classification" = "audio_classification"
)

hosted_supported <- function(task) task %in% c(HOSTED_CHAT, HOSTED_EMBED, names(HOSTED_METHODS))

# Which modes make sense for this model. Hosted requires the Hub to report the
# model as served by at least one provider (`inference == "warm"`).
snippet_modes <- function(row, task) {
  pm <- row$providers[[1]] %||% NULL
  hosted <- if (!hosted_supported(task)) FALSE
    else if (is.data.frame(pm) && nrow(pm)) {
      live <- pm[is.na(pm$status) | pm$status == "live", , drop = FALSE]
      if (task %in% HOSTED_CHAT) any(live$task %in% c("conversational", "text-generation", "image-text-to-text"))
      else if (task %in% HOSTED_EMBED) any(live$task %in% c("feature-extraction", "sentence-similarity"))
      else if (task %in% names(HOSTED_METHODS) && task %in% c("text-classification", "token-classification", "summarization",
               "translation", "question-answering", "zero-shot-classification", "fill-mask", "table-question-answering"))
        any(live$provider == "hf-inference" & live$task == task)
      else any(live$task == task)
    } else isTRUE(row$inference_warm)
  c(hosted = hosted, local = TRUE)
}

default_mode <- function(row, task) if (snippet_modes(row, task)[["hosted"]]) "hosted" else "local"

is_gguf <- function(row) {
  "gguf" %in% row$tags[[1]] || identical(row$library, "llama.cpp") || length(row$gguf_files[[1]]) > 0
}

pick_gguf_file <- function(files) {
  files <- files[!grepl("mmproj", files, ignore.case = TRUE)]
  if (!length(files)) return(NA_character_)
  for (q in c("Q4_K_M", "Q5_K_M", "Q4_0", "Q8_0")) {
    hit <- files[grepl(q, files, fixed = TRUE)]
    if (length(hit)) return(hit[1])
  }
  files[1]
}

local_strategy <- function(row, task) {
  lib <- row$library %||% NA
  if (is_gguf(row)) return("gguf")
  if (identical(lib, "sentence-transformers")) {
    return(if (task %in% c("text-ranking", "text-classification")) "cross_encoder" else "sentence_transformers")
  }
  if (identical(lib, "diffusers")) return("diffusers")
  if (identical(lib, "transformers") || is.na(lib)) {
    if (task %in% PIPELINE_TASKS) return("pipeline")
    if (identical(row$auto_model, "AutoModelForSeq2SeqLM")) return("seq2seq")
    if (!is.na(row$auto_model)) return("automodel")
  }
  "download"
}

# ---- small helpers ---------------------------------------------------------

py_str <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
r_str  <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')

header_lines <- function(row, task, lang, mode, extra = character()) {
  cm <- "# "
  c(
    paste0(cm, row$id, " - ", task, " (", if (mode == "hosted") "Hugging Face Inference Providers" else "runs on your machine", ")"),
    paste0(cm, "Licence: ", row$licence %||% "unknown", ". Model card: https://huggingface.co/", row$id),
    paste0(cm, "Generated by HF Model Finder from the model's task and library; check the model card for model-specific options."),
    if (mode == "hosted") c(
      paste0(cm, "Needs HF_TOKEN: a fine-grained token with 'Make calls to Inference Providers' permission"),
      paste0(cm, "(https://huggingface.co/settings/tokens). Usage is billed to your Hugging Face account.")),
    if (isTRUE(row$gated)) paste0(cm, "Gated model: accept its terms on the Hub page first and set HF_TOKEN."),
    if (mode == "local" && !is.na(row$params_b) && row$params_b > THRESHOLDS$large_model_b)
      paste0(cm, "WARNING: ", fmt_params(row$params_b), " parameters - needs a multi-GPU server; prefer the hosted option."),
    extra,
    ""
  )
}

py_imports <- function(...) c("import os", "from getpass import getpass", ...)
token_py <- "token = os.environ.get(\"HF_TOKEN\") or getpass(\"Hugging Face token: \")"

token_r <- c(
  "# Sys.setenv(HF_TOKEN = \"hf_...\")   # or put HF_TOKEN in ~/.Renviron",
  "stopifnot(\"Set HF_TOKEN first\" = nzchar(Sys.getenv(\"HF_TOKEN\")))")

# ---- hosted ---------------------------------------------------------------

hosted_python <- function(row, task) {
  m <- py_str(row$id)
  if (task %in% HOSTED_CHAT) {
    content <- if (task == "image-text-to-text") c(
      "        \"content\": [",
      "            {\"type\": \"text\", \"text\": \"Describe this image in one sentence.\"},",
      paste0("            {\"type\": \"image_url\", \"image_url\": {\"url\": ", py_str(SAMPLE_IMAGE), "}},"),
      "        ],")
    else "        \"content\": \"Summarise the key ideas of transfer learning in three bullet points.\","
    return(c("# pip install -U huggingface_hub", py_imports("", "from huggingface_hub import InferenceClient"), "",
      paste0("MODEL = ", m), token_py, "client = InferenceClient(api_key=token)", "",
      "completion = client.chat.completions.create(",
      "    model=MODEL,",
      "    messages=[{", "        \"role\": \"user\",", content, "    }],",
      "    max_tokens=512,", ")",
      "print(completion.choices[0].message.content)"))
  }
  if (task %in% HOSTED_EMBED) {
    return(c("# pip install -U requests numpy", py_imports("", "import numpy as np", "import requests"), "",
      paste0("MODEL = ", m), token_py,
      "sentences = [\"A man is eating food.\", \"Someone is having a meal.\", \"A man is riding a horse.\"]",
      "", "# OpenAI-compatible embeddings endpoint of Inference Providers",
      paste0("resp = requests.post(", py_str(paste0(ROUTER, "/embeddings")), ","),
      "                     headers={\"Authorization\": f\"Bearer {token}\"},",
      "                     json={\"model\": MODEL, \"input\": sentences}, timeout=120)",
      "resp.raise_for_status()",
      "emb = np.array([d[\"embedding\"] for d in resp.json()[\"data\"]])",
      "emb = emb / np.linalg.norm(emb, axis=1, keepdims=True)",
      "print(emb.shape)",
      "print(np.round(emb @ emb.T, 3))  # cosine similarity matrix"))
  }
  call <- hosted_call_py(task, row)
  c("# pip install -U huggingface_hub", py_imports("", "from huggingface_hub import InferenceClient"), "",
    paste0("MODEL = ", m), token_py, "client = InferenceClient(api_key=token)", "", call)
}

hosted_call_py <- function(task, row) {
  mt <- row$mask_token %||% NA
  mask <- if (is.na(mt)) "[MASK]" else mt
  switch(task,
    "text-classification" = c("result = client.text_classification(\"I really enjoyed this product, it works perfectly.\", model=MODEL)", "print(result)"),
    "token-classification" = c("result = client.token_classification(\"My name is Sarah and I work at the University of Seville.\", model=MODEL)", "print(result)"),
    "summarization" = c("text = (\"Transfer learning reuses a model trained on a large dataset as the starting point for a new task. \"",
                        "        \"It reduces the data and compute needed, and often improves accuracy on small datasets. \"",
                        "        \"Fine-tuning adapts some or all of the pretrained weights to the new task.\")",
                        "result = client.summarization(text, model=MODEL)", "print(result.summary_text)"),
    "translation" = c("result = client.translation(\"The meeting has been moved to Thursday afternoon.\", model=MODEL)",
                      "print(result.translation_text)  # some models need src_lang= / tgt_lang= (see the model card)"),
    "question-answering" = c("result = client.question_answering(question=\"Where does Sarah work?\",",
                             "                                   context=\"My name is Sarah and I work at the University of Seville.\", model=MODEL)",
                             "print(result)"),
    "zero-shot-classification" = c("result = client.zero_shot_classification(\"The battery drains too quickly.\",",
                                   "                                         candidate_labels=[\"hardware\", \"billing\", \"shipping\"], model=MODEL)",
                                   "print(result)"),
    "fill-mask" = c(paste0("result = client.fill_mask(", py_str(paste0("The capital of France is ", mask, ".")), ", model=MODEL)"),
                    if (is.na(mt)) "# Replace [MASK] with this model's mask token if it differs (see the model card)", "print(result)"),
    "table-question-answering" = c("table = {\"Model\": [\"A\", \"B\"], \"Downloads\": [\"120\", \"45\"]}",
                                   "result = client.table_question_answering(table=table, query=\"Which model has more downloads?\", model=MODEL)",
                                   "print(result)"),
    "text-to-image" = c("image = client.text_to_image(\"A watercolour illustration of a lighthouse at dawn\", model=MODEL)",
                        "image.save(\"output.png\")"),
    "text-to-video" = c("video = client.text_to_video(\"A paper boat drifting down a rainy street\", model=MODEL)",
                        "with open(\"output.mp4\", \"wb\") as f:", "    f.write(video)"),
    "image-classification" = c(paste0("result = client.image_classification(", py_str(SAMPLE_IMAGE), ", model=MODEL)"), "print(result)"),
    "image-segmentation" = c(paste0("result = client.image_segmentation(", py_str(SAMPLE_IMAGE), ", model=MODEL)"), "print([r.label for r in result])"),
    "object-detection" = c(paste0("result = client.object_detection(", py_str(SAMPLE_IMAGE), ", model=MODEL)"), "print(result)"),
    "image-to-image" = c(paste0("image = client.image_to_image(", py_str(SAMPLE_IMAGE), ", prompt=\"Turn the cat into a tiger\", model=MODEL)"),
                         "image.save(\"output.png\")"),
    "automatic-speech-recognition" = c(paste0("result = client.automatic_speech_recognition(", py_str(SAMPLE_AUDIO), ", model=MODEL)"), "print(result.text)"),
    "audio-classification" = c(paste0("result = client.audio_classification(", py_str(SAMPLE_AUDIO), ", model=MODEL)"), "print(result)")
  )
}

# R: httr2 for OpenAI-compatible endpoints; reticulate + huggingface_hub otherwise.
hosted_r <- function(row, task) {
  m <- r_str(row$id)
  if (task %in% HOSTED_CHAT) {
    content <- if (task == "image-text-to-text") c(
      "  content = list(",
      "    list(type = \"text\", text = \"Describe this image in one sentence.\"),",
      paste0("    list(type = \"image_url\", image_url = list(url = ", r_str(SAMPLE_IMAGE), "))"),
      "  )")
    else "  content = \"Summarise the key ideas of transfer learning in three bullet points.\""
    return(c("# install.packages(\"httr2\")", "library(httr2)", token_r, "",
      paste0("MODEL <- ", m),
      "messages <- list(list(", "  role = \"user\",", content, "))", "",
      paste0("resp <- request(", r_str(paste0(ROUTER, "/chat/completions")), ") |>"),
      "  req_auth_bearer_token(Sys.getenv(\"HF_TOKEN\")) |>",
      "  req_body_json(list(model = MODEL, messages = messages, max_tokens = 512)) |>",
      "  req_timeout(300) |>",
      "  req_retry(max_tries = 3) |>",
      "  req_error(body = function(resp) resp_body_string(resp)) |>",
      "  req_perform()",
      "cat(resp_body_json(resp)$choices[[1]]$message$content)"))
  }
  if (task %in% HOSTED_EMBED) {
    return(c("# install.packages(\"httr2\")", "library(httr2)", token_r, "",
      paste0("MODEL <- ", m),
      "sentences <- c(\"A man is eating food.\", \"Someone is having a meal.\", \"A man is riding a horse.\")", "",
      "# OpenAI-compatible embeddings endpoint of Inference Providers",
      paste0("resp <- request(", r_str(paste0(ROUTER, "/embeddings")), ") |>"),
      "  req_auth_bearer_token(Sys.getenv(\"HF_TOKEN\")) |>",
      "  req_body_json(list(model = MODEL, input = as.list(sentences))) |>",
      "  req_retry(max_tries = 3) |>",
      "  req_error(body = function(resp) resp_body_string(resp)) |>",
      "  req_perform()",
      "emb <- do.call(rbind, lapply(resp_body_json(resp)$data, function(d) unlist(d$embedding)))",
      "emb <- emb / sqrt(rowSums(emb^2))",
      "dim(emb)",
      "round(tcrossprod(emb), 3)  # cosine similarity matrix"))
  }
  if (task == "automatic-speech-recognition") {
    return(c("# install.packages(c(\"httr2\", \"curl\"))", "library(httr2)", token_r, "",
      paste0("MODEL <- ", m),
      "audio <- tempfile(fileext = \".flac\")",
      paste0("download.file(", r_str(SAMPLE_AUDIO), ", audio, mode = \"wb\")"), "",
      "# OpenAI-compatible speech-to-text endpoint of Inference Providers",
      paste0("resp <- request(", r_str(paste0(ROUTER, "/audio/transcriptions")), ") |>"),
      "  req_auth_bearer_token(Sys.getenv(\"HF_TOKEN\")) |>",
      "  req_body_multipart(file = curl::form_file(audio), model = MODEL) |>",
      "  req_retry(max_tries = 3) |>",
      "  req_error(body = function(resp) resp_body_string(resp)) |>",
      "  req_perform()",
      "cat(resp_body_json(resp)$text)"))
  }
  c("# install.packages(\"reticulate\"); reticulate::py_install(\"huggingface_hub\")",
    "library(reticulate)", token_r, "",
    paste0("MODEL <- ", m),
    if (task == "text-to-video") "hf <- import(\"huggingface_hub\", convert = FALSE)  # keep video bytes as Python bytes"
    else "hf <- import(\"huggingface_hub\")",
    "client <- hf$InferenceClient(api_key = Sys.getenv(\"HF_TOKEN\"))", "", hosted_call_r(task, row))
}

hosted_call_r <- function(task, row) {
  mt <- row$mask_token %||% NA
  mask <- if (is.na(mt)) "[MASK]" else mt
  img <- r_str(SAMPLE_IMAGE)
  aud <- r_str(SAMPLE_AUDIO)
  switch(task,
    "text-classification" = c("result <- client$text_classification(\"I really enjoyed this product, it works perfectly.\", model = MODEL)", "print(result)"),
    "token-classification" = c("result <- client$token_classification(\"My name is Sarah and I work at the University of Seville.\", model = MODEL)", "print(result)"),
    "summarization" = c("text <- paste(\"Transfer learning reuses a model trained on a large dataset as the starting point for a new task.\",",
                        "              \"It reduces the data and compute needed, and often improves accuracy on small datasets.\",",
                        "              \"Fine-tuning adapts some or all of the pretrained weights to the new task.\")",
                        "result <- client$summarization(text, model = MODEL)", "cat(result$summary_text)"),
    "translation" = c("result <- client$translation(\"The meeting has been moved to Thursday afternoon.\", model = MODEL)",
                      "cat(result$translation_text)  # some models need src_lang / tgt_lang (see the model card)"),
    "question-answering" = c("result <- client$question_answering(question = \"Where does Sarah work?\",",
                             "  context = \"My name is Sarah and I work at the University of Seville.\", model = MODEL)",
                             "print(result)"),
    "zero-shot-classification" = c("result <- client$zero_shot_classification(\"The battery drains too quickly.\",",
                                   "  candidate_labels = list(\"hardware\", \"billing\", \"shipping\"), model = MODEL)",
                                   "print(result)"),
    "fill-mask" = c(paste0("result <- client$fill_mask(", r_str(paste0("The capital of France is ", mask, ".")), ", model = MODEL)"),
                    if (is.na(mt)) "# Replace [MASK] with this model's mask token if it differs (see the model card)", "print(result)"),
    "table-question-answering" = c("table <- list(Model = list(\"A\", \"B\"), Downloads = list(\"120\", \"45\"))",
                                   "result <- client$table_question_answering(table = table, query = \"Which model has more downloads?\", model = MODEL)",
                                   "print(result)"),
    "text-to-image" = c("image <- client$text_to_image(\"A watercolour illustration of a lighthouse at dawn\", model = MODEL)",
                        "image$save(\"output.png\")"),
    "text-to-video" = c("video <- client$text_to_video(\"A paper boat drifting down a rainy street\", model = MODEL)",
                        "f <- import_builtins()$open(\"output.mp4\", \"wb\")", "f$write(video)", "f$close()"),
    "image-classification" = c(paste0("result <- client$image_classification(", img, ", model = MODEL)"), "print(result)"),
    "image-segmentation" = c(paste0("result <- client$image_segmentation(", img, ", model = MODEL)"), "print(sapply(result, function(r) r$label))"),
    "object-detection" = c(paste0("result <- client$object_detection(", img, ", model = MODEL)"), "print(result)"),
    "image-to-image" = c(paste0("image <- client$image_to_image(", img, ", prompt = \"Turn the cat into a tiger\", model = MODEL)"),
                         "image$save(\"output.png\")"),
    "audio-classification" = c(paste0("result <- client$audio_classification(", aud, ", model = MODEL)"), "print(result)")
  )
}

# ---- local ----------------------------------------------------------------

local_example_py <- function(task, row) {
  conv <- "conversational" %in% row$tags[[1]]
  switch(task,
    "text-generation" = if (conv) c(
        "messages = [{\"role\": \"user\", \"content\": \"Summarise the key ideas of transfer learning in three bullet points.\"}]",
        "result = pipe(messages, max_new_tokens=256)",
        "print(result[0][\"generated_text\"][-1][\"content\"])")
      else c("result = pipe(\"Transfer learning is\", max_new_tokens=128)", "print(result[0][\"generated_text\"])"),
    "image-text-to-text" = c(
      "messages = [{\"role\": \"user\", \"content\": [",
      paste0("    {\"type\": \"image\", \"url\": ", py_str(SAMPLE_IMAGE), "},"),
      "    {\"type\": \"text\", \"text\": \"Describe this image in one sentence.\"},", "]}]",
      "result = pipe(text=messages, max_new_tokens=128)", "print(result[0][\"generated_text\"])"),
    "text-classification" = c("print(pipe(\"I really enjoyed this product, it works perfectly.\"))"),
    "token-classification" = c("print(pipe(\"My name is Sarah and I work at the University of Seville.\"))"),
    "zero-shot-classification" = c("print(pipe(\"The battery drains too quickly.\", candidate_labels=[\"hardware\", \"billing\", \"shipping\"]))"),
    "fill-mask" = c("print(pipe(f\"The capital of France is {pipe.tokenizer.mask_token}.\"))"),
    "feature-extraction" = c("features = pipe(\"A man is eating food.\")", "print(len(features[0]), \"tokens x\", len(features[0][0]), \"dims\")"),
    "table-question-answering" = c("table = {\"Model\": [\"A\", \"B\"], \"Downloads\": [\"120\", \"45\"]}",
                                   "print(pipe(table=table, query=\"Which model has more downloads?\"))"),
    "document-question-answering" = c(paste0("print(pipe(image=", py_str(SAMPLE_DOC), ", question=\"What is the invoice number?\"))")),
    "zero-shot-image-classification" = c(paste0("print(pipe(", py_str(SAMPLE_IMAGE), ", candidate_labels=[\"cat\", \"dog\", \"car\"]))")),
    "zero-shot-object-detection" = c(paste0("print(pipe(", py_str(SAMPLE_IMAGE), ", candidate_labels=[\"cat\", \"remote control\"]))")),
    "depth-estimation" = c(paste0("result = pipe(", py_str(SAMPLE_IMAGE), ")"), "result[\"depth\"].save(\"depth.png\")"),
    "image-feature-extraction" = c(paste0("features = pipe(", py_str(SAMPLE_IMAGE), ")"), "print(len(features[0]), \"x\", len(features[0][0]))"),
    "image-segmentation" = c(paste0("result = pipe(", py_str(SAMPLE_IMAGE), ")"), "print([r[\"label\"] for r in result])"),
    "mask-generation" = c(paste0("result = pipe(", py_str(SAMPLE_IMAGE), ", points_per_batch=64)"), "print(len(result[\"masks\"]), \"masks\")"),
    "image-classification" = , "object-detection" = c(paste0("print(pipe(", py_str(SAMPLE_IMAGE), "))")),
    "automatic-speech-recognition" = c(paste0("print(pipe(", py_str(SAMPLE_AUDIO), ")[\"text\"])")),
    "audio-classification" = c(paste0("print(pipe(", py_str(SAMPLE_AUDIO), "))")),
    "zero-shot-audio-classification" = c(paste0("print(pipe(", py_str(SAMPLE_AUDIO), ", candidate_labels=[\"speech\", \"music\", \"noise\"]))")),
    "text-to-audio" = , "text-to-speech" = c("out = pipe(\"Hello, this is a test of the speech model.\")",
                                             "import soundfile as sf  # pip install soundfile",
                                             "sf.write(\"speech.wav\", out[\"audio\"].squeeze(), out[\"sampling_rate\"])")
  )
}

local_python <- function(row, task) {
  id <- py_str(row$id)
  big <- !is.na(row$params_b) && row$params_b > 3
  switch(local_strategy(row, task),
    pipeline = c("# pip install -U \"transformers>=5\" torch accelerate",
      "from transformers import pipeline", "",
      paste0("pipe = pipeline(", py_str(if (task == "text-to-speech") "text-to-audio" else task), ", model=", id,
             if (big) ", device_map=\"auto\"" else "", ")"),
      local_example_py(task, row)),
    seq2seq = c("# pip install -U \"transformers>=5\" torch sentencepiece",
      "from transformers import AutoTokenizer, AutoModelForSeq2SeqLM", "",
      paste0("tokenizer = AutoTokenizer.from_pretrained(", id, ")"),
      paste0("model = AutoModelForSeq2SeqLM.from_pretrained(", id, ")"), "",
      paste0("text = ", py_str(if (task == "translation") "The meeting has been moved to Thursday afternoon."
                               else "Transfer learning reuses a model trained on a large dataset as the starting point for a new task. It reduces the data and compute needed.")),
      "inputs = tokenizer(text, return_tensors=\"pt\")",
      "output = model.generate(**inputs, max_new_tokens=128)",
      "print(tokenizer.decode(output[0], skip_special_tokens=True))",
      "# Some models expect a task prefix or language codes; see the model card."),
    automodel = {
      proc <- if (!is.na(row$processor %||% NA)) row$processor else "AutoTokenizer"
      c("# pip install -U \"transformers>=5\" torch",
        paste0("from transformers import ", proc, ", ", row$auto_model), "",
        paste0("processor = ", proc, ".from_pretrained(", id, ")"),
        paste0("model = ", row$auto_model, ".from_pretrained(", id, ")"),
        paste0("# transformers 5 has no generic pipeline for '", task, "'; see the model card for the inference call."))
    },
    sentence_transformers = c("# pip install -U sentence-transformers",
      "from sentence_transformers import SentenceTransformer", "",
      paste0("model = SentenceTransformer(", id, ")"),
      "sentences = [\"A man is eating food.\", \"Someone is having a meal.\", \"A man is riding a horse.\"]",
      "embeddings = model.encode(sentences)",
      "print(embeddings.shape)",
      "print(model.similarity(embeddings, embeddings))"),
    cross_encoder = c("# pip install -U sentence-transformers",
      "from sentence_transformers import CrossEncoder", "",
      paste0("model = CrossEncoder(", id, ")"),
      "query = \"How do I reset my password?\"",
      "docs = [\"Click 'Forgot password' on the login page.\", \"Our office opens at 9am.\"]",
      "print(model.predict([(query, d) for d in docs]))  # higher = more relevant"),
    diffusers = c("# pip install -U diffusers transformers accelerate torch",
      "import torch", "from diffusers import DiffusionPipeline", "",
      paste0("pipe = DiffusionPipeline.from_pretrained(", id, ", torch_dtype=torch.bfloat16)"),
      "pipe.to(\"cuda\" if torch.cuda.is_available() else \"cpu\")",
      if (task == "text-to-image") c("image = pipe(\"A watercolour illustration of a lighthouse at dawn\").images[0]", "image.save(\"output.png\")")
      else "# See the model card for this pipeline's inputs and outputs."),
    gguf = {
      f <- pick_gguf_file(row$gguf_files[[1]])
      c("# pip install -U llama-cpp-python huggingface_hub",
        "from llama_cpp import Llama", "",
        if (is.na(f)) "# Pick one .gguf file from the repo's 'Files' tab and put its exact name here:",
        paste0("llm = Llama.from_pretrained(repo_id=", id, ", filename=", py_str(if (is.na(f)) "MODEL-FILE.gguf" else f), ", n_ctx=4096)"),
        "out = llm.create_chat_completion(messages=[",
        "    {\"role\": \"user\", \"content\": \"Summarise the key ideas of transfer learning in three bullet points.\"}])",
        "print(out[\"choices\"][0][\"message\"][\"content\"])")
    },
    download = c("# pip install -U huggingface_hub",
      "from huggingface_hub import snapshot_download", "",
      paste0("path = snapshot_download(", id, ")"),
      "print(\"Model files in\", path)",
      paste0("# This model uses the '", row$library %||% "unknown", "' library; load it as shown on its model card."))
  )
}

local_r <- function(row, task) {
  id <- r_str(row$id)
  big <- !is.na(row$params_b) && row$params_b > 3
  pre <- function(pkgs) c(paste0("# install.packages(\"reticulate\"); reticulate::py_install(c(",
                                 paste(r_str(pkgs), collapse = ", "), "))"), "library(reticulate)")
  switch(local_strategy(row, task),
    pipeline = c(pre(c("transformers>=5", "torch", "accelerate")),
      "transformers <- import(\"transformers\")", "",
      paste0("pipe <- transformers$pipeline(", r_str(if (task == "text-to-speech") "text-to-audio" else task), ", model = ", id,
             if (big) ", device_map = \"auto\"" else "", ")"),
      local_example_r(task, row)),
    seq2seq = c(pre(c("transformers>=5", "torch", "sentencepiece")),
      "transformers <- import(\"transformers\")", "",
      paste0("tokenizer <- transformers$AutoTokenizer$from_pretrained(", id, ")"),
      paste0("model <- transformers$AutoModelForSeq2SeqLM$from_pretrained(", id, ")"), "",
      paste0("text <- ", r_str(if (task == "translation") "The meeting has been moved to Thursday afternoon."
                               else "Transfer learning reuses a model trained on a large dataset as the starting point for a new task. It reduces the data and compute needed.")),
      "inputs <- tokenizer(text, return_tensors = \"pt\")",
      "output <- model$generate(input_ids = inputs$input_ids, attention_mask = inputs$attention_mask, max_new_tokens = 128L)",
      "cat(tokenizer$decode(py_get_item(output, 0L), skip_special_tokens = TRUE))",
      "# Some models expect a task prefix or language codes; see the model card."),
    automodel = {
      proc <- if (!is.na(row$processor %||% NA)) row$processor else "AutoTokenizer"
      c(pre(c("transformers>=5", "torch")), "transformers <- import(\"transformers\")", "",
        paste0("processor <- transformers$", proc, "$from_pretrained(", id, ")"),
        paste0("model <- transformers$", row$auto_model, "$from_pretrained(", id, ")"),
        paste0("# transformers 5 has no generic pipeline for '", task, "'; see the model card for the inference call."))
    },
    sentence_transformers = c(pre("sentence-transformers"),
      "st <- import(\"sentence_transformers\")", "",
      paste0("model <- st$SentenceTransformer(", id, ")"),
      "sentences <- list(\"A man is eating food.\", \"Someone is having a meal.\", \"A man is riding a horse.\")",
      "embeddings <- model$encode(sentences)",
      "dim(embeddings)",
      "print(model$similarity(embeddings, embeddings))"),
    cross_encoder = c(pre("sentence-transformers"),
      "st <- import(\"sentence_transformers\")", "",
      paste0("model <- st$CrossEncoder(", id, ")"),
      "query <- \"How do I reset my password?\"",
      "docs <- c(\"Click 'Forgot password' on the login page.\", \"Our office opens at 9am.\")",
      "pairs <- lapply(docs, function(d) tuple(query, d))",
      "model$predict(pairs)  # higher = more relevant"),
    diffusers = c(pre(c("diffusers", "transformers", "accelerate", "torch")),
      "torch <- import(\"torch\")", "diffusers <- import(\"diffusers\")", "",
      paste0("pipe <- diffusers$DiffusionPipeline$from_pretrained(", id, ", torch_dtype = torch$bfloat16)"),
      "pipe$to(if (torch$cuda$is_available()) \"cuda\" else \"cpu\")",
      if (task == "text-to-image") c("image <- pipe(\"A watercolour illustration of a lighthouse at dawn\")$images[[1]]", "image$save(\"output.png\")")
      else "# See the model card for this pipeline's inputs and outputs."),
    gguf = {
      f <- pick_gguf_file(row$gguf_files[[1]])
      c(pre(c("llama-cpp-python", "huggingface_hub")),
        "llama_cpp <- import(\"llama_cpp\")", "",
        if (is.na(f)) "# Pick one .gguf file from the repo's 'Files' tab and put its exact name here:",
        paste0("llm <- llama_cpp$Llama$from_pretrained(repo_id = ", id, ", filename = ", r_str(if (is.na(f)) "MODEL-FILE.gguf" else f), ", n_ctx = 4096L)"),
        "out <- llm$create_chat_completion(messages = list(",
        "  list(role = \"user\", content = \"Summarise the key ideas of transfer learning in three bullet points.\")))",
        "cat(out$choices[[1]]$message$content)")
    },
    download = c(pre("huggingface_hub"),
      "hf <- import(\"huggingface_hub\")", "",
      paste0("path <- hf$snapshot_download(", id, ")"),
      "cat(\"Model files in\", path)",
      paste0("# This model uses the '", row$library %||% "unknown", "' library; load it as shown on its model card."))
  )
}

local_example_r <- function(task, row) {
  conv <- "conversational" %in% row$tags[[1]]
  switch(task,
    "text-generation" = if (conv) c(
        "messages <- list(list(role = \"user\", content = \"Summarise the key ideas of transfer learning in three bullet points.\"))",
        "result <- pipe(messages, max_new_tokens = 256L)",
        "msgs <- result[[1]]$generated_text",
        "cat(msgs[[length(msgs)]]$content)")
      else c("result <- pipe(\"Transfer learning is\", max_new_tokens = 128L)", "cat(result[[1]]$generated_text)"),
    "image-text-to-text" = c(
      "messages <- list(list(role = \"user\", content = list(",
      paste0("  list(type = \"image\", url = ", r_str(SAMPLE_IMAGE), "),"),
      "  list(type = \"text\", text = \"Describe this image in one sentence.\"))))",
      "result <- pipe(text = messages, max_new_tokens = 128L)", "print(result[[1]]$generated_text)"),
    "text-classification" = "print(pipe(\"I really enjoyed this product, it works perfectly.\"))",
    "token-classification" = "print(pipe(\"My name is Sarah and I work at the University of Seville.\"))",
    "zero-shot-classification" = "print(pipe(\"The battery drains too quickly.\", candidate_labels = list(\"hardware\", \"billing\", \"shipping\")))",
    "fill-mask" = "print(pipe(paste0(\"The capital of France is \", pipe$tokenizer$mask_token, \".\")))",
    "feature-extraction" = c("features <- pipe(\"A man is eating food.\")", "cat(length(features[[1]]), \"tokens x\", length(features[[1]][[1]]), \"dims\")"),
    "table-question-answering" = c("table <- list(Model = list(\"A\", \"B\"), Downloads = list(\"120\", \"45\"))",
                                   "print(pipe(table = table, query = \"Which model has more downloads?\"))"),
    "document-question-answering" = paste0("print(pipe(image = ", r_str(SAMPLE_DOC), ", question = \"What is the invoice number?\"))"),
    "zero-shot-image-classification" = paste0("print(pipe(", r_str(SAMPLE_IMAGE), ", candidate_labels = list(\"cat\", \"dog\", \"car\")))"),
    "zero-shot-object-detection" = paste0("print(pipe(", r_str(SAMPLE_IMAGE), ", candidate_labels = list(\"cat\", \"remote control\")))"),
    "depth-estimation" = c(paste0("result <- pipe(", r_str(SAMPLE_IMAGE), ")"), "result$depth$save(\"depth.png\")"),
    "image-feature-extraction" = c(paste0("features <- pipe(", r_str(SAMPLE_IMAGE), ")"), "cat(length(features[[1]]), \"x\", length(features[[1]][[1]]))"),
    "image-segmentation" = c(paste0("result <- pipe(", r_str(SAMPLE_IMAGE), ")"), "print(sapply(result, function(r) r$label))"),
    "mask-generation" = c(paste0("result <- pipe(", r_str(SAMPLE_IMAGE), ", points_per_batch = 64L)"), "cat(length(result$masks), \"masks\")"),
    "image-classification" = , "object-detection" = paste0("print(pipe(", r_str(SAMPLE_IMAGE), "))"),
    "automatic-speech-recognition" = paste0("cat(pipe(", r_str(SAMPLE_AUDIO), ")$text)"),
    "audio-classification" = paste0("print(pipe(", r_str(SAMPLE_AUDIO), "))"),
    "zero-shot-audio-classification" = paste0("print(pipe(", r_str(SAMPLE_AUDIO), ", candidate_labels = list(\"speech\", \"music\", \"noise\")))"),
    "text-to-audio" = , "text-to-speech" = c("out <- pipe(\"Hello, this is a test of the speech model.\")",
      "sf <- import(\"soundfile\")  # reticulate::py_install(\"soundfile\")",
      "sf$write(\"speech.wav\", drop(out$audio), as.integer(out$sampling_rate))")
  )
}

# ---- entry point ------------------------------------------------------------

build_snippet <- function(row, task, lang = c("python", "r"), mode = c("hosted", "local")) {
  lang <- match.arg(lang)
  mode <- match.arg(mode)
  if (mode == "hosted" && !snippet_modes(row, task)[["hosted"]]) mode <- "local"
  body <- if (mode == "hosted") {
    if (lang == "python") hosted_python(row, task) else hosted_r(row, task)
  } else {
    if (lang == "python") local_python(row, task) else local_r(row, task)
  }
  paste(c(header_lines(row, task, lang, mode), body), collapse = "\n")
}
