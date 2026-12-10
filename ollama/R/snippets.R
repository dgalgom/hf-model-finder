# Ready-to-run code for the chosen model. Every call pattern is taken from
# Ollama's own documentation (checked 10 Dec 2026):
#   CLI          `ollama run <tag>`; cloud tags after `ollama signin` (docs.ollama.com/cloud/models)
#   Python       ollama.chat / ollama.embed (ollama-python README; model pages);
#                cloud: Client(host='https://ollama.com', headers={'Authorization': 'Bearer ...'})
#   REST (R, cURL) POST /api/chat with "stream": false -> message.content;
#                POST /api/embed {model, input} -> embeddings (docs.ollama.com/api)
#   Decision     `ollama run <tag> --ask "..." < file` (docs.ollama.com/capabilities/decision)
#   Server (SSH) commands run on the server inside an SSH session: ollama pull,
#                ollama stop, preload with keep_alive -1 and ollama ps
#                (docs.ollama.com/cli, docs.ollama.com/faq). The commands are not
#                passed as quoted ssh arguments, because Windows PowerShell 5.1
#                drops nested quotes in arguments to native programs.

SNIPPET_LANGS <- c("Command line" = "cli", "Python" = "python", "R" = "r", "cURL" = "curl")
SERVER_LANG <- c("Server (SSH)" = "ssh")   # local searches only
# Placeholders in the server snippet; the page fills them in the browser only.
SSH_PLACEHOLDERS <- c(host = "user@server", current = "CURRENT_MODEL")
SNIPPET_MODES <- c("My machine (local Ollama)" = "local", "Ollama Cloud API (API key)" = "cloud")

snippet_ext <- function(lang) switch(lang, python = ".py", r = ".R", ".sh")

# kind: "chat", "embed" or "decision", from the task of the search.
snippet_kind <- function(task, tasks) {
  route <- tasks$eval_route[match(task, tasks$id)]
  if (identical(task, "decision")) "decision" else if (identical(route, "embed")) "embed" else "chat"
}

q1 <- function(x) gsub("'", "\\\\'", x)   # for single-quoted Python strings

# One-off set-up through a local Ollama. Cloud tags (":cloud", "-cloud") run on
# Ollama's servers through a signed-in local Ollama (ollama-python README).
setup_cmd <- function(tag) {
  if (grepl("(:|-)cloud$", tag)) sprintf("ollama signin && ollama pull %s", tag) else sprintf("ollama pull %s", tag)
}

build_snippet <- function(row, kind, lang, mode) {
  tag <- row$tag
  if (is.na(tag)) tag <- row$name
  if (lang == "ssh") return(server_snippet(tag))
  if (mode == "cloud") {
    api <- row$api_name
    if (is.na(api)) api <- tag
  }
  if (kind == "decision") {
    return(paste(c(
      "# Decision models answer yes/no, choice and scoring questions (Ollama v0.35.0 or later).",
      "# More examples: https://docs.ollama.com/capabilities/decision",
      if (mode == "cloud") "ollama signin" else setup_cmd(tag),
      sprintf('ollama run %s --ask "Is a refund being requested?" < ticket.txt', tag)), collapse = "\n"))
  }
  if (lang == "cli") {
    return(paste(c(
      if (mode == "cloud") c("# Cloud models run on Ollama's servers; sign in once:", "ollama signin")
      else c("# Once (downloads the model, or registers a cloud tag):", setup_cmd(tag)),
      if (kind == "embed") c("# Embedding models are used through the API (see the Python, R or cURL tabs).",
                             sprintf("curl http://localhost:11434/api/embed -d '{\"model\": \"%s\", \"input\": \"Why is the sky blue?\"}'", tag))
      else sprintf('ollama run %s "Why is the sky blue?"', tag)), collapse = "\n"))
  }
  if (lang == "python") {
    if (mode == "cloud") {
      return(paste(c(
        "# pip install ollama   - set OLLAMA_API_KEY (create one at https://ollama.com/settings/keys)",
        "import os",
        "from ollama import Client",
        "",
        "client = Client(host='https://ollama.com', headers={'Authorization': 'Bearer ' + os.environ['OLLAMA_API_KEY']})",
        if (kind == "embed") c(
          sprintf("response = client.embed(model='%s', input=['The sky is blue because of Rayleigh scattering'])", q1(api)),
          "print(len(response.embeddings[0]))")
        else c(
          sprintf("response = client.chat(model='%s', messages=[{'role': 'user', 'content': 'Why is the sky blue?'}])", q1(api)),
          "print(response.message.content)")), collapse = "\n"))
    }
    return(paste(c(
      sprintf("# pip install ollama   - and run once: %s", setup_cmd(tag)),
      "import ollama",
      "",
      if (kind == "embed") c(
        sprintf("response = ollama.embed(model='%s', input=['The sky is blue because of Rayleigh scattering'])", q1(tag)),
        "print(len(response.embeddings[0]))")
      else c(
        sprintf("response = ollama.chat(model='%s', messages=[{'role': 'user', 'content': 'Why is the sky blue?'}])", q1(tag)),
        "print(response.message.content)")), collapse = "\n"))
  }
  base <- if (mode == "cloud") "https://ollama.com" else "http://localhost:11434"
  model <- if (mode == "cloud") api else tag
  if (lang == "r") {
    auth <- if (mode == "cloud") "  httr2::req_auth_bearer_token(Sys.getenv(\"OLLAMA_API_KEY\")) |>" else NULL
    pre <- if (mode == "cloud") "# install.packages(\"httr2\")   - set OLLAMA_API_KEY (https://ollama.com/settings/keys)"
           else sprintf("# install.packages(\"httr2\")   - and run once: %s", setup_cmd(tag))
    body <- if (kind == "embed") sprintf("list(model = \"%s\", input = list(\"The sky is blue because of Rayleigh scattering\"))", model)
            else sprintf("list(model = \"%s\", messages = list(list(role = \"user\", content = \"Why is the sky blue?\")), stream = FALSE)", model)
    return(paste(c(pre,
      sprintf("resp <- httr2::request(\"%s/api/%s\") |>", base, if (kind == "embed") "embed" else "chat"),
      auth,
      sprintf("  httr2::req_body_json(%s) |>", body),
      "  httr2::req_perform() |>",
      "  httr2::resp_body_json()",
      if (kind == "embed") "length(resp$embeddings[[1]])" else "cat(resp$message$content)"), collapse = "\n"))
  }
  # cURL
  payload <- if (kind == "embed") sprintf("{\"model\": \"%s\", \"input\": \"Why is the sky blue?\"}", model)
             else sprintf("{\"model\": \"%s\", \"messages\": [{\"role\": \"user\", \"content\": \"Why is the sky blue?\"}], \"stream\": false}", model)
  paste(c(
    if (mode == "cloud") "# Set OLLAMA_API_KEY first (https://ollama.com/settings/keys)" else sprintf("# Run once: %s", setup_cmd(tag)),
    sprintf("curl %s/api/%s \\", base, if (kind == "embed") "embed" else "chat"),
    if (mode == "cloud") "  -H \"Authorization: Bearer $OLLAMA_API_KEY\" \\",
    sprintf("  -d '%s'", payload)), collapse = "\n")
}

# Switch the model a chat app's Ollama server runs (e.g. the base model behind
# an Open WebUI custom model). Only `tag` comes from the app's data (checked by
# valid_name() when the library was read); the placeholders are filled in the
# browser.
server_snippet <- function(tag) {
  h <- SSH_PLACEHOLDERS[["host"]]; cur <- SSH_PLACEHOLDERS[["current"]]
  paste(c(
    sprintf("# Switch the Ollama server behind your chat app to %s.", tag),
    "# 1. From your computer, open a session on the server that runs Ollama:",
    sprintf("ssh %s", h),
    "",
    "# 2. On the server: see which model is loaded now (NAME) and its memory use",
    "ollama ps",
    "",
    "# 3. Download the new model",
    sprintf("ollama pull %s", tag),
    "",
    "# 4. Free the memory of the model loaded now",
    sprintf("ollama stop %s", cur),
    "",
    "# 5. Load the new model and keep it in memory (keep_alive -1 = until stopped)",
    sprintf("curl -s http://localhost:11434/api/generate -d '{\"model\": \"%s\", \"keep_alive\": -1}'", tag),
    "ollama ps   # check: the new model, its size and the GPU/CPU split",
    "",
    "# Optional: free the old model's disk space",
    sprintf("# ollama rm %s", cur),
    "",
    "# 6. Point your chat app at the new model. Unloading the old one is not enough:",
    "#    the app would load it again with its next message.",
    "#    Open WebUI, for a custom model such as \"Kraken\": Workspace > Models >",
    sprintf("#    edit the model > Base Model: %s > Save. Check its system prompt", tag),
    "#    if it names the old model or its maker.",
    "# If Ollama runs in Docker, put  docker exec -it <container>  before each",
    "# ollama command, and run the curl line inside the container's network."), collapse = "\n")
}
