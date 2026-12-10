# User-facing notices: privacy, data flows, independence and the licence disclaimer.
# Statements here describe what the code does; keep them in step with it.
#   OMF_OPERATOR  who runs this deployment (shown in the notice; optional)
#   OMF_CONTACT   how to reach them, e.g. an e-mail address or URL (optional)

INDEPENDENCE_NOTICE <- paste(
  "An independent open-source tool. It is not made, endorsed or supported by Ollama;",
  "\"Ollama\" names the public model library it reads.")

LICENCE_DISCLAIMER <- paste(
  "Licence classes are an indicative reading of the licence files Ollama publishes with each model, not legal advice.",
  "Read the licence itself before commercial use.")

UPLOAD_NOTICE <- paste(
  "Your examples are sent to the Ollama server you choose (Ollama's cloud with your API key, or this deployment's own Ollama server).",
  "Do not upload personal or confidential data unless you are allowed to share it there.",
  "The uploaded file is deleted when you close this page.")

operator_info <- function() {
  list(operator = trimws(Sys.getenv("OMF_OPERATOR")), contact = trimws(Sys.getenv("OMF_CONTACT")))
}

privacy_notice <- function(cache_hours = cache_ttl_hours(), info = operator_info(),
                           cloud_eval = cloud_eval_enabled(), local_eval = local_eval_enabled()) {
  li <- htmltools::tags$li
  intro <- c(if (nzchar(info$operator)) sprintf("This deployment of Model Finder for Ollama is run by %s.", info$operator),
             if (nzchar(info$contact)) sprintf("Contact: %s.", info$contact))
  htmltools::div(class = "privacy-notice",
    if (length(intro)) htmltools::p(paste(intro, collapse = " ")),
    htmltools::p(INDEPENDENCE_NOTICE),
    htmltools::h4("What is sent where"),
    htmltools::tags$ul(
      li(sprintf(paste("Searches: your task, keyword and filters are processed on this server, which reads public pages",
        "from ollama.com (the model library, tag lists and cloud model list) and licence files from registry.ollama.ai.",
        "Nothing that identifies you is added to those requests. Responses are cached on the server for %g hours and shared between users."),
        cache_hours)),
      if (cloud_eval) li(paste("Evaluate on your data with Ollama Cloud: your examples and your API key are sent to ollama.com",
        "(the Ollama Cloud API), and usage counts against your Ollama account. The key is kept only in your session's memory",
        "and in the background process that runs your evaluation; it is never written to disk, cached or logged.",
        "Ollama's Cloud FAQ states that it does not store or log prompt and response content.")),
      if (local_eval) li(sprintf(paste("Evaluate on your data with this deployment's Ollama server (%s): your examples are sent",
        "to that server, which is run by the operator of this deployment."), local_ollama_url())),
      if (cloud_eval || local_eval) li(paste("Uploaded examples are kept in temporary storage only while your page is open",
        "and are deleted when you close it. Results stay in your session; download them if you need them.")),
      li(paste("The app itself sets no cookies and uses no analytics or tracking. Fonts and scripts are served by this app,",
        "so it makes your browser contact no third parties. The hosting platform may set technical cookies and keep",
        "standard access logs (such as IP addresses); see its own privacy policy."))),
    htmltools::h4("Recommendations and licences"),
    htmltools::tags$ul(
      li(LICENCE_DISCLAIMER),
      li(paste("Rankings use only what the Ollama model pages show (capabilities, pulls, context windows and cloud usage tiers),",
        "read at the time of the search. They measure adoption, fit, price and size, not answer quality:",
        "evaluate shortlisted models on your own task before relying on one."))),
    htmltools::p(class = "fine", "Model Finder for Ollama is open source (MIT licence) and provided without warranty."))
}
