# User-facing notices: privacy, data flows and the licence disclaimer.
# Statements here describe what the code does; keep them in step with it.
#   HFMF_OPERATOR  who runs this deployment (shown in the notice; optional)
#   HFMF_CONTACT   how to reach them, e.g. an e-mail address or URL (optional)

LICENCE_DISCLAIMER <- paste(
  "Licence classes are an indicative reading of each model's declared licence identifier, not legal advice.",
  "Read the licence itself before commercial use.")

UPLOAD_NOTICE <- paste(
  "Your examples are sent to Hugging Face Inference Providers, which pass them to third-party model providers.",
  "Do not upload personal or confidential data unless you are allowed to share it with them.",
  "The uploaded file is deleted when you close this page.")

operator_info <- function() {
  list(operator = trimws(Sys.getenv("HFMF_OPERATOR")), contact = trimws(Sys.getenv("HFMF_CONTACT")))
}

privacy_notice <- function(eval_mode = "off", cache_hours = cache_ttl_hours(), info = operator_info(),
                           visitor_token = FALSE) {
  li <- htmltools::tags$li
  intro <- c(if (nzchar(info$operator)) sprintf("This deployment of HF Model Finder is run by %s.", info$operator),
             if (nzchar(info$contact)) sprintf("Contact: %s.", info$contact))
  htmltools::div(class = "privacy-notice",
    if (length(intro)) htmltools::p(paste(intro, collapse = " ")),
    htmltools::h4("What is sent where"),
    htmltools::tags$ul(
      li(sprintf(paste("Searches: your task, keyword and filters are processed on this server, which requests public data",
        "from huggingface.co and api.github.com. %s",
        "Responses are cached on the server for %g hours and shared between users."),
        if (isTRUE(visitor_token)) "Unless you connect your own token, nothing that identifies you is added to those requests."
        else "Nothing that identifies you is added to those requests.", cache_hours)),
      if (isTRUE(visitor_token)) li(paste("If you connect your Hugging Face token: it is sent to this server, kept only in your session's memory",
        "and in the background process that runs your request, and is never written to disk, cached or logged.",
        "It is sent only to Hugging Face (huggingface.co and its subdomains), with the requests made for you, so Hugging Face sees them as yours.",
        "Responses fetched with your token are not put in the shared cache, and private repositories are left out of the rankings.",
        "Disconnect, or close the page, and the app discards it; you can also revoke it at any time at huggingface.co/settings/tokens.")),
      if (eval_mode != "off") li(paste("Evaluate on your data: the rows you upload are sent to Hugging Face Inference Providers",
        "(router.huggingface.co), which pass them to third-party model providers under their own terms.",
        "The uploaded file is kept in temporary storage only while your page is open and is deleted when you close it.",
        "Results stay in your session; download them if you need them.")),
      if (eval_mode == "byo") li(paste("Your Hugging Face token (pasted for the run, or connected in the sidebar) is used for your evaluation run.",
        "It is held in your session's memory and is not stored, cached or logged; usage is billed to your account.")),
      if (eval_mode == "server") li("Evaluation runs use this server's Hugging Face token and are billed to its account."),
      li(paste("The app itself sets no cookies and uses no analytics or tracking. Fonts and scripts are served by this app,",
        "so it makes your browser contact no third parties. The hosting platform may add its own assets",
        "(such as its logo), set technical cookies and keep",
        "standard access logs (such as IP addresses); see its own privacy policy."))),
    htmltools::h4("Recommendations and licences"),
    htmltools::tags$ul(
      li(LICENCE_DISCLAIMER),
      li(paste("Rankings and recommendations are produced by fixed rules from public data at the time of the search.",
        "They can be incomplete or out of date: evaluate shortlisted models on your own task before relying on them."))),
    htmltools::p(class = "fine", "HF Model Finder is open source (MIT licence) and provided without warranty."))
}
