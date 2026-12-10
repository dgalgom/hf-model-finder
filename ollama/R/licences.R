# Licence classes from the licence files that Ollama publishes with each model.
#
# The registry stores licences as full text (often several files: a licence
# and an acceptable-use policy), not as identifiers. Each file is classified
# by the first matching pattern in data/licence_patterns.csv, looking only at
# its opening characters (its title). Acceptable-use policies are set aside;
# the model gets the most restrictive class among its remaining files. A model
# with no licence file, or one no pattern recognises, is "review".
#
# This is an indicative reading of the licence title, not legal advice.

LICENCE_ORDER <- c("permissive", "copyleft", "conditional", "review", "non-commercial")

load_licence_patterns <- function(dir = app_dir()) {
  p <- utils::read.csv(file.path(dir, "data", "licence_patterns.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  p$within <- as.integer(p$within)
  p
}

# One licence text -> list(class, label, note).
classify_licence_text <- function(text, patterns) {
  if (is.null(text) || is.na(text) || !nzchar(trimws(text))) {
    return(list(class = "review", label = "Empty licence file", note = "Read the model page before commercial use"))
  }
  t <- tolower(squish(gsub("[*#_]", " ", substr(text, 1, 2000))))
  for (i in seq_len(nrow(patterns))) {
    if (grepl(patterns$pattern[i], substr(t, 1, patterns$within[i]), perl = TRUE)) {
      return(list(class = patterns$class[i], label = patterns$label[i], note = patterns$note[i]))
    }
  }
  list(class = "review", label = "Custom licence", note = "Licence not recognised - read it before commercial use")
}

# Several licence texts of one model -> one class (the most restrictive).
classify_model_licence <- function(texts, patterns) {
  if (!length(texts)) {
    return(list(class = "review", label = "No licence published",
                note = "No licence file is published with this model on Ollama - check the model's source before commercial use"))
  }
  parts <- lapply(texts, classify_licence_text, patterns = patterns)
  parts <- parts[vapply(parts, function(p) p$class != "aup", logical(1))]
  if (!length(parts)) {
    return(list(class = "review", label = "Only a use policy published",
                note = "Only an acceptable-use policy is published - check the model's licence before commercial use"))
  }
  rank <- match(vapply(parts, `[[`, "", "class"), LICENCE_ORDER)
  worst <- parts[[which.max(rank)]]
  labels <- unique(vapply(parts, `[[`, "", "label"))
  list(class = worst$class, label = paste(labels, collapse = " + "), note = worst$note)
}
