# Reference tables shipped with the app (see data/ for provenance in README).

load_tasks <- function(dir = app_dir()) {
  t <- utils::read.csv(file.path(dir, "data", "tasks.csv"), stringsAsFactors = FALSE)
  t$hidden <- as.logical(t$hidden)
  t <- t[!t$hidden & t$id != "other", ]
  # Tasks where the model consumes or produces natural language, so the
  # English-language requirement is meaningful. Pure vision / tabular / RL
  # tasks are exempt from the language filter.
  t$language_relevant <- t$modality %in% c("nlp", "audio", "multimodal") |
    grepl("text", t$id, fixed = TRUE)
  t$language_relevant[t$id %in% c("voice-activity-detection", "audio-to-audio")] <- FALSE
  t
}

task_choices <- function(tasks) {
  groups <- c(nlp = "Natural language", multimodal = "Multimodal", cv = "Computer vision",
              audio = "Audio", tabular = "Tabular & time series", rl = "Reinforcement learning",
              other = "Other")
  out <- lapply(names(groups), function(m) {
    s <- tasks[tasks$modality == m, ]
    s <- s[order(s$label), ]
    setNames(s$id, s$label)
  })
  names(out) <- groups
  out[lengths(out) > 0]
}

load_licences <- function(dir = app_dir()) {
  utils::read.csv(file.path(dir, "data", "licenses.csv"), stringsAsFactors = FALSE)
}

# Licence id -> class. Anything not in the table (custom ids set via
# `license: other` + `license_name`, or missing) is "review".
classify_licence <- function(licence_id, licences) {
  id <- tolower(trimws(as.character(licence_id)))
  cls <- licences$class[match(id, licences$id)]
  cls[is.na(cls)] <- "review"
  cls
}

licence_note <- function(licence_id, licences) {
  id <- tolower(trimws(as.character(licence_id)))
  note <- licences$note[match(id, licences$id)]
  ifelse(is.na(note), "Licence not in the classified list - read before commercial use", note)
}
