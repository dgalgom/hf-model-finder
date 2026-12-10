# Reference tables shipped with the app.
#
# data/tasks.csv: the tasks offered in the sidebar. Each is a capability badge
# of ollama.com, except "chat", which means any model without the embedding or
# decision badge (those are not chat models). eval_route says which API call
# the own-data evaluation uses (empty: not available).
# data/licence_patterns.csv: see R/licences.R.

load_tasks <- function(dir = app_dir()) {
  t <- utils::read.csv(file.path(dir, "data", "tasks.csv"), stringsAsFactors = FALSE, na.strings = "")
  t
}

task_choices <- function(tasks) setNames(tasks$id, tasks$label)

# Extra capabilities a user can prefer (the task-match signal).
PREFERABLE <- c("Tool calling" = "tools", "Reasoning (thinking)" = "thinking", "Vision" = "vision", "Audio" = "audio")

has_task <- function(capabilities, task, tasks) {
  cap <- tasks$capability[match(task, tasks$id)]
  vapply(capabilities, function(c) {
    if (is.na(cap)) !any(c %in% c("embedding", "decision")) else cap %in% c
  }, logical(1))
}
