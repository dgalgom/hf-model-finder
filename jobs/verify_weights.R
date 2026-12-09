#!/usr/bin/env Rscript
# Batch lineage + weight verification, outside the Shiny app (same code as the app).
#
# Usage (from the app directory, on a machine that can reach huggingface.co):
#   Rscript jobs/verify_weights.R --model Qwen/Qwen3-8B [--per-relation 8] [--rows 64] [--out lineage.csv]
#
# Set HF_TOKEN for gated repos and a higher rate limit. Only the safetensors
# headers and the first --rows rows of a few matrices per model are downloaded.

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(paste0("--", name), args)
  if (is.na(i) || i == length(args)) default else args[i + 1]
}
model <- opt("model")
if (is.null(model)) stop("Usage: Rscript jobs/verify_weights.R --model owner/name [--per-relation 8] [--rows 64] [--out file.csv]")
per_relation <- as.integer(opt("per-relation", "8"))
rows <- as.integer(opt("rows", "64"))
out <- opt("out", paste0("lineage_", gsub("[^A-Za-z0-9._-]+", "_", model), ".csv"))

app_dir <- normalizePath(".")
if (!file.exists(file.path(app_dir, "R", "weights.R"))) stop("Run this script from the hf-model-finder directory.")
options(hfmf.app_dir = app_dir)
for (f in list.files(file.path(app_dir, "R"), full.names = TRUE)) source(f)

client <- make_client("live", cache = make_cache())
cat("Mapping lineage of", model, "...\n")
lin <- fetch_lineage(client, model, per_relation)
sm <- lineage_summary(lin)
cat(sprintf("%d models, %d links (%d consistent, %d with notes, %d inconsistent, %d not checkable)\n",
            sm$n_nodes, sm$n_edges, sm$counts[["consistent"]], sm$counts[["note"]], sm$counts[["inconsistent"]], sm$counts[["unchecked"]]))
cat(sprintf("Verifying %d link(s) with the weights (%d rows per matrix) ...\n", sm$n_weight, rows))
lin <- verify_lineage_weights(lin, client, http_range_fetcher, rows)

tab <- lineage_table(lin)
tab$Model <- lin$nodes$id
utils::write.csv(tab, out, row.names = FALSE)
e <- lin$edges[lin$edges$weight_eligible, , drop = FALSE]
if (nrow(e)) print(data.frame(child = e$child, verdict = e$weight_verdict, median_distance = round(e$weight_distance, 4),
                              matrices = e$weight_tensors), row.names = FALSE)
cat("Written:", out, "\n")
