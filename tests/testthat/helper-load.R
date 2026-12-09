app_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
options(hfmf.app_dir = app_root)
for (f in list.files(file.path(app_root, "R"), full.names = TRUE)) source(f, local = FALSE)

# Minimal Hub model object, shaped like GET /api/models?expand=... output.
fake_model <- function(id, downloads = 1e5, likes = 100, trending = 1, licence = "apache-2.0",
                       language = "en", params_b = 7, last_modified = "2026-10-01T00:00:00.000Z",
                       relation = NULL, base = NULL, gated = FALSE, extra_tags = character()) {
  tags <- c("transformers", "text-generation", language, paste0("license:", licence),
            if (!is.null(relation)) c(paste0("base_model:", base), paste0("base_model:", relation, ":", base)),
            extra_tags)
  card <- list(license = licence)
  if (length(language)) card$language <- as.list(language)
  m <- list(id = id, author = sub("/.*$", "", id), downloads = downloads, likes = likes,
            trendingScore = trending, lastModified = last_modified, pipeline_tag = "text-generation",
            library_name = "transformers", tags = as.list(tags), gated = gated, cardData = card)
  if (!is.na(params_b)) m$safetensors <- list(parameters = list(BF16 = params_b * 1e9), total = params_b * 1e9)
  m
}
