# Regenerate ollama/manifest.json for Posit Connect Cloud (Model Finder for Ollama).
#
# Run from the ollama/ folder whenever a package is added, removed or
# upgraded:
#
#   Rscript deploy/write-manifest.R
#
# This manifest sits next to the primary file (ollama/app.R) and describes
# only this app. The repository root's manifest.json is HF Model Finder's.
#
# The manifest records the exact package versions installed in *this* R
# library, so run it in the library you tested the app with.

if (!requireNamespace("rsconnect", quietly = TRUE)) {
  stop("Install rsconnect first: install.packages(\"rsconnect\")", call. = FALSE)
}
if (!file.exists("app.R") || !file.exists("R/parse.R")) stop("Run this from the ollama/ folder.", call. = FALSE)

# rsconnect records each package's repository from this option; without a
# CRAN URL the server has no place to install packages from.
if (is.null(getOption("repos")) || identical(unname(getOption("repos")["CRAN"]), "@CRAN@")) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

# Bundle only what git tracks, so local secrets (.Renviron), caches and
# session files cannot slip in. Leave out what the running app never reads:
# tests (they would add testthat), this deploy folder (it would add
# rsconnect itself as a dependency), the Docker files and the demo builder.
# git ls-files run here lists paths relative to this folder.
files <- system2("git", "ls-files", stdout = TRUE)
if (!length(files)) stop("`git ls-files` returned nothing.", call. = FALSE)
files <- files[!grepl("^(tests|deploy)/", files) & !files %in% c("manifest.json", "Dockerfile", ".dockerignore", "demo/build_fixtures.R")]

rsconnect::writeManifest(appDir = ".", appFiles = files, appPrimaryDoc = "app.R")

# rsconnect snapshots dependencies with renv inside a temporary copy of the
# bundle, and renv writes a .Rbuildignore there, which then gets listed. Drop
# any listed file that is not in the repository.
m <- jsonlite::read_json("manifest.json")
stray <- setdiff(names(m$files), files)
if (length(stray)) {
  m$files[stray] <- NULL
  message("Removed from the file list (not in the repository): ", paste(stray, collapse = ", "))
}
# rsconnect looks each package up in available.packages() to record its
# repository URL; when the CRAN index cannot be reached, the URL is left
# null. Fill it in for packages whose installed DESCRIPTION says they come
# from CRAN, which is the same URL the lookup would have recorded.
cran_url <- unname(getOption("repos")["CRAN"])
for (pkg in names(m$packages)) {
  p <- m$packages[[pkg]]
  if (is.null(p$Repository) && identical(p$Source, "CRAN") &&
      identical(p$description$Repository, "CRAN")) {
    m$packages[[pkg]]$Repository <- cran_url
  }
}

missing_repo <- vapply(m$packages, function(p) is.null(p$Repository), logical(1))
if (any(missing_repo)) {
  stop("Packages without a repository URL: ", paste(names(which(missing_repo)), collapse = ", "), call. = FALSE)
}
jsonlite::write_json(m, "manifest.json", auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA)
message("manifest.json: R ", m$platform, ", ", length(m$packages), " packages, ", length(m$files), " files.")
