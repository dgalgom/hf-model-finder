# Model Finder for Ollama

A Shiny app that recommends a model from [Ollama's public library](https://ollama.com/library)
for a task: to download and run on your own machine, or to use on Ollama Cloud.
It mirrors [HF Model Finder](../README.md) (same layout, scoring approach, verdict
and own-data evaluation), adapted to what Ollama publishes.

> An independent open-source tool. It is not made, endorsed or supported by Ollama.

## Run it

From this folder:

```bash
Rscript -e 'shiny::runApp(".")'
```

Offline demo, on a recorded snapshot of ollama.com (see `demo/PROVENANCE.md`):

```bash
OMF_DEMO=1 Rscript -e 'shiny::runApp(".")'
```

Tests (offline, on the demo snapshot):

```bash
Rscript tests/testthat.R
```

Packages: see `DESCRIPTION` (the same as HF Model Finder, plus `xml2`). Docker:
`docker build -t omf .` then `docker run -p 7860:7860 omf`.

**Posit Connect Cloud:** publish the repository with primary file
`ollama/app.R`. This folder has its own `manifest.json`, which pins this app's
packages and lists only this folder's files. The `manifest.json` at the
repository root belongs to HF Model Finder. Set `OMF_DEMO=1` under the content's
Variables for the offline demo. After changing dependencies, run
`Rscript deploy/write-manifest.R` from this folder and commit the new manifest.

## What it does

1. Reads the library listing: each model's capabilities (tools, thinking,
   vision, embedding, audio, decision), all-time pulls, tag count, last update
   and whether it runs on Ollama Cloud.
2. Keeps models for the chosen task and target, ranks them by pulls and
   analyses the top N (10 to 60, default 30).
3. For each one, reads its tags page and chooses the tag it will be ranked on.
   - **My machine:** the default tag. With a memory limit, the largest standard
     tag whose download fits. With a minimum context window, a tag that meets it.
   - **Ollama Cloud:** the model's cloud tag, plus its usage tier from the cloud
     search page.
4. Reads the chosen tag's licence files from the Ollama registry and classifies
   them, using the patterns in `data/licence_patterns.csv`. Non-commercial
   licences are always excluded.
5. Scores the models on four signals and explains the pick: drivers, runner-up,
   robustness under four alternative weightings, evidence coverage, a smaller or
   cheaper alternative, and caveats.

| Signal | From | Used |
|---|---|---|
| Downloads | all-time pulls on the library page (percentile, log scale) | always |
| Task match | share of the extra capabilities you prefer | when you prefer some |
| Context window | the chosen tag's context window (percentile) | always |
| Price | cloud usage tier: Low, Medium, High, Extra High | Ollama Cloud searches only |

These are the only comparable facts the model pages publish. They measure
adoption, fit and price, **not answer quality**: Ollama publishes no benchmark
results. The "Evaluate on your data" tab runs your own examples against the
shortlist:

- Chat models: `/api/chat` at temperature 0, scored by exact match, token F1 and ROUGE-L.
- Embedding models: `/api/embed`, scored by the Spearman and Pearson correlation
  of cosine similarity with your scores.

## Data sources and the choice of a live catalog

Ollama has no catalog API, so this app reads public pages:

- `ollama.com/library`
- `ollama.com/library/{model}/tags`
- `ollama.com/search?c=cloud` (later pages load with the `HX-Request` header)
- `registry.ollama.ai/v2/library/...` (manifests and licence files)
- `ollama.com/api/tags` (the cloud API's model list)

`robots.txt` allows `/library` and `/search`. The app makes about 30 to 180
requests per uncached search: at most 4 in parallel per host, with retries
and back-off. Responses are cached and shared for 6 hours.

The API-only alternatives were measured on 10 Dec 2026 before choosing this route:

- **The cloud API's list** (`ollama.com/api/tags`) has 25 models, 9% of the
  library's 278. That is below the 80% coverage set as the bar.
- **A local Ollama server's** `/api/tags` lists only the models its owner has
  pulled, so it cannot stand in for the catalog.

**Risk accepted by the project owner:** Ollama's Terms of Service (section 4)
forbid using "automated means to access our services without permission". This
app reads public pages automatically without that permission. If Ollama
objects or offers a catalog API, switch to it. HTML parsing also breaks when the
site's layout changes. The parsers fail with a clear message instead of
returning wrong data, and `tests/testthat/test-parse.R` checks them against the
recorded pages.

## Configuration (environment variables)

| Variable | Default | Effect |
|---|---|---|
| `OMF_DEMO` | unset | `1`: offline demo on `demo/fixtures.json.gz` |
| `OMF_WORKERS` | `2` | background R processes for searches; `0` runs them in the app process |
| `OMF_CACHE_DIR` | temp dir | shared response cache |
| `OMF_CACHE_HOURS` | `6` | cache lifetime |
| `OMF_CLOUD_EVAL` | on | `0` hides evaluation with visitors' own Ollama API keys |
| `OMF_LOCAL_OLLAMA` | unset | `1` lets visitors evaluate downloadable models on this deployment's Ollama server |
| `OMF_OLLAMA_URL` | `http://localhost:11434` | that server's address |
| `OMF_OPERATOR`, `OMF_CONTACT` | unset | shown in the privacy notice |
| `OMF_FAKE_EVAL` | unset | developer test doubles for the evaluation screens (marked in the UI) |

A visitor's Ollama API key is held only in their session's memory and in the
background process that runs their evaluation. It is never written to disk,
cached or logged.

## Limitations

- Pulls are all-time totals (Ollama shows no recent counts), so older models are favoured.
- A model is ranked on one tag. Download size is a lower bound for the memory it needs.
- Licence classes are read from the title of each licence file. They are an
  indicative reading, not legal advice.
- Cloud-only models publish no licence file on Ollama, so they are "needs review".
- Decision and audio models cannot be evaluated here. They need inputs the page does not collect.

## Layout

```
app.R                 UI and server
R/                    config, HTTP client, parsers, pipeline, scoring, verdict, snippets, evaluation, notices
data/                 tasks and licence patterns
demo/                 offline snapshot, its builder and provenance
deploy/               manifest writer for Posit Connect Cloud
manifest.json         packages and files for Posit Connect Cloud
tests/testthat/       unit and end-to-end tests
www/                  styles and self-hosted fonts (copied from HF Model Finder)
```
