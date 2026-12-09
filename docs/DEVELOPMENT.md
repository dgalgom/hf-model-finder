# Development

This guide is for contributors: how to run the tests, how the code is organised, and what has been verified so far. To use the app, see the [README](../README.md); to host it, see [Deployment and configuration](DEPLOYMENT.md).

- [Running the tests](#running-the-tests)
- [Project layout](#project-layout)
- [Data sources and API calls](#data-sources-and-api-calls)
- [How the code snippets are checked](#how-the-code-snippets-are-checked)
- [What was verified](#what-was-verified)
- [Tested environment](#tested-environment)

## Running the tests

```r
install.packages("testthat")
```

```bash
cd hf-model-finder && Rscript tests/testthat.R
```

The suite covers:
- parsing, licences, filters, scoring and the verdict;
- the HTTP cache and the client's token handling;
- code snippets, plus evaluation metrics, requests and access modes;
- visitor tokens: which token each request carries (never the server's by mistake), the token check, cache isolation and private-repo filtering;
- lineage checks, safetensors decoding and weight verdicts;
- end-to-end runs on the demo data.

The Python snippet check runs when `python3` with `huggingface_hub` and `transformers` is available, and is skipped otherwise. `tests/live/smoke_live.R` is an optional smoke test against the live Hub.

**Developer test modes**, for checking the interface without real credentials or charges. Each shows a "Developer test mode" banner; never use them in a real deployment.
- `HFMF_FAKE_EVAL=1`: synthetic evaluation outputs.
- `HFMF_FAKE_WEIGHTS=1`: synthetic safetensors.
- `HFMF_FAKE_TOKEN=1`: any well-formed visitor token is accepted without asking Hugging Face. The Hub treats public requests with an unknown token as anonymous, so the live flow can be tested end to end.

## Project layout

```
app.R                 UI and server
R/config.R            weights, scenarios, thresholds (single source of truth)
R/http_client.R       httr2 client: retries, parallel batches, shared disk cache, demo transport
R/parse.R             Hub JSON -> data frames
R/pipeline.R          pool -> filters -> enrichment -> benchmark signal
R/github.R            GitHub repo detection (affinity rule) and documentation checks
R/scoring.R           normalisation, composite, missing-evidence policy
R/verdict.R           rules-based recommendation text
R/snippets.R          R / Python code generator (hosted and local)
R/eval.R              own-data evaluation: CSV checks, requests, metrics
R/eval_access.R       evaluation access modes (off / byo / server) and run limits
R/visitor_token.R     visitors' own Hugging Face tokens: check (whoami), client choice
R/lineage.R           lineage network: levels 1-2
R/weights.R           level 3: safetensors range reads, decoding, distances
R/notices.R           privacy notice, upload notice and licence disclaimer
R/ui_components.R     verdict card, snippet panel, score breakdown chart, tables, detail view
R/dev_fakes.R         developer test doubles (HFMF_FAKE_EVAL / _WEIGHTS / _TOKEN only)
R/reference_data.R    loads data/tasks.csv and data/licenses.csv
R/utils.R             shared helpers
jobs/verify_weights.R command-line lineage + weight check
data/tasks.csv        57 tasks from @huggingface/tasks v0.22.41 (with modality)
data/licenses.csv     Hub licence identifiers -> commercial-use class
demo/                 offline snapshot + PROVENANCE.md + build script
www/app.css           app styles
www/fonts/            self-hosted Schibsted Grotesk (SIL OFL 1.1)
docs/                 these guides and the README screenshots
deploy/hf-space/      Hugging Face Space (Docker) wrapper: builds this repo at a pinned commit
deploy/write-manifest.R  regenerates manifest.json (Posit Connect Cloud) from git-tracked files
manifest.json         R and package versions for Posit Connect Cloud
tests/testthat/       unit and integration tests
tests/python/         semantic checker for generated Python snippets
tests/live/           optional smoke test against the live Hub
```

All thresholds live in [`R/config.R`](../R/config.R) and are listed on the app's **Method & sources** tab. After adding, removing or upgrading a package, run `Rscript deploy/write-manifest.R` and commit the new `manifest.json`.

## Data sources and API calls

- **Candidate pool:** three calls to `GET /api/models?pipeline_tag=<task>`, sorted by downloads, likes and trending score (100 each). The app uses the `pipeline_tag` parameter rather than a tag filter, because tag filters also return models of other tasks.
- **Analysis:** for each of the top N models, `GET /api/models/{id}?expand=evalResults,siblings,inferenceProviderMapping`, the model card (`README.md`), the benchmark leaderboards (`GET /api/datasets/{id}/leaderboard`) and the GitHub repository (`GET /repos/{owner}/{repo}`). Requests run in parallel, at most 6 per host.
- **Lineage:** `GET /api/models?filter=base_model:<relation>:<id>`, plus `config.json` and `adapter_config.json`. Weight verification reads safetensors headers and the first rows of 6 matrices per model with HTTP range requests.
- **Evaluation:** `router.huggingface.co` (`/v1/chat/completions`, `/v1/embeddings`, and `hf-inference/models/{id}` for classification, summarization and translation).
- **Visitor tokens:** checked with `GET /api/whoami-v2`.

## How the code snippets are checked

The code patterns were checked against huggingface_hub 2.6.0, transformers 5.27.0, sentence-transformers 6.3.0, diffusers 0.43.0 and llama-cpp-python 0.3.38.

- **R parsing:** every generated R snippet must parse.
- **Python check:** every Python snippet is executed with stubbed libraries. Hosted calls must bind to the real `InferenceClient` signatures, and pipeline tasks must exist in transformers.
- **R mocked responses:** the R chat and embeddings snippets are run against mocked API responses.

Hosted Python code uses `huggingface_hub.InferenceClient`. Hosted R code calls the OpenAI-compatible endpoints (`/v1/chat/completions`, `/v1/embeddings`, `/v1/audio/transcriptions`) directly with `httr2`, and uses `reticulate` + `huggingface_hub` for the other hosted tasks.

## What was verified

**Verified**
- API endpoints and field names against the official `huggingface_hub` 2.6.0 source (`list_models`, `ModelInfo`, `EvalResultEntry`, `get_dataset_leaderboard`, `whoami`).
- The task list against `@huggingface/tasks` 0.22.41, and licence identifiers against the Hub licence documentation.
- Tag formats (`base_model:<relation>:<id>`, `license:<id>`, language codes) against live Hub data.
- The httr2 transport (parallel batches, retries, error mapping, caching), exercised against a reachable API.
- The full app, run in Chrome in demo mode.
- **Live Hub (9 Dec 2026):** with `tests/live/smoke_live.R` and the app itself in headless Chromium, using httr2 1.3.0 and no token.
  - Search and verdict for *text-generation*: 254 candidates, 30 analysed, 90 requests in about 7 s.
  - Lineage of `Qwen/Qwen3-8B`: 13 links.
  - Weight verification: `unsloth/Qwen3-8B` identified as an identical copy; fine-tunes and merges as related.
- **Posit Connect Cloud (9 Dec 2026):** the [published demo](https://01a25a2d-886e-5e26-f4a8-48a74ba41e0c.share.connect.posit.cloud/) checked in headless Chromium. It opens a WebSocket, finishes a search in about 4 s, and renders every tab without errors. The self-hosted font loads, and no cookies are set. Pushes to `main` republish it automatically.
- **Evaluation access modes:** `off`, `byo` and `server`, checked in the browser with the developer fake transport.
- **Visitor tokens (9 Dec 2026):**
  - **With a real token, on the live demo:** the maintainer connected their own Hugging Face token and confirmed that it connects and works.
  - **Rejection, in headless Chromium:** a malformed token is refused locally, and an unknown well-formed token is rejected by Hugging Face's whoami-v2 (401), so the session stays in demo mode.
  - **Live flow, in headless Chromium, with `HFMF_FAKE_TOKEN=1`:**
    - A connected session switched from the demo to live data, and a *text-classification* search ran against the live Hub (74 requests in about 7 s).
    - The token was absent from the page and the server log. The shared cache stayed empty, while an anonymous search wrote 37 entries to it.
    - The evaluation tab reused the connected token, and **Disconnect** restored the demo.

**Not yet verified**
- **GitHub stars, live:** the test sandbox could not reach the GitHub API for third-party repositories. The app treated the signal as missing, as designed.
- **Billed evaluation calls:** not run live, to avoid charges. The request path is covered by tests with mocked responses, and `smoke_live.R --eval-model <id>` runs 6 tiny billed requests if you want to check it.
- **Docker on a real host:** the image is built and smoke-tested in CI only (demo mode); it has not yet run against the live Hub or on Hugging Face Spaces.

**Extending the sources:** leaderboards outside the Hub's Community Evals system (for example LMArena) are not included. [`R/pipeline.R`](../R/pipeline.R) is structured so that an adapter can add a source as a further signal.

## Tested environment

- **CI:** the test suite runs on every push on the current and previous R releases (R 4.6.2 and 4.5.3 in December 2026, with shiny 1.15.0, httr2 1.3.0 and promises 1.5.0), and the Docker image is built and started in demo mode.
- **R and packages:** tested with shiny 1.14.0, bslib 0.12.0, httr2 1.3.0, DT 0.34.0, future 1.83.0, promises 1.5.0 and cachem 1.1.0 on R 4.5.3 (full test suite, browser checks) and R 4.4.3 (full test suite, live smoke test). Earlier also with R 4.3.3, shiny 1.8.0, bslib 0.6.1, httr2 1.0.0, DT 0.31, future 1.33.1, promises 1.2.1 and cachem 1.0.8.
- **Layout:** also checked in a headless browser with shiny 1.10.0 + bslib 0.8.0.
- **promises:** the app requires promises >= 1.3.3 for background searches, and falls back to synchronous mode with older versions.
