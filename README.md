<div align="center">

# 🔎 HF Model Finder

**Find, rank and justify the best public Hugging Face model for your task, with reasoning you can audit.**

**[▶ Try the live demo](https://01a25a2d-886e-5e26-f4a8-48a74ba41e0c.share.connect.posit.cloud/)** (runs on a real Hub snapshot, no sign-in needed)

[![Live demo](https://img.shields.io/badge/live%20demo-Posit%20Connect%20Cloud-447099?logo=posit&logoColor=white)](https://01a25a2d-886e-5e26-f4a8-48a74ba41e0c.share.connect.posit.cloud/)
[![R >= 4.1](https://img.shields.io/badge/R-%E2%89%A5%204.1-276DC3?logo=r&logoColor=white)](https://www.r-project.org/)
[![Shiny](https://img.shields.io/badge/built%20with-Shiny-1f65cc?logo=rstudioide&logoColor=white)](https://shiny.posit.co/)
[![Hugging Face Hub](https://img.shields.io/badge/data-Hugging%20Face%20Hub-FFD21E?logo=huggingface&logoColor=black)](https://huggingface.co/models)
[![Deploy](https://img.shields.io/badge/deploy-Docker%20%7C%20Posit%20Connect-2496ED?logo=docker&logoColor=white)](#-deployment)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](LICENSE)

[Quick start](#-quick-start) •
[How it works](#%EF%B8%8F-how-it-works) •
[Features](#-features) •
[Configuration](#%EF%B8%8F-configuration) •
[Deployment](#-deployment) •
[Security](#-security--secrets) •
[Limits](#-what-was-verified-and-known-limits)

</div>

---

HF Model Finder is an **R Shiny app** that searches the Hugging Face Hub for the public models available for a task. It ranks them on several evidence signals and keeps only models whose licences allow **commercial use** and that are suitable for **English**. It then gives a **transparent, rules-based recommendation** (no LLM in the loop) and explains it.

<p align="center">
  <img src="docs/img/recommendation.png" width="900"
       alt="HF Model Finder: the sidebar with the task, an optional Hugging Face token box for live data, and the constraints, next to the recommendation card for deepseek-ai/DeepSeek-V3.2 with its composite score, drivers, comparison with the runner-up, robustness check and caveats">
  <br><sub>Offline demo (real Hub snapshot, 8 Dec 2026): the recommendation card explains its own reasoning. Paste your own Hugging Face token in the sidebar to switch to live data for any task.</sub>
</p>

> [!TIP]
> No network or token? Run the **offline demo**: a real snapshot of Hub data for *Text Generation* ships in [`demo/`](demo/PROVENANCE.md).

## ✨ Features

| | What you get |
|---|---|
| 🏆 **Evidence-based ranking** | 7 signals: downloads, likes, trending momentum, Hub benchmark leaderboards, GitHub stars, maintenance recency, documentation quality. Weights are adjustable. |
| ⚖️ **Licence & language filters** | Licences classified from official Hub identifiers. Non-commercial licences are always excluded. English/multilingual checks. Quantized, adapter and merge duplicates are removed. |
| 🧾 **Explained verdict** | Margin over the runner-up, the top 3 drivers, a head-to-head comparison, a robustness check under 4 alternative weightings, caveats and a High / Moderate / Low confidence level. |
| 🧪 **Evaluate on your data** | Upload 10–200 labelled examples and score up to 4 shortlisted models via Hugging Face Inference Providers. |
| 🌳 **Lineage network** | Maps a model's family (fine-tunes, adapters, merges, quantized copies), checks declared links against metadata, and can verify weights with range requests. |
| 🧑‍💻 **Ready-to-run code** | Python or R snippets, hosted (Inference Providers) or local (transformers, sentence-transformers, diffusers, llama.cpp…), with copy and download buttons. |
| 🔑 **Bring your own token** | With `HFMF_VISITOR_TOKEN=1`, visitors connect their own Hugging Face token to switch from the demo to live Hub data, on their own quota, and to run evaluations billed to their own account. |
| 📴 **Offline demo** | A real data snapshot with documented provenance, for demos and the test suite. |

## 🚀 Quick start

```r
# R >= 4.1. Install the dependencies once:
install.packages(c("shiny", "bslib", "httr2", "curl", "jsonlite", "cachem", "rlang",
                   "htmltools", "DT", "future", "promises", "testthat"))
```

```bash
git clone https://github.com/dgalgom/hf-model-finder.git
```

```bash
Rscript -e 'shiny::runApp("hf-model-finder")'             # live data from huggingface.co
```

```bash
HFMF_DEMO=1 Rscript -e 'shiny::runApp("hf-model-finder")'  # offline demo, no network needed
```

Optional: add tokens for higher rate limits and extra features. See [Configuration](#%EF%B8%8F-configuration) and [Security](#-security--secrets). *Evaluate on your data* is **off by default**; turn it on with [`HFMF_EVAL_MODE`](#who-pays-evaluation-access-modes).

### Running the tests

```bash
cd hf-model-finder && Rscript tests/testthat.R
```

The suite covers:
- parsing, licences, filters, scoring and the verdict;
- the HTTP cache;
- code snippets, plus evaluation metrics, requests and access modes (including checks that a visitor's token never leaks into results or falls back to the server's);
- lineage checks, safetensors decoding and weight verdicts;
- end-to-end runs on the demo data.

The Python snippet check runs when `python3` with `huggingface_hub` and `transformers` is available, and is skipped otherwise. `tests/live/smoke_live.R` is an optional smoke test against the live Hub.

## ⚙️ How it works

```mermaid
flowchart LR
    A["🎯 Task<br/>(pipeline_tag)"] --> B["📥 Candidate pool<br/>3 sorted listings × 100<br/>merged & de-duplicated"]
    B --> C["🚦 Constraints<br/>licence · language ·<br/>duplicates · size · gated"]
    C --> D["🔬 Enrich top N<br/>evals · model card ·<br/>leaderboards · GitHub"]
    D --> E["📊 Signals 0–1<br/>percentile ranks ·<br/>recency · docs"]
    E --> F["🧮 Weighted composite<br/>+ coverage"]
    F --> G["🧾 Rules-based verdict<br/>+ robustness check"]
```

<details open>
<summary><b>Step by step</b></summary>

1. **Candidate pool.** Three calls to `GET /api/models?pipeline_tag=<task>`, sorted by downloads, likes and trending score (100 each), then merged and de-duplicated. The app searches on the `pipeline_tag` parameter rather than a tag filter, because tag filters also return models of other tasks.
2. **Constraints.**
   - **Licences** are classified from the Hub's official identifiers ([`data/licenses.csv`](data/licenses.csv)) into five classes:

     | Class | Examples | Default |
     |---|---|---|
     | Permissive | Apache, MIT, BSD, CC-BY | ✅ accepted |
     | Copyleft | GPL, CC-BY-SA, MPL | ✅ accepted |
     | Conditional | Llama, Gemma, OpenRAIL | opt-in |
     | Custom / unknown | `other` | opt-in (needs legal review) |
     | Non-commercial | | ❌ always excluded |

   - **Language:** models declaring English or "multilingual" pass. By default, models that declare no language are kept but flagged; stricter modes are available. Models declaring only other languages are excluded. Vision, tabular and RL tasks are exempt.
   - **Duplicates:** quantized, adapter and merge copies are excluded by default, so one model isn't counted several times.
   - **Optional limits:** maximum parameter count, no gated repositories, minimum downloads.
3. **Analysis of the top N** (30 by default). For each model the app fetches:
   - its Community Evals results (`expand=evalResults`) and its model card;
   - the Hub leaderboards of the benchmarks involved (`/api/datasets/{id}/leaderboard`);
   - the GitHub stars of the model's own repository.

   Requests run in parallel, at most 6 per host.
4. **Signals (0–1).**
   - **Downloads (30 days), likes, trending score and GitHub stars:** percentile rank among the analysed candidates.
   - **Benchmarks:** mean percentile *position on the Hub's own leaderboards*. Each benchmark sets the direction of its metric (higher or lower is better), so the app doesn't have to guess it.
   - **Recency:** halves every 365 days without a commit.
   - **Documentation:** share of 7 checks passed.
5. **Composite.** A weighted sum with adjustable weights. Missing evidence scores 0.25 by default (conservative); "neutral" (0.5) and "ignore" (re-normalise) are also available. The app always shows **coverage**: the share of the weight that is backed by real data.
6. **Verdict (rules, no LLM).**
   - **Eligibility:** coverage of at least 60%, and no download anomaly. An anomaly is more than 1M downloads with fewer than 10 likes per million, which is typical of automated pulls.
   - **Margin:** the verdict reports the margin over the runner-up (under 0.02 is a tie), the three main drivers and a head-to-head comparison with the runner-up.
   - **Robustness:** the ranking is recomputed under 4 alternative weightings.
   - **Also reported:** coverage, the best option at 10B parameters or fewer, when to prefer the runner-up, caveats, and a High / Moderate / Low confidence level set by explicit rules.

</details>

All thresholds are in [`R/config.R`](R/config.R), the single source of truth, and are listed on the app's **Method & sources** tab.

<p align="center">
  <img src="docs/img/score-breakdown.png" width="800"
       alt="Score breakdown: one stacked bar per model, each segment a signal's weighted contribution, hatched segments for missing evidence">
  <br><sub>Score breakdown: each bar segment is one signal's weighted contribution; hatched segments are missing evidence.</sub>
</p>

| Default weights | |
|---|---|
| Benchmark leaderboards | 0.25 |
| Downloads (30 days) | 0.20 |
| Community likes | 0.15 |
| Documentation quality | 0.15 |
| Trending momentum | 0.10 |
| Maintenance recency | 0.10 |
| GitHub stars | 0.05 |

## 🧩 Features in depth

### 🧪 Evaluate on your data

The **Evaluate on your data** tab runs shortlisted models on your own labelled examples and scores them. Popularity and benchmarks can't tell you how well a model fits *your* task; this can.

1. Download the template for the current task, fill it in (10–200 rows) and upload it as a CSV.
2. Pick up to 4 analysed models. Only models that a provider actually serves for this task are offered, based on the Hub's `inferenceProviderMapping`; the rest are listed with the reason.
3. Confirm the billing notice and run. Chat models run at temperature 0.

| Task | Columns | Endpoint | Metrics |
|---|---|---|---|
| Text generation, image-text-to-text (text prompts) | `input`, `expected` | `/v1/chat/completions` | Exact match, token F1, ROUGE-L |
| Text / zero-shot classification | `input`, `expected` | `hf-inference/models/{id}` | Accuracy, macro-F1, label overlap |
| Summarization, translation | `input`, `expected` | `hf-inference/models/{id}` | Exact match, token F1, ROUGE-L |
| Feature extraction, sentence similarity | `text_a`, `text_b`, `score` | `/v1/embeddings` | Spearman, Pearson (cosine vs your score) |

- **Results** appear in the tab and in an **"On your own data"** section of the recommendation, which says whether your data agrees with the recommendation.
- **Downloads:** per-example outputs as CSV.
- **Requirements:** a fine-grained Hugging Face token with the *Make calls to Inference Providers* permission. Whose token, and who pays, depends on the access mode below.
- **Label names:** if a classifier returns label names that differ from yours (for example `LABEL_1`), the app warns that accuracy isn't meaningful until the labels are mapped.

#### Who pays? Evaluation access modes

Evaluation calls are billed to a Hugging Face account, so the server operator decides who pays with `HFMF_EVAL_MODE`:

| Mode | Whose token | Who pays | Use it for |
|---|---|---|---|
| `off` **(default)** | none | nobody | Public deployments: the tab explains that evaluation is turned off |
| `byo` | each visitor's own token (connected in the sidebar with `HFMF_VISITOR_TOKEN=1`, or pasted for the run); never stored, cached or logged | the visitor | Public deployments that offer evaluation |
| `server` | the server's `HF_TOKEN` | the server's account | Only behind a login (e.g. Posit Connect access control). Limited to `HFMF_EVAL_MAX_RUNS_PER_SESSION` runs per session (default 3) and `HFMF_EVAL_MAX_RUNS_PER_HOUR` per server process (default 20) |

> [!IMPORTANT]
> Never run a public deployment in `server` mode: every visitor's run would be billed to your account. For running the app on your own machine, `server` mode with your own `HF_TOKEN` is the simplest choice.

### 🌳 Lineage network (levels 1–3)

The **Lineage** tab maps any model's family. It starts from the recommended model, and you can type any `owner/name`.

- **Level 1, declared lineage:** base models upwards, plus the most downloaded fine-tunes, adapters, merges and quantized copies (`/api/models?filter=base_model:<relation>:<id>`).
- **Level 2, metadata checks:**
  - `config.json` architecture fingerprints, including the nested language backbone of multimodal models;
  - the base named in `adapter_config.json`;
  - file format (for example, a "fine-tune" that only holds GGUF files);
  - parameter count.

  Each link is marked *consistent*, *consistent with notes*, *inconsistent*, or *not checkable*. Click a node for details, or to re-centre the map on it.
- **Level 3, weight verification:** compares fine-tunes and merges with their parent when both share the architecture and have unquantized safetensors.
  - **Method:** the app reads each file's header and the first rows of 6 matrices per model through HTTP range requests.
  - **Labels:** each link becomes *identical copy*, *related*, *inconclusive* or *not related*, from the relative weight distance. Independent weights give about 1.41.
  - **Cost:** with the default 64 rows, a typical 8B family check downloads tens of MB, not tens of GB.
- **Recommendation link:** if you map the recommended model, its lineage appears in the recommendation card. An inconsistent or contradicted parent link becomes a caveat.
- **Batch mode:**

  ```bash
  Rscript jobs/verify_weights.R --model owner/name [--per-relation 8] [--rows 64] [--out file.csv]
  ```

> [!NOTE]
> **Example:** real Hub data for `Qwen/Qwen3-8B` on 8 Dec 2026, included in the demo. The app finds 18 links, 5 of them inconsistent:
> - a GGUF-only "fine-tune";
> - an "8B fine-tune" with 308K parameters;
> - three "adapters" without an adapter config.
>
> It also correctly recognises Molmo2-8B as a multimodal model built on the same backbone, and `mergekit-105` as having a changed vocabulary.

<p align="center">
  <img src="docs/img/lineage.png" width="800"
       alt="Lineage map of Qwen/Qwen3-8B: base model, fine-tunes, adapters, merges and quantized copies, with inconsistent links highlighted in orange">
  <br><sub>Lineage of Qwen/Qwen3-8B (demo data): orange links have metadata that contradicts the declared relation.</sub>
</p>

**Limits:** level 3 checks declared links; it doesn't yet search for undeclared relatives. Weight distance shows relatedness, not quality. Some multimodal wrappers aren't compared automatically, because their tensor names differ.

### 🧑‍💻 Use the recommended model: code snippets

Under the recommendation, **Use this model in your pipeline** generates ready-to-run code. You choose:

- **Model:** the recommended one, the runner-up, or the best option up to 10B parameters.
- **Language:** Python or R.
- **Where it runs:** Hugging Face API (hosted) or your own machine (local).

**Copy code** copies the snippet; **Download** saves it as a `.py` or `.R` file.

<p align="center">
  <img src="docs/img/snippet.png" width="760"
       alt="Code snippet panel: model, language and run-on selectors, with generated Python code calling the model through Hugging Face Inference Providers">
</p>

**Hosted** uses Hugging Face Inference Providers.
- It is offered only when the Hub reports the model as served by at least one provider (`inference = "warm"`) and the task is in the providers' task list. Otherwise the app explains why and shows local code.
- It needs a fine-grained `HF_TOKEN` with the *Make calls to Inference Providers* permission. Usage is billed to the Hugging Face account: PRO, Team and Enterprise include monthly credits; free accounts buy credits.
- Python uses `huggingface_hub.InferenceClient`.
- R calls the OpenAI-compatible endpoints (`/v1/chat/completions`, `/v1/embeddings`, `/v1/audio/transcriptions`) directly with `httr2`, and uses `reticulate` + `huggingface_hub` for the other hosted tasks.

**Local** code is chosen from the model's library and task:

| Library / case | Code |
|---|---|
| transformers, task with a pipeline | `pipeline(task, model=...)` |
| transformers, seq2seq summarization or translation | `AutoModelForSeq2SeqLM` + `generate` (transformers 5 removed these pipelines) |
| transformers, other tasks | loads the model's own auto-class |
| sentence-transformers | `SentenceTransformer.encode` / `similarity`, or `CrossEncoder.predict` for rerankers |
| diffusers | `DiffusionPipeline` |
| GGUF | `llama_cpp.Llama.from_pretrained` with an exact file from the repo (Q4_K_M preferred) |
| anything else | `snapshot_download` plus a pointer to the model card |

In R, local code runs the same Python libraries through `reticulate`; there is no native R runtime for Hub models.

<details>
<summary><b>How the snippets are checked</b></summary>

The code patterns were checked against huggingface_hub 2.6.0, transformers 5.27.0, sentence-transformers 6.3.0, diffusers 0.43.0 and llama-cpp-python 0.3.38.

- **R parsing:** every generated R snippet must parse.
- **Python check:** every Python snippet is executed with stubbed libraries. Hosted calls must bind to the real `InferenceClient` signatures, and pipeline tasks must exist in transformers.
- **R mocked responses:** the R chat and embeddings snippets are run against mocked API responses.

**Limits:** snippets are generic per task and library. Some models need model-specific settings (language codes, prompts, chat formats); each snippet links to the model card. DeepSeek-V3.2, for example, ships no standard chat template, so its local code may need the authors' own runner. The hosted route avoids this.

</details>

## 🗂️ Project layout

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
docs/img/             README screenshots (offline demo)
deploy/hf-space/      Hugging Face Space (Docker) wrapper: builds this repo at a pinned commit
deploy/write-manifest.R  regenerates manifest.json (Posit Connect Cloud) from git-tracked files
manifest.json         R and package versions for Posit Connect Cloud
tests/testthat/       unit and integration tests
tests/python/         semantic checker for generated Python snippets
tests/live/           optional smoke test against the live Hub
```

## 🛠️ Configuration

Set these as **environment variables**. [`.Renviron.example`](.Renviron.example) is a template with empty values.

| Variable | Purpose | Default |
|---|---|---|
| `HF_TOKEN` | Raises the Hub quota (anonymous: 500 API requests / 5 min per IP; free account: 1,000). Gives access to gated repos you have accepted. Used for *Evaluate on your data* only in `server` mode. | none |
| `GITHUB_PAT` | GitHub stars: 60 → 5,000 requests/hour (`GITHUB_TOKEN` is also read) | none |
| `HFMF_WORKERS` | Background R processes for searches (`0` = synchronous) | `2` |
| `HFMF_CACHE_DIR`, `HFMF_CACHE_HOURS` | Shared cache, used by all users and workers | tempdir, `6` h |
| `HFMF_EVAL_MODE` | Who pays for *Evaluate on your data*: `off`, `byo` or `server` ([details](#who-pays-evaluation-access-modes)) | `off` |
| `HFMF_EVAL_MAX_RUNS_PER_SESSION`, `HFMF_EVAL_MAX_RUNS_PER_HOUR` | Limits for `server` mode | `3`, `20` |
| `HFMF_OPERATOR`, `HFMF_CONTACT` | Who runs this deployment and how to reach them, shown in the in-app **Privacy & terms** notice | none |
| `HFMF_DEMO` | `1` = offline demo (evaluation and weight checks are disabled: they need live access) | `0` |
| `HFMF_VISITOR_TOKEN` | `1` = visitors can connect their own Hugging Face token ([details](#visitor-tokens-live-data-for-everyone)) | `0` |
| `HFMF_FAKE_EVAL`, `HFMF_FAKE_WEIGHTS`, `HFMF_FAKE_TOKEN` | Developer test mode with synthetic outputs or an unchecked token, clearly bannered; never for real use | `0` |

The app works **without any token**. Tokens only raise rate limits and enable the features that need authentication.

**Request budget:**
- A first search of a task costs about 3 + 2N + (repos) + (benchmarks) requests: around 70–110 with N = 30.
- Repeated searches within the cache lifetime are served from disk.
- On a shared server, every client's search counts against **the server's** IP quota, so set `HF_TOKEN` in production, or let visitors use their own tokens.

#### Visitor tokens: live data for everyone

With `HFMF_VISITOR_TOKEN=1`, the sidebar shows **Your Hugging Face token (optional)**. A visitor who connects a token gets:
- **Live Hub data for any task**, even when the server runs the offline demo (`HFMF_DEMO=1`) for everyone else. Their requests count against their own Hugging Face quota.
- **Evaluate on your data** without pasting the token again, billed to their account, when `HFMF_EVAL_MODE=byo`.
- **Weight verification** and gated repos that their account has access to.

How the token is handled:
- **Checked once:** it is checked with Hugging Face (`/api/whoami-v2`) before use. Hugging Face treats public requests that carry an invalid token as anonymous, so without this check a mistyped token would silently give anonymous results. Each browser session gets at most 5 checks.
- **Memory only:** the token is held only in the session's memory and in the background process that runs its job. It is cleared from the input box once submitted, and it is never written to disk, the shared cache, logs or results. It is attached only to requests to Hugging Face, never to GitHub.
- **No sharing:** responses fetched with a visitor's token skip the shared cache, so nothing that the token can see reaches other visitors. Private repositories are excluded from rankings.
- **Forgotten on exit:** **Disconnect**, or closing the page, discards it. Visitors can revoke the token at any time at [huggingface.co/settings/tokens](https://huggingface.co/settings/tokens).
- **Advice to visitors:** use a fine-grained token, and add *Make calls to Inference Providers* only if you want to run evaluations.

A public deployment with a live option for everyone:

```
HFMF_DEMO=1            # visitors without a token see the offline demo
HFMF_VISITOR_TOKEN=1   # visitors with a token get live data
HFMF_EVAL_MODE=byo     # evaluations are billed to the visitor's own token
```

## 🔐 Security & secrets

This repository contains **no credentials**. Tokens are read only at run time with `Sys.getenv()`. The app attaches `HF_TOKEN` only to requests to `huggingface.co`, and `GITHUB_PAT` only to requests to `api.github.com`.

- **Where to put tokens:**
  - in your **user-level** `~/.Renviron` (`usethis::edit_r_environ()`);
  - or in your host's secret store (Posit Connect Vars, Hugging Face Space Secrets, `docker run --env-file`).

  Never put them in this folder.
- **Ignored files:** `.Renviron`, `.env` and `*.env` are listed in [`.gitignore`](.gitignore) and [`.dockerignore`](.dockerignore), so they are never committed or copied into a Docker image.
- **Evaluation billing:** *Evaluate on your data* is off by default (`HFMF_EVAL_MODE=off`). For a public deployment that offers it, use `byo` so each visitor pays with their own token. Their token is used only for that run, and is never written to the shared cache, logs or results.
- **Visitor tokens:** with `HFMF_VISITOR_TOKEN=1`, visitors trust the server operator with their token for the length of their session. Before turning this on, read [how the app handles them](#visitor-tokens-live-data-for-everyone). Serve the app over HTTPS only (Posit Connect Cloud and Hugging Face Spaces do).
- **Privacy notice:** a **Privacy & terms** link in the sidebar explains what is sent where, and adapts to the evaluation mode. The app sets no cookies, has no analytics, and serves its own fonts (no Google Fonts), so the app itself makes visitors' browsers contact no third party. The hosting platform may add its own assets: on Posit Connect Cloud, the browser loads a Posit logo from Posit's CDN. Uploaded CSVs are deleted when the visitor's session ends. The notice is a starting point, not legal advice: set `HFMF_OPERATOR` and `HFMF_CONTACT`, and have it reviewed for your jurisdiction before offering the app to clients.
- **Least privilege:**
  - Use a **fine-grained** Hugging Face token. Add the *Make calls to Inference Providers* permission only if you use evaluation or hosted snippets.
  - Use a GitHub fine-grained token with **public repositories only and no permissions**.
- **If a token leaks:** revoke it immediately at [huggingface.co/settings/tokens](https://huggingface.co/settings/tokens) or [github.com/settings/tokens](https://github.com/settings/tokens).

## 🚢 Deployment

| Target | How |
|---|---|
| **Posit Connect Cloud** | [Live demo](https://01a25a2d-886e-5e26-f4a8-48a74ba41e0c.share.connect.posit.cloud/). Publish straight from this GitHub repository: **Publish → Shiny →** this repo, branch `main`, primary file `app.R`. The committed `manifest.json` pins R and every package version. Under the content's **Variables**, set `HFMF_DEMO=1`, `HFMF_VISITOR_TOKEN=1` and `HFMF_EVAL_MODE=byo`: visitors see the offline demo, and get live data and evaluation by connecting their own token. Leave out `HFMF_DEMO` for anonymous live searches, which share the server's quota. After changing dependencies, run `Rscript deploy/write-manifest.R` and commit the new `manifest.json`. |
| **Posit Connect** | Set `HFMF_EVAL_MODE=server` only if access is restricted to logged-in users. `rsconnect::deployApp("hf-model-finder", envVars = c("HF_TOKEN", "GITHUB_PAT", "HFMF_EVAL_MODE"))` copies the values from your current R session to the server's encrypted Vars; they are not stored in the bundle. Scale with more instances or workers; the disk cache is per instance. |
| **Docker / HF Spaces** | `docker build -t hf-model-finder .` then `docker run --env-file /path/outside/repo/hfmf.env -p 7860:7860 hf-model-finder`. Pass the token at run time only. On a Space (Docker SDK), add `HF_TOKEN` as a **Secret** in its settings, and set `HFMF_EVAL_MODE=byo` if the public Space should offer evaluation. Mount `/data` for a persistent cache. |
| **ShinyProxy / own server** | Use the same Docker image. |
| **shinyapps.io** | Not recommended: it offers no environment-variable management (rsconnect's `envVars` is Connect-only). The only route is shipping a `.Renviron` inside the bundle, which puts the token on their servers as a file. If you do it, use a dedicated token with the smallest permissions and a spending limit. |

> [!NOTE]
> CI builds the Docker image on every push, runs the test suite inside the build, and starts the container in demo mode to check that it serves the app with background searches enabled.

## ✅ What was verified, and known limits

**Verified**
- API endpoints and field names against the official `huggingface_hub` 2.6.0 source (`list_models`, `ModelInfo`, `EvalResultEntry`, `get_dataset_leaderboard`).
- The task list against `@huggingface/tasks` 0.22.41, and licence identifiers against the Hub licence documentation.
- Tag formats (`base_model:<relation>:<id>`, `license:<id>`, language codes) against live Hub data.
- The httr2 transport (parallel batches, retries, error mapping, caching), exercised against a reachable API.
- The full app, run in Chrome in demo mode.
- **Live Hub (9 Dec 2026):** with `tests/live/smoke_live.R` and the app itself in headless Chromium, using httr2 1.3.0 and no token.
  - Search and verdict for *text-generation*: 254 candidates, 30 analysed, 90 requests in about 7 s.
  - Lineage of `Qwen/Qwen3-8B`: 13 links.
  - Weight verification: `unsloth/Qwen3-8B` identified as an identical copy; fine-tunes and merges as related.
- **Posit Connect Cloud (9 Dec 2026):** the [published demo](https://01a25a2d-886e-5e26-f4a8-48a74ba41e0c.share.connect.posit.cloud/) checked in headless Chromium. It opens a WebSocket, finishes a search in about 4 s, and renders every tab without errors. The evaluation tab shows that evaluation is off, the self-hosted font loads, and no cookies are set.
- **Evaluation access modes:** `off`, `byo` and `server`, checked in the browser with the developer fake transport.
- **Visitor tokens (9 Dec 2026), in headless Chromium:**
  - A malformed token is refused locally, and an unknown well-formed token is rejected by Hugging Face's whoami-v2 (401), so the session stays in demo mode.
  - With `HFMF_FAKE_TOKEN=1`, used because no real token was available in the test environment, a connected session switched from the demo to live data. A *text-classification* search ran against the live Hub, 74 requests in about 7 s.
  - In that session, the token was absent from the page and the server log. The shared cache stayed empty, while an anonymous search wrote 37 entries to it. The evaluation tab reused the connected token, and **Disconnect** restored the demo.

**Not yet verified**
- **Visitor tokens with a real token:** whoami's success path is unit-tested with recorded field names (`name`, `auth.accessToken.role`, as `huggingface_hub` 2.6.0 reads them) but not yet run with a real token.
- **GitHub stars, live:** the test sandbox could not reach the GitHub API for third-party repositories. The app treated the signal as missing, as designed.
- **Billed evaluation calls:** not run live, to avoid charges. The request path is covered by tests with mocked responses, and `smoke_live.R --eval-model <id>` runs 6 tiny billed requests if you want to check it.
- **Docker on a real host:** the image is built and smoke-tested in CI only (demo mode); it has not yet run against the live Hub or on Hugging Face Spaces.

**Known limits**
- **What signals measure:** adoption and published evidence, not fitness for *your* data. For a decision that matters, shortlist the top 2–3 models and evaluate them on a sample of your own task.
- **Uneven benchmark coverage:** rich for LLMs, sparse for many vision, audio and tabular tasks. There the score rests mostly on popularity and documentation, which the coverage and confidence levels show.
- **Licences:** the classification is an indicative reading of the licence identifier, not legal advice. Custom licences (`other`) are excluded unless "Custom / unknown" is ticked.
- **External leaderboards:** sources outside the Hub's Community Evals system (e.g. LMArena) are not included. `pipeline.R` is structured so that an adapter can add a source as a further signal.

<details>
<summary><b>Tested environment</b></summary>

- **CI:** the test suite runs on every push on the current and previous R releases (R 4.6.2 and 4.5.3 in December 2026, with shiny 1.15.0, httr2 1.3.0 and promises 1.5.0), and the Docker image is built and started in demo mode.
- **R and packages:** tested with R 4.4.3, shiny 1.14.0, bslib 0.12.0, httr2 1.3.0, DT 0.34.0, future 1.83.0, promises 1.5.0 and cachem 1.1.0 (full test suite, live smoke test). Earlier also with R 4.3.3, shiny 1.8.0, bslib 0.6.1, httr2 1.0.0, DT 0.31, future 1.33.1, promises 1.2.1 and cachem 1.0.8.
- **Layout:** also checked in a headless browser with shiny 1.10.0 + bslib 0.8.0.
- **promises:** the app now requires promises >= 1.3.3 for background searches, and falls back to synchronous mode with older versions.

</details>

## 📄 License

[MIT](LICENSE) © Daniel Gallardo Gómez

The bundled Schibsted Grotesk font files (`www/fonts/`) are under the [SIL Open Font License 1.1](www/fonts/OFL.txt).

Model licences are the responsibility of each model's authors. This app's licence classification is not legal advice.

<div align="center">
<sub>Built with R, Shiny and the Hugging Face Hub API.</sub>
</div>
