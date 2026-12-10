<div align="center">

# 🔎 HF Model Finder

**Find, rank and justify the best public Hugging Face model for your task, with reasoning you can audit.**

**[▶ Try the live demo](https://01a25a2d-886e-5e26-f4a8-48a74ba41e0c.share.connect.posit.cloud/)** (no sign-in needed; add your Hugging Face token for live data)

[![Live demo](https://img.shields.io/badge/live%20demo-Posit%20Connect%20Cloud-447099?logo=posit&logoColor=white)](https://01a25a2d-886e-5e26-f4a8-48a74ba41e0c.share.connect.posit.cloud/)
[![Hugging Face Hub](https://img.shields.io/badge/data-Hugging%20Face%20Hub-FFD21E?logo=huggingface&logoColor=black)](https://huggingface.co/models)
[![Shiny](https://img.shields.io/badge/built%20with-Shiny-1f65cc?logo=rstudioide&logoColor=white)](https://shiny.posit.co/)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](LICENSE)

[How to use](#-how-to-use) •
[Features](#-features-in-depth) •
[How the ranking works](#-how-the-ranking-works) •
[Your token and your data](#-your-token-and-your-data) •
[Good to know](#-good-to-know) •
[Run it yourself](#-run-it-yourself)

</div>

---

The Hugging Face Hub lists hundreds of models for most tasks. HF Model Finder picks the one to start with, and shows its reasoning:

- it keeps only models whose licences allow **commercial use** and that are suitable for **English**;
- it ranks them on **seven evidence signals**;
- it explains its **recommendation**, with fixed rules you can audit (no LLM in the loop).

It is built for anyone who has to justify a model choice to a client, a reviewer or a compliance team.

<p align="center">
  <img src="docs/img/recommendation.png" width="900"
       alt="HF Model Finder: the sidebar with the task, an optional Hugging Face token box for live data, and the constraints, next to the recommendation card for deepseek-ai/DeepSeek-V3.2 with its composite score, drivers, comparison with the runner-up, robustness check and caveats">
  <br><sub>The recommendation card explains its own reasoning. Paste your Hugging Face token in the sidebar to switch from the demo snapshot to live data for any task.</sub>
</p>

| | What you get |
|---|---|
| 🏆 **Evidence-based ranking** | 7 signals: downloads, likes, trending momentum, Hub benchmark leaderboards, GitHub stars, maintenance recency and documentation quality. You can adjust the weights. |
| ⚖️ **Licence & language filters** | Licences are classified from official Hub identifiers, and non-commercial licences are always excluded. English and multilingual checks. Quantized, adapter and merge copies are removed, so one model isn't counted several times. |
| 🧾 **Explained verdict** | The margin over the runner-up, the top 3 drivers, a head-to-head comparison, a robustness check under 4 alternative weightings, caveats, and a High / Moderate / Low confidence level. |
| 🧪 **Evaluate on your data** | Upload 10–200 labelled examples and score up to 4 shortlisted models through Hugging Face Inference Providers. |
| 🌳 **Lineage network** | Maps a model's family (fine-tunes, adapters, merges, quantized copies), checks declared links against metadata, and can verify them against the weights. |
| 💻 **Ready-to-run code** | Python or R code for the chosen model, hosted (Inference Providers) or local, with copy and download buttons. |
| 🔑 **Your own token, your own quota** | Connect your Hugging Face token for live data on any task, gated models your account can access, and evaluations billed to your own account. |

## 🧭 How to use

### 1. Open the app

Open the **[live demo](https://01a25a2d-886e-5e26-f4a8-48a74ba41e0c.share.connect.posit.cloud/)**. Without a token, it runs on a real snapshot of Hub data for **Text Generation** (21 models, captured on 8 Dec 2026). A yellow banner tells you when you are looking at the snapshot.

### 2. Optional: connect your Hugging Face token for live data

1. Create a token at [huggingface.co/settings/tokens](https://huggingface.co/settings/tokens).
   - **Searches only:** a **Read** token is enough.
   - **Evaluate on your data:** use a **fine-grained** token with the *Make calls to Inference Providers* permission. Those calls are billed to your Hugging Face account.
2. Paste it in **Your Hugging Face token (optional)** in the sidebar, and click **Use live data with my token**.
3. The app checks the token with Hugging Face and shows **Connected to Hugging Face as *your-username***. From then on:
   - every search uses **live Hub data**, for **any task**;
   - requests count against **your own** Hugging Face quota;
   - gated models that your account has access to can be analysed;
   - *Evaluate on your data* uses this token without asking again.
4. Click **Disconnect and forget my token** when you are done, or just close the page. [How your token is handled](#-your-token-and-your-data).

> [!TIP]
> Searches made with your token are not cached on the server, so each one takes 10 to 40 seconds.

### 3. Search

1. Pick a **Task**, such as Text Generation, Text Classification or Automatic Speech Recognition. Optionally, add a **keyword** that must appear in the model name (for example `bio`, `finance` or `code`).
2. Optionally, open **Constraints**:
   - **Licences:** permissive and copyleft are accepted by default; conditional licences (for example Llama or Gemma) and custom licences are opt-in.
   - **English requirement:** how strictly models must declare English.
   - **Max parameters**, **minimum downloads**, **excluded derivative repos** (quantized, adapters, merges, fine-tunes) and **gated repos**.
3. Optionally, open **Signal weights** to change how much each signal counts, and choose how to treat missing evidence. Moving a weight re-scores the results instantly, without a new search.
4. Click **Find the best model**.

### 4. Read the result

The **recommendation card** names the model to start with, and explains:

| Section | What it tells you |
|---|---|
| **Confidence** | High, Moderate or Low, set by explicit rules: margin, evidence coverage, benchmark evidence and robustness. |
| **Why this model** | The three signals that drive the score. |
| **Versus the runner-up** | Where the pick is ahead or behind the second model. |
| **Robustness to the weights** | Whether the pick stays first under 4 alternative weightings. |
| **Evidence coverage** | How much of the score is backed by real data, and what is missing. |
| **If hardware is limited** | The best option at 10B parameters or fewer (one GPU). |
| **Check before adopting** | Caveats such as a non-permissive licence, an undeclared language, a gated repository, no benchmark evidence, or a model too large for one GPU. |

The tabs below the card give the detail:
- **Ranking:** every analysed model. Click a row for its full scoring, or download the table as CSV.
- **Score breakdown:** each model's score split into its signals.
- **Excluded:** every model that was left out, with the rule it failed.
- **Method & sources:** every threshold and data source behind the result.

### 5. Go deeper

Under the card, **Go deeper** offers:
- **Map lineage and verify weights:** see where the model comes from, and whether its relatives really are what they claim to be.
- **Evaluate on your data:** test the shortlist on your own examples before you commit.
- **Use this model in your pipeline:** get ready-to-run code.

## 🧩 Features in depth

### 🧪 Evaluate on your data

Popularity and benchmarks can't tell you how well a model fits *your* task; this can. The **Evaluate on your data** tab runs shortlisted models on your own labelled examples and scores them.

1. Download the template for the current task, fill it in (10–200 rows) and upload it as a CSV.
2. Pick up to 4 analysed models. Only models that a provider actually serves for this task are offered; the others are listed with the reason.
3. Tick the confirmation box and click **Run evaluation**. The app shows how many API calls the run makes before you start. Chat models run at temperature 0.

| Task | CSV columns | Metrics |
|---|---|---|
| Text generation, image-text-to-text (text prompts) | `input`, `expected` | Exact match, token F1, ROUGE-L |
| Text / zero-shot classification | `input`, `expected` | Accuracy, macro-F1, label overlap |
| Summarization, translation | `input`, `expected` | Exact match, token F1, ROUGE-L |
| Feature extraction, sentence similarity | `text_a`, `text_b`, `score` | Spearman, Pearson (cosine vs your score) |

- **Results:** they appear in the tab, and in an **"On your own data"** section of the recommendation, which says whether your data agrees with it. Per-example outputs can be downloaded as CSV.
- **Who pays:** the calls go to Hugging Face Inference Providers and are billed to the token used. On the live demo, that is your own connected token.
- **Your examples:** they are sent to Inference Providers, which pass them to third-party model providers. Don't upload personal or confidential data unless you are allowed to share it with them. The uploaded file is deleted when you close the page.
- **Label names:** if a classifier returns label names that differ from yours (for example `LABEL_1`), the app warns that accuracy isn't meaningful until the labels are mapped.

### 🌳 Lineage network

The **Lineage** tab maps a model's family. It starts from the recommended model, and you can type any `owner/name`.

- **Level 1, declared lineage:** base models upwards, plus the most downloaded fine-tunes, adapters, merges and quantized copies.
- **Level 2, metadata checks:** architecture fingerprints from `config.json` (including the language backbone of multimodal models), the base named in `adapter_config.json`, file formats and parameter counts. Each link is marked *consistent*, *consistent with notes*, *inconsistent* or *not checkable*. Click a node for details, or to re-centre the map on it.
- **Level 3, weight verification** (live data only): compares fine-tunes and merges with their parent by reading a few rows of 6 weight matrices per model. Each link becomes *identical copy*, *related*, *inconclusive* or *not related*. A typical 8B family check downloads tens of MB, not tens of GB.
- **In the recommendation:** once you map the recommended model, its lineage appears in the recommendation card, and an inconsistent or contradicted parent link becomes a caveat.

> [!NOTE]
> **Example:** for `Qwen/Qwen3-8B` (real Hub data, 8 Dec 2026, included in the demo), the app finds 18 links, 5 of them inconsistent:
> - a GGUF-only "fine-tune";
> - an "8B fine-tune" with 308K parameters;
> - three "adapters" without an adapter config.
>
> It also recognises Molmo2-8B as a multimodal model built on the same backbone, and `mergekit-105` as having a changed vocabulary.

<p align="center">
  <img src="docs/img/lineage.png" width="800"
       alt="Lineage map of Qwen/Qwen3-8B: base model, fine-tunes, adapters, merges and quantized copies, with inconsistent links highlighted in orange">
  <br><sub>Lineage of Qwen/Qwen3-8B (demo data): orange links have metadata that contradicts the declared relation.</sub>
</p>

**Limits:** weight verification checks declared links only; it doesn't search for undeclared relatives. Weight distance shows relatedness, not quality. Some multimodal wrappers can't be compared automatically, because their tensor names differ.

### 💻 Code for the chosen model

Under the recommendation, **Use this model in your pipeline** generates ready-to-run code. You choose:

- **Model:** the recommended one, the runner-up, or the best option at 10B parameters or fewer.
- **Language:** Python or R.
- **Where it runs:** the Hugging Face API (hosted) or your own machine (local).

**Copy code** copies the snippet; **Download** saves it as a `.py` or `.R` file.

<p align="center">
  <img src="docs/img/snippet.png" width="760"
       alt="Code snippet panel: model, language and run-on selectors, with generated Python code calling the model through Hugging Face Inference Providers">
</p>

- **Hosted** code uses Hugging Face Inference Providers.
  - It is offered only when at least one provider serves the model for this task; otherwise the app explains why and shows local code.
  - To run it, you need a fine-grained Hugging Face token with the *Make calls to Inference Providers* permission. Usage is billed to your Hugging Face account.
- **Local** code is chosen from the model's library and task:

  | Library / case | Code |
  |---|---|
  | transformers, task with a pipeline | `pipeline(task, model=...)` |
  | transformers, seq2seq summarization or translation | `AutoModelForSeq2SeqLM` + `generate` |
  | transformers, other tasks | the model's own auto-class |
  | sentence-transformers | `SentenceTransformer.encode` / `similarity`, or `CrossEncoder.predict` for rerankers |
  | diffusers | `DiffusionPipeline` |
  | GGUF | `llama_cpp.Llama.from_pretrained` with an exact file from the repo (Q4_K_M preferred) |
  | anything else | `snapshot_download`, plus a pointer to the model card |

  In R, local code runs the same Python libraries through `reticulate`.
- **Limits:** snippets are generic per task and library. Some models need model-specific settings (language codes, prompts, chat formats); each snippet links to the model card. DeepSeek-V3.2, for example, ships no standard chat template, so its local code may need the authors' own runner. The hosted route avoids this.

## 📊 How the ranking works

```mermaid
flowchart LR
    A["🎯 Task"] --> B["📥 Candidate pool<br/>top 100 by downloads,<br/>likes and trending"]
    B --> C["🚦 Constraints<br/>licence · language ·<br/>duplicates · size · gated"]
    C --> D["🔬 Analyse the top 30<br/>evals · model card ·<br/>leaderboards · GitHub"]
    D --> E["📊 7 signals, 0–1"]
    E --> F["🧮 Weighted score<br/>+ evidence coverage"]
    F --> G["🧾 Rules-based verdict<br/>+ robustness check"]
```

<details open>
<summary><b>Step by step</b></summary>

1. **Candidate pool.** The 100 most downloaded, the 100 most liked and the 100 trending public models for the task, merged and de-duplicated.
2. **Constraints.**
   - **Licences** are classified from the Hub's official identifiers ([`data/licenses.csv`](data/licenses.csv)):

     | Class | Examples | Default |
     |---|---|---|
     | Permissive | Apache, MIT, BSD, CC-BY | ✅ accepted |
     | Copyleft | GPL, CC-BY-SA, MPL | ✅ accepted |
     | Conditional | Llama, Gemma, OpenRAIL | opt-in |
     | Custom / unknown | `other` | opt-in (needs legal review) |
     | Non-commercial | | ❌ always excluded |

   - **Language:** models declaring English or "multilingual" pass. By default, models that declare no language are kept but flagged; stricter modes are available. Models declaring only other languages are excluded. Vision, tabular and RL tasks are exempt.
   - **Duplicates:** quantized, adapter and merge copies are excluded by default.
   - **Optional limits:** maximum parameter count, no gated repositories, minimum downloads.
3. **Analysis of the top 30** (adjustable from 10 to 50). For each model the app fetches its published evaluation results, its model card, the Hub leaderboards of the benchmarks involved, and the GitHub stars of the model's own repository.
4. **Signals (0–1).**
   - **Downloads (30 days), likes, trending score and GitHub stars:** percentile rank among the analysed models.
   - **Benchmarks:** the mean percentile *position on the Hub's own leaderboards*. Each benchmark sets whether higher or lower is better, so the app never has to guess.
   - **Maintenance recency:** halves every 365 days without a commit.
   - **Documentation:** the share of 7 checks passed.
5. **Score.** A weighted sum. Missing evidence scores 0.25 by default (conservative); "neutral" (0.5) and "ignore" (re-normalise) are also available. The app always shows **coverage**: the share of the weight that is backed by real data.
6. **Verdict (fixed rules, no LLM).**
   - **Eligibility:** coverage of at least 60%, and no download anomaly (more than 1M downloads with fewer than 10 likes per million, typical of automated pulls).
   - **Margin:** under 0.02 over the runner-up counts as a tie.
   - **Robustness:** the ranking is recomputed under 4 alternative weightings.
   - **Confidence:** High / Moderate / Low, from the margin, coverage, benchmark evidence and robustness.

</details>

Every threshold is listed on the app's **Method & sources** tab.

<p align="center">
  <img src="docs/img/score-breakdown.png" width="800"
       alt="Score breakdown: one stacked bar per model, each segment a signal's weighted contribution, hatched segments for missing evidence">
  <br><sub>Score breakdown: each bar segment is one signal's weighted contribution; hatched segments are missing evidence.</sub>
</p>

| Default weights | |
|---|---|
| Benchmark leaderboards | 25% |
| Downloads (30 days) | 20% |
| Community likes | 15% |
| Documentation quality | 15% |
| Trending momentum | 10% |
| Maintenance recency | 10% |
| GitHub stars | 5% |

## 🔒 Your token and your data

The full notice is under **Privacy & terms** in the app's sidebar. In short:

- **Your Hugging Face token:**
  - It is checked once with Hugging Face, then kept only in your session's memory. It is cleared from the input box, and never written to disk, cached or logged.
  - It is sent only to Hugging Face, with the requests made for you, never to GitHub or anyone else.
  - Results fetched with it are not shared with other visitors, and private repositories are left out of the rankings.
  - **Disconnect**, or closing the page, makes the app forget it. You can also revoke it at any time at [huggingface.co/settings/tokens](https://huggingface.co/settings/tokens).
  - A token you only use here, with the fewest permissions you need, is the safest choice.
- **Uploaded examples** are deleted when you close the page.
- **No tracking:** the app sets no cookies, uses no analytics, and serves its own fonts. The hosting platform may set technical cookies, keep standard access logs and load its own assets (on Posit Connect Cloud, a Posit logo).

## 🚧 Good to know

- **What the signals measure:** adoption and published evidence, not fitness for *your* data. For a decision that matters, shortlist the top 2–3 models and [evaluate them on a sample of your own task](#-evaluate-on-your-data).
- **Uneven benchmark coverage:** rich for LLMs, sparse for many vision, audio and tabular tasks. There, the score rests mostly on popularity and documentation; the coverage and confidence levels show this.
- **Licences:** the classification is an indicative reading of each licence identifier, **not legal advice**. Read the licence itself before commercial use.
- **Point in time:** rankings use public data as of your search, and the demo snapshot is from 8 Dec 2026.
- **External leaderboards:** sources outside the Hub's own leaderboards (for example LMArena) are not included.
- **Missing signals:** GitHub stars count only when the model card links a GitHub repository that shares an owner or name with the model. When a signal is missing, the coverage figure says so, and the score treats it as you chose under **Missing evidence**.

## 💻 Run it yourself

You need R 4.1 or later.

```r
install.packages(c("shiny", "bslib", "httr2", "curl", "jsonlite", "cachem", "rlang",
                   "htmltools", "DT", "future", "promises"))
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

The app works without any token. To raise rate limits or turn on evaluation, set your own token as described in the guides below:

- **[Deployment and configuration](docs/DEPLOYMENT.md):** settings, tokens and who pays for evaluations, security, and hosting on Posit Connect Cloud, Posit Connect, Docker or Hugging Face Spaces.
- **[Development](docs/DEVELOPMENT.md):** tests, project layout, and what has been verified so far.

## 🦙 Model Finder for Ollama

[`ollama/`](ollama/README.md) holds a separate app with the same interface for the models of Ollama's public library, to run on your own machine or on Ollama Cloud. It has its own tests, demo snapshot and Docker image, and is not part of this app's deployments.

## 📄 License

[MIT](LICENSE) © Daniel Gallardo Gómez

The bundled Schibsted Grotesk font files (`www/fonts/`) are under the [SIL Open Font License 1.1](www/fonts/OFL.txt).

Model licences are the responsibility of each model's authors. This app's licence classification is not legal advice.

<div align="center">
<sub>Built with R, Shiny and the Hugging Face Hub API.</sub>
</div>
