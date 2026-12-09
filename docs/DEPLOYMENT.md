# Deployment and configuration

This guide is for people who **run their own copy** of HF Model Finder, on their own machine or on a server. If you only want to use the app, see the [README](../README.md).

- [Configuration](#configuration)
- [Who pays for evaluations](#who-pays-for-evaluations)
- [Visitor tokens](#visitor-tokens)
- [Security and secrets](#security-and-secrets)
- [Hosting options](#hosting-options)

## Configuration

Set these as **environment variables**. [`.Renviron.example`](../.Renviron.example) is a template with empty values.

| Variable | Purpose | Default |
|---|---|---|
| `HF_TOKEN` | Raises the Hub quota (anonymous: 500 API requests / 5 min per IP; free account: 1,000). Gives access to gated repos you have accepted. Used for *Evaluate on your data* only in `server` mode. | none |
| `GITHUB_PAT` | GitHub stars: 60 → 5,000 requests/hour (`GITHUB_TOKEN` is also read) | none |
| `HFMF_WORKERS` | Background R processes for searches (`0` = synchronous) | `2` |
| `HFMF_CACHE_DIR`, `HFMF_CACHE_HOURS` | Shared cache, used by all users and workers | tempdir, `6` h |
| `HFMF_EVAL_MODE` | Who pays for *Evaluate on your data*: `off`, `byo` or `server` ([details](#who-pays-for-evaluations)) | `off` |
| `HFMF_EVAL_MAX_RUNS_PER_SESSION`, `HFMF_EVAL_MAX_RUNS_PER_HOUR` | Limits for `server` mode | `3`, `20` |
| `HFMF_OPERATOR`, `HFMF_CONTACT` | Who runs this deployment and how to reach them, shown in the in-app **Privacy & terms** notice | none |
| `HFMF_DEMO` | `1` = offline demo (evaluation and weight checks are disabled: they need live access) | `0` |
| `HFMF_VISITOR_TOKEN` | `1` = visitors can connect their own Hugging Face token ([details](#visitor-tokens)) | `0` |
| `HFMF_FAKE_EVAL`, `HFMF_FAKE_WEIGHTS`, `HFMF_FAKE_TOKEN` | Developer test mode with synthetic outputs or an unchecked token, clearly bannered; never for real use | `0` |

The app works **without any token**. Tokens only raise rate limits and enable the features that need authentication.

**Request budget:**
- A first search of a task costs about 3 + 2N + (repos) + (benchmarks) requests: around 70–110 with N = 30.
- Repeated searches within the cache lifetime are served from disk.
- On a shared server, every visitor's search counts against **the server's** IP quota. Set `HF_TOKEN` in production, or let visitors use their own tokens.

## Who pays for evaluations

*Evaluate on your data* calls Hugging Face Inference Providers, which bill a Hugging Face account. `HFMF_EVAL_MODE` decides whose:

| Mode | Whose token | Who pays | Use it for |
|---|---|---|---|
| `off` **(default)** | none | nobody | Public deployments that don't offer evaluation: the tab explains that it is turned off |
| `byo` | each visitor's own token (connected in the sidebar with `HFMF_VISITOR_TOKEN=1`, or pasted for the run); never stored, cached or logged | the visitor | Public deployments that offer evaluation |
| `server` | the server's `HF_TOKEN` | the server's account | Only behind a login (for example Posit Connect access control). Limited to `HFMF_EVAL_MAX_RUNS_PER_SESSION` runs per session (default 3) and `HFMF_EVAL_MAX_RUNS_PER_HOUR` per server process (default 20) |

> [!IMPORTANT]
> Never run a public deployment in `server` mode: every visitor's run would be billed to your account. On your own machine, `server` mode with your own `HF_TOKEN` is the simplest choice.

The token needs the *Make calls to Inference Providers* permission (fine-grained tokens).

## Visitor tokens

With `HFMF_VISITOR_TOKEN=1`, the sidebar shows **Your Hugging Face token (optional)**. A visitor who connects a token gets:
- **Live Hub data for any task**, even when the server runs the offline demo (`HFMF_DEMO=1`) for everyone else. Their requests count against their own Hugging Face quota.
- **Evaluate on your data**, billed to their account, when `HFMF_EVAL_MODE=byo`, without pasting the token again.
- **Weight verification**, and the gated repos that their account has access to.

How the app handles the token:
- **Checked once:** before using it, the app checks it with Hugging Face (`/api/whoami-v2`). Hugging Face treats public requests that carry an invalid token as anonymous, so without this check a mistyped token would silently give anonymous results. Each browser session gets at most 5 checks.
- **Memory only:** the token is held only in the session's memory and in the background process that runs its job. It is cleared from the input box once submitted, and it is never written to disk, the shared cache, logs or results. It is attached only to requests to Hugging Face, never to GitHub.
- **No sharing:** responses fetched with a visitor's token skip the shared cache, so nothing that the token can see reaches other visitors. Private repositories are excluded from rankings.
- **Forgotten on exit:** **Disconnect**, or closing the page, discards it.

Visitors trust the server operator with their token for the length of their session. Serve the app over HTTPS only (Posit Connect Cloud and Hugging Face Spaces do).

The [live demo](https://01a25a2d-886e-5e26-f4a8-48a74ba41e0c.share.connect.posit.cloud/) uses this setup:

```
HFMF_DEMO=1            # visitors without a token see the offline demo
HFMF_VISITOR_TOKEN=1   # visitors with a token get live data
HFMF_EVAL_MODE=byo     # evaluations are billed to the visitor's own token
```

## Security and secrets

This repository contains **no credentials**. Tokens are read only at run time with `Sys.getenv()`. The app attaches `HF_TOKEN` only to requests to `huggingface.co`, and `GITHUB_PAT` only to requests to `api.github.com`.

- **Where to put tokens:**
  - in your **user-level** `~/.Renviron` (`usethis::edit_r_environ()`);
  - or in your host's secret store (Posit Connect Vars, Hugging Face Space Secrets, `docker run --env-file`).

  Never put them in the app folder.
- **Ignored files:** `.Renviron`, `.env` and `*.env` are listed in [`.gitignore`](../.gitignore) and [`.dockerignore`](../.dockerignore), so they are never committed or copied into a Docker image.
- **Evaluation billing:** see [Who pays for evaluations](#who-pays-for-evaluations).
- **Privacy notice:** a **Privacy & terms** link in the sidebar explains what is sent where, and adapts to the evaluation and token settings.
  - The app sets no cookies, has no analytics, and serves its own fonts (no Google Fonts), so it makes visitors' browsers contact no third party. The hosting platform may add its own assets: on Posit Connect Cloud, the browser loads a Posit logo from Posit's CDN.
  - Uploaded CSVs are deleted when the visitor's session ends.
  - The notice is a starting point, not legal advice: set `HFMF_OPERATOR` and `HFMF_CONTACT`, and have it reviewed for your jurisdiction before offering the app to clients.
- **Least privilege:**
  - Use a **fine-grained** Hugging Face token. Add the *Make calls to Inference Providers* permission only if you use evaluation or hosted snippets.
  - Use a GitHub fine-grained token with **public repositories only and no permissions**.
- **If a token leaks:** revoke it immediately at [huggingface.co/settings/tokens](https://huggingface.co/settings/tokens) or [github.com/settings/tokens](https://github.com/settings/tokens).

## Hosting options

| Target | How |
|---|---|
| **Posit Connect Cloud** | Publish straight from the GitHub repository: **Publish → Shiny →** the repo, branch `main`, primary file `app.R`. The committed `manifest.json` pins R and every package version. Under the content's **Variables**, set `HFMF_DEMO=1`, `HFMF_VISITOR_TOKEN=1` and `HFMF_EVAL_MODE=byo`: visitors see the offline demo, and get live data and evaluation by connecting their own token. Leave out `HFMF_DEMO` for anonymous live searches, which share the server's quota. After changing dependencies, run `Rscript deploy/write-manifest.R` and commit the new `manifest.json`. |
| **Posit Connect** | Set `HFMF_EVAL_MODE=server` only if access is restricted to logged-in users. `rsconnect::deployApp("hf-model-finder", envVars = c("HF_TOKEN", "GITHUB_PAT", "HFMF_EVAL_MODE"))` copies the values from your current R session to the server's encrypted Vars; they are not stored in the bundle. Scale with more instances or workers; the disk cache is per instance. |
| **Docker / Hugging Face Spaces** | `docker build -t hf-model-finder .` then `docker run --env-file /path/outside/repo/hfmf.env -p 7860:7860 hf-model-finder`. Pass the token at run time only. On a Space (Docker SDK; see [`deploy/hf-space/`](../deploy/hf-space/)), add `HF_TOKEN` as a **Secret** in its settings, and set `HFMF_EVAL_MODE=byo` if the public Space should offer evaluation. Mount `/data` for a persistent cache. |
| **ShinyProxy / own server** | Use the same Docker image. |
| **shinyapps.io** | Not recommended: it offers no environment-variable management (rsconnect's `envVars` is Connect-only). The only route is shipping a `.Renviron` inside the bundle, which puts the token on their servers as a file. If you do it, use a dedicated token with the smallest permissions and a spending limit. |

> [!NOTE]
> CI builds the Docker image on every push, runs the test suite inside the build, and starts the container in demo mode to check that it serves the app with background searches enabled.
