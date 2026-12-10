# Demo data provenance

`fixtures.json.gz` powers the offline demo (`OMF_DEMO=1`) and the integration
tests. `build_fixtures.R` generated it on **10 Dec 2026** (the exact time is in
the file's `captured_at` field) by running real searches against the live sites
and recording every response.

| Content | Source | Count | Notes |
|---|---|---|---|
| Library listing | `https://ollama.com/library` | 1 page, 278 models | Real values: capabilities, size labels, all-time pulls, tag counts, last update |
| Tag lists | `https://ollama.com/library/{model}/tags` | 173 models | Real values. Only the models the searches below analyse |
| Cloud usage tiers | `https://ollama.com/search?c=cloud` (2 pages) | 25 cloud models | Real values |
| Cloud API model names | `https://ollama.com/api/tags` | 1 response | Real values |
| Licence references | `https://registry.ollama.ai/v2/library/{model}/manifests/{tag}` | 276 manifests | Real values, unchanged |
| Licence texts | `https://registry.ollama.ai/v2/library/{model}/blobs/{digest}` | 158 files | Cut to the first 4,000 characters, the most the app reads |

To keep the file small, HTML pages are stored without scripts, styles, icons,
navigation, copy buttons or the mobile-only copy of each tag row. Model file
pages are stored as only the rows the app reads (GGUF metadata without the
tokenizer, and each tensor's name and shape), in the page's own row layout.
Before storing a page, the build checks that the app's parsers return exactly
the same result for the original and the reduced page.

## Searches the demo covers

Every task, for both "My machine" and "Ollama Cloud", analysing up to 60 models
with no minimum pull count. Also:

- machines with 4 GB VRAM + 8 GB RAM, 8 + 16, 16 + 32 and 24 + 64 for chat,
  tool calling, reasoning and vision (automatic context);
- mixture-of-experts only, on 8 GB VRAM + 32 GB RAM, for chat, tool calling and reasoning;
- 2 GB of VRAM for embeddings;
- minimum context windows of 32K and 128K for chat.

Any combination of the sidebar settings works offline, but a search the list
above does not cover may need a tag list or licence file that is not in the
snapshot. The app then shows it like any failed request: the model's tags are
"unreadable", or its licence is "not retrieved" (needs review). The Method tab
lists the requests that failed.

Own-data evaluation is not available in the demo: it calls real models.

## Rebuilding

From the `ollama/` folder, with network access to ollama.com and registry.ollama.ai:

```bash
Rscript demo/build_fixtures.R
```

It prints each search's pick, so you can compare two snapshots.
