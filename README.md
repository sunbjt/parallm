# parallm

<!-- badges: start -->
[![R](https://img.shields.io/badge/R-%E2%89%A5%204.1-blue)](https://www.r-project.org/)
<!-- badges: end -->

`parallm` provides a unified, dependency-light R interface for calling large language model APIs concurrently, with first-class support for Chinese providers alongside major international and local OpenAI-compatible endpoints.

Built on `httr2` curl multi handles, `parallm` handles concurrent batch execution, exponential backoff retries (`Retry-After` aware), rate limiting, structured JSON output, multimodal image inputs, text embeddings, resumable JSONL journals, response caching, and normalized token usage accounting.

中文文档见 [README.zh-CN.md](README.zh-CN.md)。

## Features

- **21 built-in providers**: Chinese providers (`deepseek`, `qwen`, `zhipu`, `moonshot`, `ark`, `siliconflow`, `minimax`, `qianfan`, `hunyuan`, `stepfun`, `spark`), international providers (`openai`, `anthropic`, `gemini`, `openrouter`, `groq`, `mistral`, `xai`, `together`), and local/custom endpoints (`ollama`, `custom`), plus live model listing via `llm_models()`.
- **High-throughput batching**: Map mode (one request per row) and pack mode (multiple rows packed into one request and split back by key) with real `max_active` concurrency, `dry_run` preview, `bind = TRUE` input column preservation, and optional `rpm` throttling.
- **Fault tolerance**: Automatic retries for transient HTTP/network failures, per-wave append-only JSONL journals for resuming interrupted runs, and row-level error reporting (`on_error = "continue"` or `"stop"`).
- **Structured output**: Native `json_object` / `json_schema` support where available, automatic system-prompt fallback with local schema validation, optional `json_retries` self-repair, code-fence stripping, and `flatten_json` column expansion.
- **Embeddings & multimodal**: Batched `llm_embed()` returning a tibble with an `as.matrix()` method, and local file or URL image inputs via `llm_image()`.
- **Token usage accounting**: Normalized token counts (prompt, completion, total, and cached tokens) across providers via `llm_usage()`.

## Installation

Install from GitHub:

```r
# install.packages("remotes")
remotes::install_github("sunbjt/parallm")
```

Or install from a local source tarball / development checkout:

```r
install.packages("parallm_0.1.0.tar.gz", repos = NULL, type = "source")

# Development mode
pkgload::load_all("/path/to/parallm")
```

## Quick start

Configure a provider, model, and API key once with `llm_config()`, then pass `config` to `llm_chat()` or `llm_batch()`:

```r
library(parallm)

cfg <- llm_config(
  provider = "qwen",
  model    = "qwen3.7-flash",
  api_key  = Sys.getenv("DASHSCOPE_API_KEY")
)

# Single request
res <- llm_chat("Explain PageRank in one sentence.", config = cfg)
cat(res$text)
res$usage

# Multi-turn follow-up
msgs <- llm_append(list(llm_message("user", "Explain PageRank in one sentence.")),
                   res, prompt = "Give one concrete application.")
res2 <- llm_chat(messages = msgs, config = cfg)

# Concurrent batch over a data frame
df <- data.frame(
  id   = 1:6,
  name = c("PageRank", "Transformer", "LoRA", "RAG", "Gradient Descent", "Diffusion Model")
)
out <- llm_batch(
  df,
  prompt     = "Explain {name} in Chinese, one paragraph.",
  system     = "Be concise and accurate.",
  config     = cfg,
  max_active = 6,
  journal    = "out/journal.jsonl"
)

out[, c("id", "text", "total_tokens", "error")]
llm_write_jsonl(out, "out/concepts.jsonl")
```

### Switching providers

Changing providers requires only updating `provider`, `model`, and `api_key`; base URLs and request/response adapters are resolved from the registry:

```r
cfg_deepseek <- llm_config("deepseek",  model = "deepseek-chat",   api_key = Sys.getenv("DEEPSEEK_API_KEY"))
cfg_ark      <- llm_config("ark",       model = "ep-xxxxxxxx",     api_key = Sys.getenv("ARK_API_KEY"))
cfg_openai   <- llm_config("openai",    model = "gpt-4o-mini",     api_key = Sys.getenv("OPENAI_API_KEY"))
cfg_claude   <- llm_config("anthropic", model = "claude-opus-5-5", api_key = Sys.getenv("ANTHROPIC_API_KEY"))
```

Override `base_url` in `llm_config()` (or `options(parallm.base_url.<provider> = ...)`) for proxies, gateways, or custom deployments.

## Authentication

When `api_key` is supplied explicitly, environment variables and options are not consulted. When `api_key` is omitted (`NULL`), `parallm` checks:

1. `getOption("parallm.key.<provider>")`
2. The provider's built-in environment variable candidates (see `llm_providers()$key_env`)

| Method | Example |
|---|---|
| Explicit argument (recommended) | `llm_config(..., api_key = my_key)` |
| Session option | `options(parallm.key.ark = my_key)` |
| Environment variable fallback | `Sys.setenv(ARK_API_KEY = "...")` with `api_key = NULL` |
| Custom env variable name | `llm_provider_add(..., api_key_env = "MY_KEY_NAME")` |

API keys are redacted in print methods, error messages, and `llm_last_request()`. Verify connectivity and credentials with:

```r
llm_key("ark")$source
llm_test("ark", embed = TRUE)
```

## Batch workflows

### Map mode (one request per row)

The default `batch_size = 1` sends one request per row using a `glue` template (`prompt`) or a builder function:

```r
# Preview rendered prompts and request bodies without calling the API
llm_batch(df, prompt = "Summarize: {name}", config = cfg, dry_run = TRUE)

# Run concurrently and bind original input columns onto the result
res <- llm_batch(
  df,
  prompt     = "Summarize: {name}",
  config     = cfg,
  max_active = 10,
  rpm        = 120,
  bind       = TRUE
)
```

### Pack mode (multiple rows per request)

Set `batch_size > 1` to pack multiple rows into a single request and split the JSON array response back into rows matched by `pack_key`:

```r
res <- llm_batch(
  df,
  prompt     = "{id}. {name}",
  system     = "Explain each item in one sentence. Return a JSON array with fields id and text.",
  config     = cfg,
  batch_size = 3,
  pack_key   = "id"
)
```

Token usage for packed requests is attributed to the first row of each chunk; batch totals are stored in `attr(res, "usage_total")`. For a complete example with a custom `function(chunk)` prompt builder, see `inst/examples/translate-concepts.R`.

### Structured JSON output

Use `json = TRUE` for JSON object mode or `schema` for JSON Schema constraints (native `response_format` / `output_config` where supported, with automatic system-prompt fallback and local schema validation). Set `json_retries > 0` to automatically retry invalid JSON/schema outputs, and `flatten_json = TRUE` to expand scalar JSON fields into top-level columns:

```r
schema <- list(
  type = "object",
  properties = list(
    sentiment = list(type = "string", enum = c("pos", "neg", "neutral")),
    score     = list(type = "number")
  )
)

texts <- c("great product", "terrible experience", "it works")
out <- llm_batch(
  texts,
  system       = "Classify the sentiment of the input text.",
  provider     = "deepseek",
  model        = "deepseek-chat",
  api_key      = Sys.getenv("DEEPSEEK_API_KEY"),
  schema       = schema,
  json_retries = 1,
  flatten_json = TRUE
)

out$sentiment
out$score
```

## Embeddings and multimodal inputs

```r
# Text embeddings
emb <- llm_embed(
  c("gradient descent", "attention"),
  provider = "qwen",
  model    = "text-embedding-v4",
  api_key  = Sys.getenv("DASHSCOPE_API_KEY")
)
mat <- as.matrix(emb)

# Image input (local file or URL; local files are base64-encoded for Anthropic/OpenAI)
llm_chat(
  "What does this chart show?",
  provider = "qwen",
  model    = "qwen3-vl-plus",
  api_key  = Sys.getenv("DASHSCOPE_API_KEY"),
  images   = "chart.png"
)
```

## Supported providers

Inspect the full registry—including base URLs, default models, capability flags, and accepted environment variables—with `llm_providers()`:

```r
llm_providers()[, c("id", "region", "default_model", "base_url")]
llm_provider("claude")$adapter  # "anthropic" (aliases are resolved automatically)

# Query live available models from a provider's /models endpoint (with optional keyword filter)
llm_models("qwen", filter = "flash", api_key = Sys.getenv("DASHSCOPE_API_KEY"))
```

Common aliases include `dashscope` / `bailian` → `qwen`, `kimi` → `moonshot`, `doubao` / `volcengine` → `ark`, `glm` → `zhipu`, `claude` → `anthropic`, `local` / `vllm` → `ollama`.

Register custom or proxied OpenAI-/Anthropic-compatible endpoints with `llm_provider_add()`:

```r
llm_provider_add(
  "myproxy",
  base_url      = "https://proxy.example.com/v1",
  api_key_env   = "MY_PROXY_KEY",
  default_model = "gpt-4o-mini",
  persist       = TRUE
)
```

## Resumable journals, caching, and usage

```r
# Inspect or compact an append-only batch journal
llm_journal("out/journal.jsonl")
llm_journal_compact("out/journal.jsonl")

# Enable on-disk response caching for exact replays
llm_batch(df, prompt = "{name}", config = cfg, cache = TRUE)

# Summarize token usage
llm_usage(res)
llm_usage(out)
```

Request failures remain in the returned tibble with a non-`NA` `error` column (for example `HTTP 429: ...`, `max_tokens`, or `json_parse_failed: ...`) without discarding successful rows. Setting `on_error = "stop"` aborts immediately after the failing wave while preserving completed waves in the journal.

## Scope & notes

- **No implicit default provider**: Supply `provider` explicitly or set `options(parallm.provider = "...")`.
- **Non-streaming**: `parallm` targets synchronous and batch workflows; streaming and tool calling are not included in v0.1.0 (use `extra_body` / `extra_headers` to pass provider-specific fields).
- **Proxies**: Pass `proxy` to `llm_config()`, `llm_chat()`, `llm_batch()`, or `llm_embed()`, or set `options(parallm.proxy = ...)` / `HTTPS_PROXY`.

See `vignette("parallm")` for an end-to-end walkthrough.

## License

MIT © Danniel Liu
