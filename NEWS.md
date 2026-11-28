# parallm 0.1.0

Initial release.

* Provider registry covering Chinese and international LLM APIs, plus custom
  OpenAI-compatible providers. API keys are passed explicitly through
  `api_key`; environment variables and options are consulted only when no key
  is supplied. There is no hard-coded default provider: pass `provider`
  (or set `options(parallm.provider)`).
* `llm_chat()` single-call interface returning text, reasoning, JSON, token
  usage and latency.
* `llm_batch()` concurrent batch interface with map and pack modes, explicit
  retries with backoff and `Retry-After` support, optional RPM limiting,
  progress bars, resumable JSONL journals and response caching.
* JSON structured output (JSON object and JSON schema where supported).
* `llm_embed()` batched embeddings returning a tibble with an `as.matrix()`
  method.
* Multimodal image input from local files (base64 data URI) or URLs.
* Normalized token accounting across providers via `llm_usage()`.
