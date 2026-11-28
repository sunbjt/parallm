# Provider registry ----------------------------------------------------------

provider_spec <- function(id, label, region, base_url, api_key_env = character(),
                          adapter = "openai", auth = "bearer",
                          chat_path = "/chat/completions",
                          embed_path = "/embeddings", embed_batch_max = 32L,
                          default_model = NULL, models = character(),
                          embed_model = NULL,
                          supports = list(), extra_headers = list(),
                          extra_body = list(), error_style = "openai",
                          reasoning_field = "reasoning_content",
                          max_tokens_field = "max_tokens",
                          docs_url = NULL,
                          requires_base_url = FALSE, base_url_env = NULL,
                          anthropic_version = NULL) {
  supports <- utils::modifyList(
    list(json = TRUE, json_schema = FALSE, vision = FALSE, embedding = FALSE),
    supports
  )
  list(
    id = id, label = label, region = region, base_url = base_url,
    api_key_env = as.character(api_key_env), adapter = adapter, auth = auth,
    chat_path = chat_path, embed_path = embed_path,
    embed_batch_max = as.integer(embed_batch_max),
    default_model = default_model, models = as.character(models),
    embed_model = embed_model, supports = supports,
    extra_headers = extra_headers, extra_body = extra_body,
    error_style = error_style, reasoning_field = reasoning_field,
    max_tokens_field = max_tokens_field,
    docs_url = docs_url, requires_base_url = isTRUE(requires_base_url),
    base_url_env = base_url_env, anthropic_version = anthropic_version
  )
}

builtin_provider_list <- function() {
  list(
    deepseek = provider_spec(
      "deepseek", "DeepSeek", "CN", "https://api.deepseek.com/v1",
      api_key_env = c("DEEPSEEK_API_KEY", "deepseek_API_KEY"),
      default_model = "deepseek-chat",
      models = c("deepseek-chat", "deepseek-reasoner", "deepseek-v4-flash"),
      supports = list(json = TRUE, vision = FALSE, embedding = FALSE),
      docs_url = "https://api-docs.deepseek.com/"
    ),
    qwen = provider_spec(
      "qwen", "Alibaba DashScope / Qwen", "CN",
      "https://dashscope.aliyuncs.com/compatible-mode/v1",
      api_key_env = c("DASHSCOPE_API_KEY", "ALIYUN_API_KEY", "aliyun_key", "aliyun_plan"),
      default_model = "qwen3.7-flash",
      models = c("qwen3.7-flash", "qwen3.7-max-2026-06-08", "qwen3.6-flash",
                 "qwen3-vl-plus"),
      embed_model = "text-embedding-v4", embed_batch_max = 10L,
      supports = list(json = TRUE, json_schema = FALSE, vision = TRUE,
                      embedding = TRUE),
      extra_body = list(enable_thinking = FALSE),
      docs_url = "https://help.aliyun.com/zh/model-studio/"
    ),
    zhipu = provider_spec(
      "zhipu", "Zhipu GLM", "CN", "https://open.bigmodel.cn/api/paas/v4",
      api_key_env = c("ZHIPUAI_API_KEY", "ZHIPU_API_KEY", "GLM_API_KEY"),
      default_model = "glm-4.6",
      models = c("glm-4.6", "glm-4.5", "glm-4v-plus", "glm-4v-flash"),
      embed_model = "embedding-3", embed_batch_max = 64L,
      supports = list(json = TRUE, vision = TRUE, embedding = TRUE),
      docs_url = "https://docs.bigmodel.cn/"
    ),
    moonshot = provider_spec(
      "moonshot", "Moonshot Kimi", "CN", "https://api.moonshot.cn/v1",
      api_key_env = c("MOONSHOT_API_KEY", "KIMI_API_KEY"),
      default_model = "kimi-k2-0905-preview",
      models = c("kimi-k2-0905-preview", "kimi-k2-turbo-preview",
                 "moonshot-v1-8k", "moonshot-v1-vision-preview"),
      supports = list(json = TRUE, vision = TRUE, embedding = FALSE),
      docs_url = "https://platform.moonshot.cn/docs/"
    ),
    ark = provider_spec(
      "ark", "Volcengine Ark / Doubao", "CN",
      "https://ark.cn-beijing.volces.com/api/v3",
      api_key_env = c("ARK_API_KEY", "VOLCENGINE_API_KEY", "huoshan_plan"),
      default_model = "doubao-seed-1-6-250915",
      models = c("doubao-seed-1-6-250915", "doubao-seed-1-6-flash-250828",
                 "doubao-1-5-vision-pro-32k-250115"),
      embed_model = "doubao-embedding-text-240715", embed_batch_max = 64L,
      supports = list(json = TRUE, vision = TRUE, embedding = TRUE),
      docs_url = "https://www.volcengine.com/docs/82379"
    ),
    siliconflow = provider_spec(
      "siliconflow", "SiliconFlow", "CN", "https://api.siliconflow.cn/v1",
      api_key_env = "SILICONFLOW_API_KEY",
      default_model = "deepseek-ai/DeepSeek-V3",
      models = c("deepseek-ai/DeepSeek-V3", "Qwen/Qwen2.5-72B-Instruct",
                 "Qwen/Qwen2.5-VL-72B-Instruct", "THUDM/GLM-4.1V-9B-Thinking"),
      embed_model = "BAAI/bge-m3", embed_batch_max = 64L,
      supports = list(json = TRUE, vision = TRUE, embedding = TRUE),
      docs_url = "https://docs.siliconflow.cn/"
    ),
    minimax = provider_spec(
      "minimax", "MiniMax", "CN", "https://api.minimaxi.com/v1",
      api_key_env = "MINIMAX_API_KEY",
      default_model = "MiniMax-M2",
      models = c("MiniMax-M2", "MiniMax-Text-01"),
      embed_model = "embo-01", embed_batch_max = 32L,
      supports = list(json = TRUE, vision = FALSE, embedding = TRUE),
      error_style = "minimax",
      docs_url = "https://platform.minimaxi.com/document/"
    ),
    qianfan = provider_spec(
      "qianfan", "Baidu Qianfan", "CN", "https://qianfan.baidubce.com/v2",
      api_key_env = c("QIANFAN_API_KEY", "BAIDU_API_KEY"),
      default_model = "ernie-4.5-turbo-128k",
      models = c("ernie-4.5-turbo-128k", "ernie-x1-turbo-32k",
                 "ernie-4.5-8k-preview"),
      embed_model = "embedding-v1", embed_batch_max = 16L,
      supports = list(json = TRUE, vision = TRUE, embedding = TRUE),
      docs_url = "https://cloud.baidu.com/doc/WENXINWORKSHOP/"
    ),
    hunyuan = provider_spec(
      "hunyuan", "Tencent Hunyuan", "CN", "https://api.hunyuan.cloud.tencent.com/v1",
      api_key_env = c("HUNYUAN_API_KEY", "TENCENT_API_KEY"),
      default_model = "hunyuan-turbos-latest",
      models = c("hunyuan-turbos-latest", "hunyuan-t1-latest", "hunyuan-large"),
      embed_model = "hunyuan-embedding", embed_batch_max = 32L,
      supports = list(json = TRUE, vision = TRUE, embedding = TRUE),
      docs_url = "https://cloud.tencent.com/document/product/1729"
    ),
    stepfun = provider_spec(
      "stepfun", "StepFun", "CN", "https://api.stepfun.com/v1",
      api_key_env = "STEPFUN_API_KEY",
      default_model = "step-3",
      models = c("step-3", "step-2-mini", "step-1v-8k"),
      embed_model = "step-embedding", embed_batch_max = 32L,
      supports = list(json = TRUE, vision = TRUE, embedding = TRUE),
      docs_url = "https://platform.stepfun.com/docs/"
    ),
    spark = provider_spec(
      "spark", "iFlytek Spark", "CN", "https://spark-api-open.xf-yun.com/v1",
      api_key_env = c("SPARK_API_KEY", "XFYUN_API_KEY"),
      default_model = "4.0Ultra",
      models = c("4.0Ultra", "generalv3.5", "lite"),
      embed_model = "embedding", embed_batch_max = 32L,
      supports = list(json = TRUE, vision = TRUE, embedding = TRUE),
      docs_url = "https://www.xfyun.cn/doc/spark/"
    ),
    openai = provider_spec(
      "openai", "OpenAI", "INTL", "https://api.openai.com/v1",
      api_key_env = "OPENAI_API_KEY",
      default_model = "gpt-4o-mini",
      models = c("gpt-4o", "gpt-4o-mini", "o4-mini"),
      embed_model = "text-embedding-3-small", embed_batch_max = 2048L,
      supports = list(json = TRUE, json_schema = TRUE, vision = TRUE,
                      embedding = TRUE),
      docs_url = "https://platform.openai.com/docs/"
    ),
    anthropic = provider_spec(
      "anthropic", "Anthropic Claude", "INTL", "https://api.anthropic.com/v1",
      api_key_env = "ANTHROPIC_API_KEY", adapter = "anthropic", auth = "x-api-key",
      chat_path = "/messages", embed_path = NA_character_,
      anthropic_version = "2026-10-21",
      default_model = "claude-opus-5-5",
      models = c("claude-opus-5-5", "claude-sonnet-5-5", "claude-haiku-5-5",
                 "claude-fable-5-2"),
      supports = list(json = TRUE, json_schema = TRUE, vision = TRUE,
                      embedding = FALSE),
      reasoning_field = "thinking",
      docs_url = "https://platform.claude.com/docs/"
    ),
    gemini = provider_spec(
      "gemini", "Google Gemini", "INTL",
      "https://generativelanguage.googleapis.com/v1beta/openai",
      api_key_env = c("GEMINI_API_KEY", "GOOGLE_API_KEY"),
      default_model = "gemini-2.5-flash",
      models = c("gemini-2.5-pro", "gemini-2.5-flash"),
      embed_path = NA_character_,
      # The OpenAI-compatibility layer does not reliably honour response_format;
      # JSON is requested through a system instruction instead.
      supports = list(json = FALSE, json_schema = FALSE, vision = TRUE,
                      embedding = FALSE),
      docs_url = "https://ai.google.dev/gemini-api/docs/"
    ),
    openrouter = provider_spec(
      "openrouter", "OpenRouter", "INTL", "https://openrouter.ai/api/v1",
      api_key_env = "OPENROUTER_API_KEY",
      default_model = "openai/gpt-4o-mini",
      models = c("anthropic/claude-sonnet-5-5", "openai/gpt-4o-mini",
                 "deepseek/deepseek-chat"),
      supports = list(json = TRUE, json_schema = TRUE, vision = TRUE,
                      embedding = FALSE),
      extra_headers = list(`X-Title` = "parallm"),
      docs_url = "https://openrouter.ai/docs/"
    ),
    groq = provider_spec(
      "groq", "Groq", "INTL", "https://api.groq.com/openai/v1",
      api_key_env = "GROQ_API_KEY",
      default_model = "llama-3.3-70b-versatile",
      models = c("llama-3.3-70b-versatile", "llama-3.1-8b-instant"),
      supports = list(json = TRUE, vision = FALSE, embedding = FALSE),
      docs_url = "https://console.groq.com/docs/"
    ),
    mistral = provider_spec(
      "mistral", "Mistral AI", "INTL", "https://api.mistral.ai/v1",
      api_key_env = "MISTRAL_API_KEY",
      default_model = "mistral-large-latest",
      models = c("mistral-large-latest", "mistral-small-latest"),
      embed_model = "mistral-embed", embed_batch_max = 128L,
      supports = list(json = TRUE, vision = FALSE, embedding = TRUE),
      docs_url = "https://docs.mistral.ai/"
    ),
    xai = provider_spec(
      "xai", "xAI Grok", "INTL", "https://api.x.ai/v1",
      api_key_env = "XAI_API_KEY",
      default_model = "grok-3",
      models = c("grok-3", "grok-3-mini", "grok-2-vision-latest"),
      supports = list(json = TRUE, vision = TRUE, embedding = FALSE),
      docs_url = "https://docs.x.ai/"
    ),
    together = provider_spec(
      "together", "Together AI", "INTL", "https://api.together.xyz/v1",
      api_key_env = "TOGETHER_API_KEY",
      default_model = "meta-llama/Llama-3.3-70B-Instruct-Turbo",
      models = c("meta-llama/Llama-3.3-70B-Instruct-Turbo",
                 "Qwen/Qwen2.5-72B-Instruct-Turbo"),
      embed_model = "BAAI/bge-large-en-v1.5", embed_batch_max = 128L,
      supports = list(json = TRUE, vision = TRUE, embedding = TRUE),
      docs_url = "https://docs.together.ai/"
    ),
    ollama = provider_spec(
      "ollama", "Ollama / local server", "LOCAL", "http://localhost:11434/v1",
      api_key_env = character(), auth = "none",
      default_model = "qwen2.5:7b",
      models = c("qwen2.5:7b", "llama3.1:8b", "qwen2.5vl:7b"),
      embed_model = "nomic-embed-text", embed_batch_max = 32L,
      supports = list(json = TRUE, vision = TRUE, embedding = TRUE),
      base_url_env = "OLLAMA_HOST",
      docs_url = "https://github.com/ollama/ollama/blob/main/docs/openai.md"
    ),
    custom = provider_spec(
      "custom", "Custom OpenAI-compatible endpoint", "ANY", NA_character_,
      api_key_env = c("LLM_API_KEY", "CUSTOM_API_KEY", "TEACHER_API_KEY",
                      "OPENAI_API_KEY"),
      default_model = NULL, supports = list(json = TRUE, vision = TRUE,
                                             embedding = TRUE),
      requires_base_url = TRUE, docs_url = NULL
    )
  )
}

provider_aliases <- function() {
  c(
    dashscope = "qwen", bailian = "qwen", aliyun = "qwen", tongyi = "qwen",
    kimi = "moonshot", moonshotai = "moonshot",
    doubao = "ark", volcengine = "ark", volces = "ark",
    glm = "zhipu", bigmodel = "zhipu", zhipuai = "zhipu",
    claude = "anthropic", anthropic_api = "anthropic",
    google = "gemini", googlegemini = "gemini",
    local = "ollama", vllm = "ollama", lmstudio = "ollama",
    baidu = "qianfan", wenxin = "qianfan",
    tencent = "hunyuan", xfyun = "spark", iflytek = "spark"
  )
}

all_providers <- function() {
  utils::modifyList(builtin_provider_list(), .parallm_env$custom_providers)
}

match_keyword_filter <- function(texts, filter) {
  if (is.null(filter) || !length(filter)) return(rep(TRUE, length(texts)))
  if (!is.character(filter) || anyNA(filter) || !all(nzchar(filter))) {
    cli::cli_abort("{.arg filter} must be a non-empty character vector.")
  }
  texts <- ifelse(is.na(texts), "", texts)
  keep <- rep(TRUE, length(texts))
  for (kw in filter) {
    hit <- tryCatch(
      grepl(kw, texts, ignore.case = TRUE),
      error = function(e) grepl(kw, texts, ignore.case = TRUE, fixed = TRUE)
    )
    keep <- keep & hit
  }
  keep
}

#' List built-in LLM providers
#'
#' Returns the provider registry as a tibble. Custom providers registered with
#' [llm_provider_add()] are included by default.
#'
#' @param include_custom Include providers registered with [llm_provider_add()].
#' @param filter Optional keyword(s) or regex used to filter providers
#'   case-insensitively across `id`, `label`, `default_model`, and `models`.
#' @return A tibble with one row per provider.
#' @export
#' @examples
#' llm_providers()[c("id", "base_url", "default_model")]
#' llm_providers(filter = "qwen")
llm_providers <- function(include_custom = TRUE, filter = NULL) {
  reg <- if (include_custom) all_providers() else builtin_provider_list()
  rows <- lapply(names(reg), function(id) {
    p <- reg[[id]]
    tibble::tibble(
      id = p$id,
      label = p$label,
      region = p$region,
      adapter = p$adapter,
      base_url = p$base_url %||% NA_character_,
      default_model = p$default_model %||% NA_character_,
      key_env = paste(p$api_key_env, collapse = ", "),
      supports_json = isTRUE(p$supports$json),
      supports_json_schema = isTRUE(p$supports$json_schema),
      supports_vision = isTRUE(p$supports$vision),
      supports_embedding = isTRUE(p$supports$embedding),
      docs_url = p$docs_url %||% NA_character_,
      custom = id %in% names(.parallm_env$custom_providers),
      models = list(p$models)
    )
  })
  tbl <- do.call(rbind, rows)
  if (!is.null(filter) && nrow(tbl)) {
    searchable <- vapply(seq_len(nrow(tbl)), function(i) {
      paste(
        tbl$id[[i]], tbl$label[[i]],
        tbl$default_model[[i]] %||% "",
        paste(unlist(tbl$models[[i]]), collapse = " "),
        sep = " "
      )
    }, character(1))
    tbl <- tbl[match_keyword_filter(searchable, filter), , drop = FALSE]
  }
  tbl
}

#' Get a provider specification
#'
#' @param id Provider id (see [llm_providers()]). Common aliases such as
#'   `"dashscope"`, `"kimi"`, `"doubao"`, `"glm"`, `"claude"` and `"local"` are
#'   accepted. If `NULL`, the session option `parallm.provider` is used; without
#'   that option an error asks you to supply a provider explicitly.
#' @return A list describing the provider.
#' @export
#' @examples
#' llm_provider("qwen")$base_url
#' llm_provider("claude")$adapter
llm_provider <- function(id = NULL) {
  id <- resolve_provider_id(id)
  reg <- all_providers()
  if (!id %in% names(reg)) {
    cli::cli_abort(c(
      "Unknown provider {.val {id}}.",
      "i" = "Available providers: {.val {names(reg)}}.",
      "i" = "Did you mean {.val {suggest_id(id, names(reg))}}?"
    ))
  }
  reg[[id]]
}

resolve_provider_id <- function(provider = NULL) {
  if (is.null(provider)) provider <- getOption("parallm.provider")
  if (is.null(provider)) {
    cli::cli_abort(c(
      "Supply {.arg provider} explicitly.",
      "i" = "Example: {.code llm_config(provider = \"deepseek\", model = \"deepseek-chat\", api_key = my_key)}.",
      "i" = "Available ids: {.val {names(all_providers())}}.",
      "i" = "Or set a session default once: {.code options(parallm.provider = \"deepseek\")}."
    ))
  }
  if (!is_nonempty_string(provider)) {
    cli::cli_abort("{.arg provider} must be a single provider id.")
  }
  id <- tolower(provider)
  aliases <- provider_aliases()
  if (id %in% names(aliases)) id <- aliases[[id]]
  id
}

#' Register a custom provider
#'
#' Adds (or overrides) a provider in the session registry. Useful for
#' OpenAI-compatible endpoints, proxies, or vendors not built in.
#'
#' @param id Unique provider id.
#' @param base_url Base URL, e.g. `"https://example.com/v1"`.
#' @param label Human-readable label.
#' @param api_key_env Environment variables checked for the API key, in order.
#' @param adapter `"openai"` (default) or `"anthropic"`.
#' @param auth `"bearer"`, `"x-api-key"`, or `"none"`.
#' @param chat_path,embed_path Endpoint paths relative to `base_url`.
#' @param default_model,models Default and suggested model ids.
#' @param embed_model Default embedding model.
#' @param embed_batch_max Maximum inputs per embeddings request.
#' @param supports Named list of logicals: `json`, `json_schema`, `vision`,
#'   `embedding`.
#' @param extra_headers,extra_body Headers/body fields sent with every request.
#' @param error_style Error body style: `"openai"`, `"dashscope"`, `"minimax"`.
#' @param docs_url Documentation URL.
#' @param persist Write the provider to the user config directory so it is
#'   available in future sessions.
#' @return Invisibly, the provider specification.
#' @export
llm_provider_add <- function(id, base_url, label = id, api_key_env = character(),
                             adapter = c("openai", "anthropic"),
                             auth = "bearer", chat_path = NULL, embed_path = NULL,
                             default_model = NULL, models = character(),
                             embed_model = NULL, embed_batch_max = 32L,
                             supports = list(), extra_headers = list(),
                             extra_body = list(), error_style = "openai",
                             docs_url = NULL, persist = FALSE) {
  if (!is_nonempty_string(id)) cli::cli_abort("{.arg id} must be a non-empty string.")
  if (!is_nonempty_string(base_url)) cli::cli_abort("{.arg base_url} must be a non-empty string.")
  adapter <- match.arg(adapter)
  id <- tolower(id)
  if (id %in% names(builtin_provider_list())) {
    warn_once(paste0("override:", id),
              "Overriding built-in provider {.val {id}} for this session.")
  }
  chat_path <- chat_path %||% if (adapter == "anthropic") "/messages" else "/chat/completions"
  embed_path <- embed_path %||% "/embeddings"
  spec <- provider_spec(
    id = id, label = label, region = "CUSTOM", base_url = sub("/+$", "", base_url),
    api_key_env = api_key_env, adapter = adapter, auth = auth,
    chat_path = chat_path, embed_path = embed_path,
    embed_batch_max = embed_batch_max, default_model = default_model,
    models = models, embed_model = embed_model, supports = supports,
    extra_headers = extra_headers, extra_body = extra_body,
    error_style = error_style, docs_url = docs_url,
    anthropic_version = if (adapter == "anthropic") "2026-10-21" else NULL
  )
  .parallm_env$custom_providers[[id]] <- spec
  if (isTRUE(persist)) save_custom_providers()
  invisible(spec)
}

#' Remove a custom provider
#'
#' Removes a provider previously registered with [llm_provider_add()]. Built-in
#' providers cannot be removed; override them instead.
#'
#' @param id Provider id.
#' @param persist Also remove it from the user config directory.
#' @return Invisibly `TRUE` if removed.
#' @export
llm_provider_remove <- function(id, persist = FALSE) {
  id <- resolve_provider_id(id)
  if (is.null(.parallm_env$custom_providers[[id]])) {
    cli::cli_abort("Provider {.val {id}} is not a custom provider.")
  }
  .parallm_env$custom_providers[[id]] <- NULL
  if (isTRUE(persist)) save_custom_providers()
  invisible(TRUE)
}

#' List available models from a provider API
#'
#' Queries the provider's `/models` endpoint using the configured credentials
#' and base URL. Supported by OpenAI-compatible endpoints and Anthropic.
#'
#' @param provider Provider id or alias. Supply it explicitly; see
#'   [llm_config()].
#' @param filter Optional keyword(s) or regex used to filter models
#'   case-insensitively across `id` and `display_name`. Multiple keywords require
#'   all of them to match.
#' @param api_key Optional API key override.
#' @param base_url Optional base URL override.
#' @param timeout Request timeout in seconds.
#' @param proxy Optional proxy; see [httr2::req_proxy()].
#' @return A tibble with columns `id`, `owned_by`, `created`, and
#'   `display_name`.
#' @export
#' @examples
#' \dontrun{
#' llm_models("qwen", api_key = Sys.getenv("DASHSCOPE_API_KEY"))
#' llm_models("qwen", filter = "flash", api_key = Sys.getenv("DASHSCOPE_API_KEY"))
#' }
llm_models <- function(provider = NULL, filter = NULL, api_key = NULL,
                       base_url = NULL, timeout = 30, proxy = NULL) {
  id <- resolve_provider_id(provider)
  spec <- llm_provider(id)
  resolved_url <- resolve_base_url(spec, base_url)
  key <- resolve_api_key(spec, api_key, resolved_url)
  cfg <- list(
    provider = id, spec = spec, base_url = resolved_url, api_key = key,
    timeout = timeout, retries = 1L, retry_wait = 1, max_active = 1L,
    rpm = NULL, extra_headers = spec$extra_headers,
    proxy = proxy %||% getOption("parallm.proxy")
  )
  url <- url_join(resolved_url, "models")
  req <- httr2::request(url)
  req <- do.call(httr2::req_headers, c(list(req), request_headers(cfg)))
  req <- finalize_request(req, cfg)
  rec <- perform_requests(list(req), cfg, progress = FALSE, total = 1L)[[1]]
  if (!is.null(rec$error)) {
    cli::cli_abort("Failed to list models for {.val {id}}: {rec$error}")
  }
  body <- tryCatch(
    jsonlite::fromJSON(rec$body_text, simplifyVector = FALSE),
    error = function(e) NULL
  )
  items <- body$data %||% body$models
  if (is.null(items) || !length(items)) {
    return(tibble::tibble(
      id = character(), owned_by = character(),
      created = character(), display_name = character()
    ))
  }
  rows <- lapply(items, function(m) {
    created_raw <- m$created_at %||% m$created %||% NA
    created_chr <- if (is.numeric(created_raw) && length(created_raw) == 1L) {
      format(as.POSIXct(created_raw, origin = "1970-01-01", tz = "UTC"),
             "%Y-%m-%dT%H:%M:%SZ")
    } else if (is.null(created_raw) || is.na(created_raw)) {
      NA_character_
    } else {
      as.character(created_raw)
    }
    tibble::tibble(
      id = as.character(m$id %||% m$name %||% NA_character_),
      owned_by = as.character(m$owned_by %||% NA_character_),
      created = created_chr,
      display_name = as.character(m$display_name %||% NA_character_)
    )
  })
  tbl <- do.call(rbind, rows)
  if (!is.null(filter) && nrow(tbl)) {
    searchable <- paste(
      ifelse(is.na(tbl$id), "", tbl$id),
      ifelse(is.na(tbl$display_name), "", tbl$display_name),
      sep = " "
    )
    tbl <- tbl[match_keyword_filter(searchable, filter), , drop = FALSE]
  }
  tbl
}

provider_config_path <- function() {
  dir <- tools::R_user_dir("parallm", "config")
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  file.path(dir, "providers.json")
}

save_custom_providers <- function() {
  path <- provider_config_path()
  writeLines(
    jsonlite::toJSON(.parallm_env$custom_providers, auto_unbox = TRUE,
                     null = "null", na = "null", pretty = TRUE),
    path, useBytes = TRUE
  )
  invisible(path)
}

load_custom_providers <- function() {
  path <- provider_config_path()
  if (!file.exists(path)) return(invisible(NULL))
  parsed <- tryCatch(
    jsonlite::fromJSON(path, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(parsed) || !is.list(parsed)) return(invisible(NULL))
  .parallm_env$custom_providers <- parsed
  invisible(NULL)
}

.onLoad <- function(libname, pkgname) {
  load_custom_providers()
}
