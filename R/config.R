# Configuration and credential resolution ------------------------------------

resolve_base_url <- function(spec, base_url = NULL) {
  if (is_nonempty_string(base_url)) return(sub("/+$", "", base_url))
  opt <- getOption(paste0("parallm.base_url.", spec$id))
  if (is_nonempty_string(opt)) return(sub("/+$", "", opt))
  if (!is.null(spec$base_url_env) && nzchar(Sys.getenv(spec$base_url_env))) {
    host <- sub("/+$", "", Sys.getenv(spec$base_url_env))
    if (!grepl("^https?://", host, ignore.case = TRUE)) {
      host <- paste0("http://", host)
    }
    # OLLAMA_HOST is usually host:port without a path; add /v1 for the
    # OpenAI-compatible endpoint.
    if (!grepl("/v1", host, fixed = TRUE)) host <- url_join(host, "v1")
    return(host)
  }
  if (isTRUE(spec$requires_base_url) || is.null(spec$base_url)) {
    cli::cli_abort(c(
      "Provider {.val {spec$id}} requires a {.arg base_url}.",
      "i" = "Set it with {.code llm_config(provider = \"{spec$id}\", base_url = \"https://.../v1\")}."
    ))
  }
  sub("/+$", "", spec$base_url)
}

resolve_api_key <- function(spec, api_key = NULL, base_url = NULL) {
  if (spec$auth == "none") return("")
  if (is_nonempty_string(api_key)) return(api_key)

  opt_name <- paste0("parallm.key.", spec$id)
  opt <- getOption(opt_name)
  if (is_nonempty_string(opt)) return(opt)

  candidates <- spec$api_key_env
  # Token Plan keys use their own environment variable.
  if (!is.null(base_url) && grepl("token-plan", base_url, fixed = TRUE) &&
      "aliyun_plan" %in% candidates) {
    candidates <- c("aliyun_plan", setdiff(candidates, "aliyun_plan"))
  }

  for (nm in candidates) {
    val <- Sys.getenv(nm, unset = "")
    if (nzchar(val)) return(val)
  }

  hints <- if (length(candidates)) {
    c(
      "i" = "Set one of {.val {candidates}} in the environment, e.g. {.code Sys.setenv({candidates[[1]]} = \"...\")}.",
      "i" = "Or set {.code options({opt_name} = \"...\")} / pass {.arg api_key} explicitly."
    )
  } else {
    c("i" = "Set {.code options({opt_name} = \"...\")} or pass {.arg api_key} explicitly.")
  }
  cli::cli_abort(c(
    "No API key found for provider {.val {spec$id}}.",
    hints
  ))
}

#' Resolve a provider API key
#'
#' Looks up the key in the explicit argument, then the `parallm.key.<provider>`
#' option, then the provider's environment variables. The key is never printed
#' by this package's print methods.
#'
#' @details
#' An ordinary R variable such as `huoshan_key <- Sys.getenv("huoshan_plan")`
#' is **not** read automatically. Either pass it as `api_key = huoshan_key`, or
#' rely on the environment variable itself when its name is one of the
#' provider's built-in candidates (for example `huoshan_plan` for `"ark"`).
#' Environment variables are read at call time, so `Sys.setenv()` just before
#' the call is enough.
#'
#' @param provider Provider id; supply it explicitly (see [llm_config()]).
#' @param api_key Optional explicit key.
#' @return Invisibly, an object of class `parallm_key` (a list with `key` and
#'   `source`).
#' @export
#' @examples
#' \dontrun{
#' Sys.setenv(huoshan_plan = "sk-test")
#' llm_key("ark")$source   # "huoshan_plan"
#' llm_key("ark", api_key = Sys.getenv("huoshan_plan"))$source
#' }
llm_key <- function(provider = NULL, api_key = NULL) {
  id <- resolve_provider_id(provider)
  spec <- llm_provider(id)
  base <- resolve_base_url(spec, NULL)
  if (is_nonempty_string(api_key)) {
    src <- "argument"
  } else {
    opt_name <- paste0("parallm.key.", id)
    if (is_nonempty_string(getOption(opt_name))) {
      src <- opt_name
      api_key <- getOption(opt_name)
    } else {
      src <- NULL
      cands <- spec$api_key_env
      for (nm in cands) {
        if (nzchar(Sys.getenv(nm, unset = ""))) {
          src <- nm
          break
        }
      }
    }
  }
  if (is.null(src)) {
    # Reuse the resolver's error message.
    resolve_api_key(spec, NULL, base)
  }
  key <- if (spec$auth == "none") "" else resolve_api_key(spec, api_key, base)
  structure(
    list(key = key, source = src %||% "none", provider = id),
    class = "parallm_key"
  )
}

#' @export
print.parallm_key <- function(x, ...) {
  cli::cli_text("<parallm_key> provider {.val {x$provider}}, source {.val {x$source}}, key {.emph <hidden>}")
  invisible(x)
}

#' Build a provider configuration
#'
#' A configuration object bundles the provider, model, credentials and request
#' defaults. It can be passed to [llm_chat()], [llm_batch()] and [llm_embed()].
#'
#' @param provider Provider id or alias. Always supply this explicitly; `NULL`
#'   falls back to `getOption("parallm.provider")` and errors if that is unset.
#' @param model Model id. `NULL` uses the provider's default model.
#' @param api_key API key. Pass an R variable here if your key is not in the
#'   environment; `NULL` reads the environment (see [llm_key()] and the
#'   "How API keys are passed" section in the README).
#' @param base_url Base URL override (for proxies, local servers or Token Plan).
#' @param temperature Sampling temperature. `NULL` sends no temperature.
#' @param max_tokens Maximum output tokens. `NULL` sends no limit.
#' @param json Ask for JSON output.
#' @param schema JSON schema (R list, JSON string, or path to a `.json` file).
#' @param timeout Request timeout in seconds.
#' @param retries Number of retries after the first attempt.
#' @param retry_wait Base waits between retries (seconds).
#' @param json_retries Number of repair retries when `json = TRUE` or `schema`
#'   is supplied and output fails JSON parsing or schema validation (default `0`).
#' @param max_active Maximum concurrent requests for batch calls.
#' @param rpm Optional requests-per-minute cap for batch calls.
#' @param extra_body Extra fields merged into the request body.
#' @param extra_headers Extra HTTP headers.
#' @param proxy Optional proxy; see [httr2::req_proxy()].
#' @return An object of class `parallm_config`.
#' @export
#' @examples
#' \dontrun{
#' cfg <- llm_config(provider = "deepseek", model = "deepseek-chat")
#' llm_chat("Hello", config = cfg)
#' }
llm_config <- function(provider = NULL, model = NULL, api_key = NULL,
                       base_url = NULL, temperature = NULL, max_tokens = NULL,
                       json = FALSE, schema = NULL, timeout = 120,
                       retries = 3, retry_wait = c(2, 5, 10),
                       json_retries = 0, max_active = 10, rpm = NULL,
                       extra_body = list(), extra_headers = list(),
                       proxy = NULL) {
  id <- resolve_provider_id(provider)
  spec <- llm_provider(id)
  base_url <- resolve_base_url(spec, base_url)
  key <- resolve_api_key(spec, api_key, base_url)
  model <- model %||% spec$default_model
  if (is.null(model)) {
    cli::cli_abort("Provider {.val {id}} has no default model; supply {.arg model}.")
  }
  extra_body <- merge_extra_body(spec$extra_body, extra_body)
  extra_headers <- utils::modifyList(spec$extra_headers, extra_headers %||% list())
  proxy <- proxy %||% getOption("parallm.proxy")
  structure(
    list(
      provider = id, spec = spec, model = model, base_url = base_url,
      api_key = key, temperature = temperature, max_tokens = max_tokens,
      json = isTRUE(json), schema = schema, timeout = timeout,
      retries = as.integer(retries), retry_wait = retry_wait,
      json_retries = max(0L, as.integer(json_retries)),
      max_active = as.integer(max_active), rpm = rpm,
      extra_body = extra_body, extra_headers = extra_headers, proxy = proxy
    ),
    class = "parallm_config"
  )
}

#' @export
print.parallm_config <- function(x, ...) {
  cli::cli_text("<parallm_config>")
  cli::cli_text("  provider:   {.val {x$provider}} ({x$spec$label})")
  cli::cli_text("  model:      {.val {x$model}}")
  cli::cli_text("  base_url:   {.url {x$base_url}}")
  cli::cli_text("  api_key:    {.emph <hidden>}")
  cli::cli_text("  json:       {x$json}")
  cli::cli_text("  timeout:    {x$timeout}s, retries: {x$retries}")
  invisible(x)
}

# Merge a config with per-call overrides.
resolve_call_config <- function(config = NULL, provider = NULL, model = NULL,
                                api_key = NULL, base_url = NULL,
                                temperature = NULL, max_tokens = NULL,
                                json = NULL, schema = NULL, timeout = NULL,
                                retries = NULL, retry_wait = NULL,
                                json_retries = NULL,
                                max_active = NULL, rpm = NULL,
                                extra_body = list(), extra_headers = list(),
                                proxy = NULL) {
  if (is.null(config)) {
    config <- llm_config(
      provider = provider, model = model, api_key = api_key, base_url = base_url,
      temperature = temperature, max_tokens = max_tokens,
      json = isTRUE(json), schema = schema,
      timeout = timeout %||% 120, retries = retries %||% 3,
      retry_wait = retry_wait %||% c(2, 5, 10),
      json_retries = json_retries %||% 0L,
      max_active = max_active %||% 10, rpm = rpm,
      extra_body = extra_body, extra_headers = extra_headers,
      proxy = proxy
    )
    return(config)
  }
  if (!inherits(config, "parallm_config")) {
    cli::cli_abort("{.arg config} must be created with {.fun llm_config}.")
  }
  switching_provider <- !is.null(provider) &&
    !identical(resolve_provider_id(provider), config$provider)
  if (switching_provider) {
    config <- llm_config(
      provider = provider,
      model = model,
      api_key = api_key,
      base_url = base_url,
      temperature = temperature %||% config$temperature,
      max_tokens = max_tokens %||% config$max_tokens,
      json = if (!is.null(json)) isTRUE(json) else config$json,
      schema = schema %||% config$schema,
      timeout = timeout %||% config$timeout,
      retries = retries %||% config$retries,
      retry_wait = retry_wait %||% config$retry_wait,
      json_retries = json_retries %||% config$json_retries %||% 0L,
      max_active = max_active %||% config$max_active,
      rpm = rpm %||% config$rpm,
      extra_body = extra_body,
      extra_headers = extra_headers,
      proxy = proxy %||% config$proxy
    )
    return(config)
  }
  if (!is.null(base_url)) config$base_url <- resolve_base_url(config$spec, base_url)
  if (!is.null(api_key)) config$api_key <- resolve_api_key(config$spec, api_key, config$base_url)
  if (!is.null(model)) config$model <- model
  if (!is.null(temperature)) config$temperature <- temperature
  if (!is.null(max_tokens)) config$max_tokens <- max_tokens
  if (!is.null(json)) config$json <- isTRUE(json)
  if (!is.null(schema)) config$schema <- schema
  if (!is.null(timeout)) config$timeout <- timeout
  if (!is.null(retries)) config$retries <- as.integer(retries)
  if (!is.null(retry_wait)) config$retry_wait <- retry_wait
  if (!is.null(json_retries)) config$json_retries <- max(0L, as.integer(json_retries))
  if (!is.null(max_active)) config$max_active <- as.integer(max_active)
  if (!is.null(rpm)) config$rpm <- rpm
  if (!is.null(proxy)) config$proxy <- proxy
  if (length(extra_body)) {
    config$extra_body <- merge_extra_body(config$extra_body, extra_body)
  }
  if (length(extra_headers)) {
    config$extra_headers <- utils::modifyList(config$extra_headers, extra_headers)
  }
  config
}

# Normalise the `schema` argument into a plain R list.
resolve_schema <- function(schema) {
  if (is.null(schema)) return(NULL)
  if (is.character(schema) && length(schema) == 1L && file.exists(schema)) {
    txt <- paste(readLines(schema, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    return(jsonlite::fromJSON(txt, simplifyVector = FALSE))
  }
  if (is.character(schema) && length(schema) == 1L) {
    return(jsonlite::fromJSON(schema, simplifyVector = FALSE))
  }
  if (is.list(schema)) return(schema)
  cli::cli_abort("{.arg schema} must be an R list, a JSON string, or a path to a JSON file.")
}
