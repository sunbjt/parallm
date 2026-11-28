# Single chat call -----------------------------------------------------------

response_cols <- c(
  "id", "provider", "model", "text", "json", "reasoning",
  "prompt_tokens", "completion_tokens", "total_tokens", "cached_tokens",
  "finish_reason", "http_status", "elapsed", "attempts", "error"
)

parse_response_body <- function(rec, cfg, json_prefer = "any") {
  body <- tryCatch(
    jsonlite::fromJSON(rec$body_text, simplifyVector = FALSE),
    error = function(e) NULL
  )
  parsed <- if (identical(cfg$spec$adapter, "anthropic")) {
    parse_anthropic_response(body)
  } else {
    parse_openai_response(
      body,
      error_style = cfg$spec$error_style,
      reasoning_field = cfg$spec$reasoning_field %||% "reasoning_content"
    )
  }
  if (!isTRUE(parsed$ok)) {
    parsed$error <- parsed$error %||% "could not parse response"
    parsed$error_type <- parsed$error_type %||% "parse"
    parsed$text <- ""
  }
  status <- rec$status
  if (!is.null(status) && !is.na(status) && status >= 300L && !is.null(parsed$error) &&
      !grepl("^HTTP [0-9]+", parsed$error)) {
    parsed$error <- sprintf("HTTP %d: %s", as.integer(status), parsed$error)
  }
  parsed
}

apply_json_parsing <- function(parsed, cfg, json_prefer = "any",
                               schema = resolve_schema(cfg$schema)) {
  if (!(isTRUE(cfg$json) || !is.null(schema))) return(parsed)
  if (!nzchar(parsed$text %||% "")) {
    parsed$json <- NULL
    parsed$parse_issue <- "empty content"
    return(parsed)
  }
  res <- parse_json_text(parsed$text, prefer = json_prefer)
  if (!res$ok) {
    parsed$json <- NULL
    parsed$parse_issue <- res$error
    return(parsed)
  }
  parsed$json <- res$value
  if (!is.null(schema)) {
    schema_err <- validate_json_schema(res$value, schema)
    if (!is.null(schema_err)) {
      parsed$parse_issue <- paste0("schema mismatch (", schema_err, ")")
      return(parsed)
    }
  }
  parsed$parse_issue <- NULL
  parsed
}

make_response <- function(parsed, rec, cfg, elapsed = NA_real_,
                          json_prefer = "any",
                          schema = resolve_schema(cfg$schema)) {
  parsed <- apply_json_parsing(parsed, cfg, json_prefer, schema = schema)
  usage <- parsed$usage %||% list(
    prompt_tokens = 0, completion_tokens = 0, total_tokens = 0,
    cached_tokens = 0, cache_write_tokens = 0
  )
  error <- response_error_flag(parsed)
  structure(
    list(
      provider = cfg$provider, model = cfg$model,
      text = parsed$text %||% NA_character_,
      reasoning = parsed$reasoning %||% "",
      json = parsed$json %||% NULL,
      finish_reason = parsed$finish_reason %||% NA_character_,
      usage = usage,
      http_status = rec$status, elapsed = elapsed, attempts = rec$attempts,
      request_id = parsed$request_id %||% NA_character_,
      raw = parsed, error = error
    ),
    class = "parallm_response"
  )
}

error_response <- function(rec, cfg, elapsed = NA_real_) {
  structure(
    list(
      provider = cfg$provider, model = cfg$model,
      text = NA_character_, reasoning = "", json = NULL,
      finish_reason = NA_character_,
      usage = list(prompt_tokens = 0, completion_tokens = 0, total_tokens = 0,
                   cached_tokens = 0, cache_write_tokens = 0),
      http_status = rec$status, elapsed = elapsed, attempts = rec$attempts,
      request_id = NA_character_, raw = NULL,
      error = rec$error %||% "request failed"
    ),
    class = "parallm_response"
  )
}

#' Call a chat model once
#'
#' @param prompt A single prompt string.
#' @param system Optional system prompt.
#' @param messages Optional list of messages (see [llm_message()]) for multi-turn
#'   conversations; when supplied, `prompt` may be `NULL`.
#' @param config Optional configuration from [llm_config()].
#' @param provider Provider id or alias. Supply it explicitly; see
#'   [llm_config()].
#' @param model Model id.
#' @param api_key API key (defaults to the environment).
#' @param base_url Base URL override.
#' @param temperature Sampling temperature (`NULL` sends none).
#' @param max_tokens Maximum output tokens.
#' @param json Ask for JSON output.
#' @param schema Optional JSON schema.
#' @param images Images: a path/URL vector or list (see [llm_image()]).
#' @param timeout Request timeout in seconds.
#' @param retries Number of retries.
#' @param retry_wait Count of seconds between retries.
#' @param json_retries Number of repair retries when JSON parsing or schema
#'   validation fails (default `0`).
#' @param extra_body,extra_headers Extra request fields/headers.
#' @param proxy Optional proxy; see [httr2::req_proxy()].
#' @param verbose Print a one-line status.
#' @return A `parallm_response` object. Use `$text`, `$json`, `$usage` or
#'   `print()`; `as.character()` returns the text.
#' @export
#' @examples
#' \dontrun{
#' r <- llm_chat("Explain PageRank in one sentence.", provider = "qwen")
#' cat(r$text)
#' r$usage
#' json <- llm_chat("Name three LLM providers.",
#'                  provider = "deepseek", json = TRUE)$json
#' }
llm_chat <- function(prompt = NULL, system = NULL, messages = NULL,
                     config = NULL,
                     provider = NULL, model = NULL, api_key = NULL,
                     base_url = NULL, temperature = NULL, max_tokens = NULL,
                     json = NULL, schema = NULL, images = NULL,
                     timeout = NULL, retries = NULL, retry_wait = NULL,
                     json_retries = NULL, extra_body = list(),
                     extra_headers = list(), proxy = NULL, verbose = TRUE) {
  cfg <- resolve_call_config(
    config = config, provider = provider, model = model, api_key = api_key,
    base_url = base_url, temperature = temperature, max_tokens = max_tokens,
    json = json, schema = schema, timeout = timeout, retries = retries,
    retry_wait = retry_wait, json_retries = json_retries,
    extra_body = extra_body, extra_headers = extra_headers, proxy = proxy
  )
  sch <- resolve_schema(cfg$schema)
  msgs <- normalize_messages(prompt, system, messages, images)
  t0 <- Sys.time()
  usage_acc <- list(prompt_tokens = 0, completion_tokens = 0, total_tokens = 0,
                    cached_tokens = 0, cache_write_tokens = 0)
  total_attempts <- 0L
  cur_msgs <- msgs

  for (j_try in seq.int(0L, cfg$json_retries %||% 0L)) {
    req <- build_chat_request(cfg, cur_msgs, schema = sch)
    recs <- perform_requests(list(req), cfg, progress = FALSE, total = 1)
    rec <- recs[[1]]
    total_attempts <- total_attempts + (rec$attempts %||% 0L)
    elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

    if (!is.null(rec$error)) {
      resp <- error_response(rec, cfg, elapsed)
      resp$attempts <- total_attempts
      break
    }
    parsed <- parse_response_body(rec, cfg)
    resp <- make_response(parsed, rec, cfg, elapsed, schema = sch)
    for (fld in names(usage_acc)) {
      usage_acc[[fld]] <- usage_acc[[fld]] + (resp$usage[[fld]] %||% 0)
    }
    resp$usage <- usage_acc
    resp$attempts <- total_attempts

    if (is.null(resp$error) || !grepl("^json_parse_failed:", resp$error) ||
        j_try >= (cfg$json_retries %||% 0L)) {
      break
    }
    issue <- sub("^json_parse_failed: ", "", resp$error)
    repair_prompt <- sprintf(
      "Your previous output failed JSON validation (%s). Return ONLY valid JSON with no prose or Markdown code fences.",
      issue
    )
    if (!is.na(resp$text) && nzchar(resp$text)) {
      cur_msgs <- c(cur_msgs, list(
        llm_message("assistant", resp$text),
        llm_message("user", repair_prompt)
      ))
    } else {
      cur_msgs <- c(cur_msgs, list(llm_message("user", repair_prompt)))
    }
  }
  if (isTRUE(verbose)) {
    if (!is.null(resp$error)) {
      cli::cli_alert_danger("{cfg$provider}/{cfg$model}: {resp$error}")
    } else {
      cli::cli_alert_success("{cfg$provider}/{cfg$model}: {nchar(resp$text)} chars, {resp$usage$total_tokens} tokens, {round(resp$elapsed, 1)}s")
    }
  }
  resp
}

#' @export
as.character.parallm_response <- function(x, ...) {
  if (is.null(x$text) || is.na(x$text)) "" else x$text
}

#' @export
print.parallm_response <- function(x, ...) {
  cli::cli_text("<parallm_response> {.val {x$provider}}/{.val {x$model}}")
  if (!is.null(x$error)) cli::cli_alert_danger("error: {x$error}")
  if (!is.na(x$text) && nzchar(x$text)) {
    cli::cli_text(cli::col_grey("{strtrim(x$text, 500)}"))
  }
  u <- x$usage
  cli::cli_text("tokens: {u$prompt_tokens} in / {u$completion_tokens} out | elapsed {round(x$elapsed, 1)}s")
  invisible(x)
}

#' @export
as_tibble.parallm_response <- function(x, ...) {
  f <- response_fields(x)
  f$error <- f$error %||% NA_character_
  f$json <- list(f$json)
  tibble::as_tibble(f)
}

# Convert a response object into the batch row schema.
response_fields <- function(x, id = NA_integer_, json_value = NULL,
                            parse_issue = NULL) {
  list(
    id = id,
    provider = x$provider,
    model = x$model,
    text = x$text,
    json = list(json_value %||% x$json),
    reasoning = x$reasoning %||% NA_character_,
    prompt_tokens = x$usage$prompt_tokens %||% 0,
    completion_tokens = x$usage$completion_tokens %||% 0,
    total_tokens = x$usage$total_tokens %||% 0,
    cached_tokens = x$usage$cached_tokens %||% 0,
    finish_reason = x$finish_reason %||% NA_character_,
    http_status = x$http_status,
    elapsed = x$elapsed,
    attempts = x$attempts,
    error = x$error
  )
}
