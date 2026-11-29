# Request construction and execution -----------------------------------------

parallm_user_agent <- function() {
  "parallm/0.1.0 (+https://github.com/sunbjt/parallm)"
}

# Schema helpers -------------------------------------------------------------

# Add additionalProperties:false and required to every object, as required by
# strict JSON-schema modes (OpenAI strict, Anthropic output_config).
strictify_schema <- function(schema) {
  if (!is.list(schema)) return(schema)
  if (identical(schema$type, "object") || !is.null(schema$properties)) {
    schema$properties <- lapply(schema$properties %||% list(), strictify_schema)
    schema$additionalProperties <- FALSE
    if (is.null(schema$required) && length(schema$properties)) {
      schema$required <- names(schema$properties)
    }
  }
  if (!is.null(schema$items)) schema$items <- strictify_schema(schema$items)
  if (!is.null(schema[["$defs"]])) {
    schema[["$defs"]] <- lapply(schema[["$defs"]], strictify_schema)
  }
  for (key in c("anyOf", "allOf", "oneOf")) {
    if (!is.null(schema[[key]])) schema[[key]] <- lapply(schema[[key]], strictify_schema)
  }
  schema
}

json_system_instruction <- function(schema = NULL) {
  base <- paste0(
    "Respond with a single valid JSON value and nothing else. ",
    "Do not wrap it in Markdown code fences and do not add commentary."
  )
  if (!is.null(schema)) {
    base <- paste0(
      base, " The JSON must conform to this schema: ",
      jsonlite::toJSON(schema, auto_unbox = TRUE, null = "null", na = "null")
    )
  }
  base
}

inject_json_instruction <- function(msgs, schema = NULL) {
  instruction <- llm_message("system", json_system_instruction(schema))
  c(list(instruction), msgs)
}

# Ensure single-element JSON Schema array keywords (required, enum) are not
# unboxed into scalars by jsonlite::toJSON(..., auto_unbox = TRUE).
box_schema_arrays <- function(schema) {
  if (!is.list(schema)) return(schema)
  for (fld in c("required", "enum")) {
    val <- schema[[fld]]
    if (!is.null(val) && is.atomic(val) && length(val) == 1L && !inherits(val, "AsIs")) {
      schema[[fld]] <- I(val)
    }
  }
  if (!is.null(schema$properties) && is.list(schema$properties)) {
    schema$properties <- lapply(schema$properties, box_schema_arrays)
  }
  if (!is.null(schema$items)) schema$items <- box_schema_arrays(schema$items)
  if (!is.null(schema[["$defs"]]) && is.list(schema[["$defs"]])) {
    schema[["$defs"]] <- lapply(schema[["$defs"]], box_schema_arrays)
  }
  for (key in c("anyOf", "allOf", "oneOf")) {
    if (!is.null(schema[[key]]) && is.list(schema[[key]])) {
      schema[[key]] <- lapply(schema[[key]], box_schema_arrays)
    }
  }
  schema
}

# Body / header builders -----------------------------------------------------

openai_schema_response_format <- function(schema) {
  list(
    type = "json_schema",
    json_schema = list(
      name = "parallm_output",
      strict = TRUE,
      schema = box_schema_arrays(strictify_schema(schema))
    )
  )
}

build_chat_body_openai <- function(cfg, msgs, schema = resolve_schema(cfg$schema)) {
  spec <- cfg$spec
  body <- list(model = cfg$model, messages = as_openai_messages(msgs), stream = FALSE)
  if (!is.null(cfg$temperature)) body$temperature <- cfg$temperature
  if (!is.null(cfg$max_tokens)) {
    body[[spec$max_tokens_field %||% "max_tokens"]] <- cfg$max_tokens
  }
  if (!is.null(schema) && isTRUE(spec$supports$json_schema)) {
    body$response_format <- openai_schema_response_format(schema)
  } else if (isTRUE(cfg$json) && isTRUE(spec$supports$json)) {
    body$response_format <- list(type = "json_object")
  }
  # DeepSeek reasoner rejects sampling parameters.
  if (identical(spec$id, "deepseek") && grepl("reasoner", cfg$model, fixed = TRUE)) {
    body$temperature <- NULL
    body$top_p <- NULL
  }
  merge_extra_body(body, cfg$extra_body)
}

build_chat_body_anthropic <- function(cfg, msgs, schema = resolve_schema(cfg$schema)) {
  conv <- as_anthropic_messages(msgs)
  body <- list(
    model = cfg$model,
    max_tokens = cfg$max_tokens %||% 4096,
    messages = conv$messages
  )
  if (nzchar(conv$system)) body$system <- conv$system
  if (!is.null(cfg$temperature)) {
    warn_once("anthropic-temperature",
              "Anthropic's current API rejects {.arg temperature}; the value is ignored.")
  }
  if (!is.null(schema)) {
    body$output_config <- list(
      format = list(type = "json_schema",
                    schema = box_schema_arrays(strictify_schema(schema)))
    )
  }
  merge_extra_body(body, cfg$extra_body)
}

request_headers <- function(cfg) {
  spec <- cfg$spec
  headers <- list(`Content-Type` = "application/json")
  if (identical(spec$auth, "bearer")) {
    headers$Authorization <- paste("Bearer", cfg$api_key)
  } else if (identical(spec$auth, "x-api-key")) {
    headers[["x-api-key"]] <- cfg$api_key
  }
  if (identical(spec$adapter, "anthropic") || identical(spec$auth, "x-api-key")) {
    headers[["anthropic-version"]] <- spec$anthropic_version %||% "2026-10-21"
  }
  for (nm in names(cfg$extra_headers)) headers[[nm]] <- cfg$extra_headers[[nm]]
  headers
}

finalize_request <- function(req, cfg) {
  req <- httr2::req_timeout(req, cfg$timeout)
  req <- httr2::req_user_agent(req, parallm_user_agent())
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  if (!is.null(cfg$proxy) && length(cfg$proxy)) {
    req <- apply_proxy(req, cfg$proxy)
  }
  req
}

apply_proxy <- function(req, proxy) {
  if (is.character(proxy) && length(proxy) == 1L) {
    m <- regmatches(proxy, regexec("^(?:(\\w+)://)?([^:/]+):(\\d+)$", proxy, perl = TRUE))[[1]]
    if (length(m) < 4) cli::cli_abort("Cannot parse {.arg proxy} {.val {proxy}}.")
    scheme <- if (nzchar(m[2])) paste0(m[2], "://") else "http://"
    return(httr2::req_proxy(req, url = paste0(scheme, m[3]), port = as.integer(m[4])))
  }
  if (is.list(proxy)) {
    return(do.call(httr2::req_proxy, c(list(req), proxy)))
  }
  cli::cli_abort("{.arg proxy} must be a URL string or a list of arguments to {.fun httr2::req_proxy}.")
}

build_chat_request <- function(cfg, msgs, schema = resolve_schema(cfg$schema)) {
  spec <- cfg$spec
  json_requested <- isTRUE(cfg$json) || !is.null(schema)

  needs_instruction <- FALSE
  if (identical(spec$adapter, "anthropic")) {
    needs_instruction <- json_requested && is.null(schema)
  } else {
    native_schema <- !is.null(schema) && isTRUE(spec$supports$json_schema)
    native_json <- is.null(schema) && json_requested && isTRUE(spec$supports$json)
    needs_instruction <- json_requested && !native_schema && !native_json
  }
  if (needs_instruction) msgs <- inject_json_instruction(msgs, schema)

  body <- if (identical(spec$adapter, "anthropic")) {
    build_chat_body_anthropic(cfg, msgs, schema = schema)
  } else {
    build_chat_body_openai(cfg, msgs, schema = schema)
  }

  url <- url_join(cfg$base_url, spec$chat_path)
  req <- httr2::request(url)
  req <- do.call(httr2::req_headers, c(list(req), request_headers(cfg)))
  req <- httr2::req_body_json(req, body, auto_unbox = TRUE, null = "null", na = "null")
  req <- finalize_request(req, cfg)

  .parallm_env$last_request <- list(
    provider = cfg$provider, model = cfg$model, url = url,
    n_messages = length(msgs),
    json = isTRUE(cfg$json), schema = !is.null(schema),
    created_at = Sys.time()
  )
  req
}

# Embeddings ----------------------------------------------------------------

build_embed_request <- function(cfg, inputs) {
  spec <- cfg$spec
  if (is.null(spec$embed_path) || is.na(spec$embed_path)) {
    cli::cli_abort("Provider {.val {cfg$provider}} does not support embeddings.")
  }
  native_dashscope <- identical(spec$id, "qwen") &&
    grepl("multimodal", cfg$model, fixed = TRUE)
  if (native_dashscope) {
    body <- list(
      model = cfg$model,
      input = list(texts = as.list(inputs)),
      parameters = compact_list(list(text_type = "document"))
    )
    url <- "https://dashscope.aliyuncs.com/api/v1/services/embeddings/multimodal-embedding/multimodal-embedding"
  } else {
    body <- list(model = cfg$model, input = as.list(inputs))
    if (!is.null(cfg$extra_body$dimensions)) body$dimensions <- cfg$extra_body$dimensions
    url <- url_join(cfg$base_url, spec$embed_path)
    body <- merge_extra_body(body, cfg$extra_body[setdiff(names(cfg$extra_body), "dimensions")])
  }
  req <- httr2::request(url)
  req <- do.call(httr2::req_headers, c(list(req), request_headers(cfg)))
  req <- httr2::req_body_json(req, body, auto_unbox = TRUE, null = "null", na = "null")
  finalize_request(req, cfg)
}

# Execution -----------------------------------------------------------------

retryable_status <- function(status) {
  if (is.na(status)) return(TRUE)
  status %in% c(408L, 409L, 425L, 429L, 500L, 502L, 503L, 504L, 520L, 522L, 524L)
}

http_status_text <- function(status) {
  status <- as.integer(status)
  known <- c(
    `400` = "Bad Request", `401` = "Unauthorized", `402` = "Payment Required",
    `403` = "Forbidden", `404` = "Not Found", `408` = "Request Timeout",
    `409` = "Conflict", `413` = "Payload Too Large", `422` = "Unprocessable Entity",
    `425` = "Too Early", `429` = "Too Many Requests",
    `500` = "Internal Server Error", `502` = "Bad Gateway",
    `503` = "Service Unavailable", `504` = "Gateway Timeout"
  )
  nm <- as.character(status)
  if (nm %in% names(known)) known[[nm]] else "Request Failed"
}

status_error_message <- function(status, body_text, body, style = "openai") {
  info <- body_error_info(body, style)
  msg <- info$message %||% ""
  if (!nzchar(msg)) msg <- truncate_text(body_text, 300)
  if (!nzchar(msg)) msg <- http_status_text(status)
  if (!is.null(status) && !is.na(status) && status >= 300L) {
    sprintf("HTTP %d: %s", as.integer(status), msg)
  } else {
    msg
  }
}

retry_after_seconds <- function(err) {
  if (!is.null(err$resp)) {
    val <- tryCatch(httr2::resp_header(err$resp, "retry-after"), error = function(e) NULL)
    if (!is.null(val)) {
      num <- suppressWarnings(as.numeric(val))
      if (!is.na(num)) return(num)
    }
  }
  NULL
}

# Perform requests in waves, retrying retryable failures. Returns a record per
# request with resp/status/error/attempts. Supports either pre-built `reqs` or
# a lazy `req_builder(index)` over `n` items.
perform_requests <- function(reqs = NULL, cfg, progress = TRUE,
                             total = if (is.null(reqs)) 0L else length(reqs),
                             abort_on_auth = TRUE, on_finish = NULL,
                             req_builder = NULL, n = length(reqs),
                             stop_fast = FALSE) {
  recs <- vector("list", n)
  for (i in seq_len(n)) {
    recs[[i]] <- list(resp = NULL, status = NA_integer_, error = NULL,
                      attempts = 0L, body_text = "", finished = FALSE)
  }
  pending <- seq_len(n)
  attempt <- 1L
  max_attempts <- cfg$retries + 1L
  has_rpm <- !is.null(cfg$rpm) && is.finite(cfg$rpm) && cfg$rpm > 0
  wave_size <- if (has_rpm || isTRUE(stop_fast)) {
    max(1L, as.integer(cfg$max_active))
  } else {
    max(as.integer(cfg$max_active) * 4L, 100L)
  }

  pb <- NULL
  if (isTRUE(progress) && n > 0) {
    pb <- cli::cli_progress_bar(
      name = "LLM requests",
      total = total,
      format = "{cli::pb_name} {cli::pb_bar} {cli::pb_current}/{cli::pb_total} ETA {cli::pb_eta} {cli::pb_status}",
      clear = FALSE,
      auto_terminate = FALSE
    )
    on.exit(try(cli::cli_progress_done(id = pb), silent = TRUE), add = TRUE)
  }

  while (length(pending) > 0L && attempt <= max_attempts) {
    groups <- split(pending, (seq_along(pending) - 1L) %/% wave_size)
    waits <- numeric(0)
    for (g_idx in seq_along(groups)) {
      group <- groups[[g_idx]]
      t0 <- Sys.time()
      group_reqs <- if (!is.null(req_builder)) {
        lapply(group, req_builder)
      } else {
        reqs[group]
      }
      resps <- httr2::req_perform_parallel(
        group_reqs, on_error = "continue", progress = FALSE,
        max_active = cfg$max_active
      )
      newly_finished <- integer()
      for (j in seq_along(group)) {
        idx <- group[[j]]
        res <- resps[[j]]
        recs[[idx]]$attempts <- recs[[idx]]$attempts + 1L
        if (resp_is_response(res)) {
          status <- httr2::resp_status(res)
          body_text <- tryCatch(httr2::resp_body_string(res), error = function(e) "")
          recs[[idx]]$resp <- res
          recs[[idx]]$status <- status
          recs[[idx]]$body_text <- body_text
          body <- tryCatch(jsonlite::fromJSON(body_text, simplifyVector = FALSE),
                           error = function(e) NULL)
          info <- body_error_info(body, cfg$spec$error_style)
          ok <- status >= 200L && status < 300L && is.null(info)
          if (ok) {
            recs[[idx]]$error <- NULL
            recs[[idx]]$finished <- TRUE
            newly_finished <- c(newly_finished, idx)
          } else {
            recs[[idx]]$error <- status_error_message(
              status, body_text, body, style = cfg$spec$error_style
            )
            recs[[idx]]$finished <- !retryable_status(status) || attempt >= max_attempts
            if (recs[[idx]]$finished) newly_finished <- c(newly_finished, idx)
            waits <- c(waits, retry_after_seconds(list(resp = res)) %||% NA_real_)
            if (abort_on_auth && status == 401L) {
              cli::cli_abort(c(
                "Authentication failed (HTTP 401) for provider {.val {cfg$provider}}.",
                "i" = "Check the API key environment variables: {.val {cfg$spec$api_key_env}}.",
                "i" = "Response: {truncate_text(recs[[idx]]$error, 300)}"
              ))
            }
          }
        } else {
          status <- res$status %||% NA_integer_
          body_text <- resp_body_text_any(res)
          recs[[idx]]$status <- if (is.null(status)) NA_integer_ else as.integer(status)
          recs[[idx]]$body_text <- body_text
          net_msg <- as.character(conditionMessage(res))
          recs[[idx]]$error <- if (is.na(recs[[idx]]$status)) {
            net_msg
          } else {
            status_error_message(
              recs[[idx]]$status, body_text,
              tryCatch(jsonlite::fromJSON(body_text, simplifyVector = FALSE),
                       error = function(e) NULL),
              style = cfg$spec$error_style
            )
          }
          recs[[idx]]$finished <- !retryable_status(recs[[idx]]$status) ||
            attempt >= max_attempts
          if (recs[[idx]]$finished) newly_finished <- c(newly_finished, idx)
          if (abort_on_auth && identical(recs[[idx]]$status, 401L)) {
            cli::cli_abort(c(
              "Authentication failed (HTTP 401) for provider {.val {cfg$provider}}.",
              "i" = "Check the API key environment variables: {.val {cfg$spec$api_key_env}}."
            ))
          }
        }
      }
      if (!is.null(pb) && length(newly_finished)) {
        try(cli::cli_progress_update(id = pb, inc = length(newly_finished)), silent = TRUE)
      }
      if (!is.null(on_finish) && length(newly_finished)) {
        on_finish(newly_finished, recs[newly_finished])
      }
      has_more_work <- g_idx < length(groups) ||
        (attempt < max_attempts && any(!vapply(recs, function(r) r$finished, logical(1))))
      if (has_more_work && !is.null(cfg$rpm) && is.finite(cfg$rpm) && cfg$rpm > 0) {
        elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
        target <- length(group) * 60 / cfg$rpm
        sleep_seconds(target - elapsed)
      }
    }
    pending <- which(!vapply(recs, function(r) r$finished, logical(1)))
    if (length(pending) > 0L && attempt < max_attempts) {
      ra <- if (length(waits)) suppressWarnings(max(waits, na.rm = TRUE)) else NA_real_
      if (!is.finite(ra)) ra <- NULL
      wait <- backoff_time(attempt, cfg$retry_wait, ra)
      if (!is.null(pb)) {
        try(
          cli::cli_progress_update(
            id = pb,
            status = sprintf("retrying %d request(s) in %.1fs", length(pending), wait)
          ),
          silent = TRUE
        )
      } else {
        cli::cli_alert_info("Retrying {length(pending)} request(s) in {round(wait, 1)}s")
      }
      sleep_seconds(wait)
      if (!is.null(pb)) {
        try(cli::cli_progress_update(id = pb, status = ""), silent = TRUE)
      }
      attempt <- attempt + 1L
    } else {
      pending <- integer()
    }
  }
  recs
}
