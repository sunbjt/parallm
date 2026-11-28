# Parsing helpers ------------------------------------------------------------

# Remove Markdown code fences around JSON.
strip_json_fences <- function(text) {
  if (is.null(text) || length(text) == 0) return("")
  text <- trimws(paste(as.character(text), collapse = ""))
  text <- sub("^```(?:json|JSON|javascript|js)?[ \\t]*\\r?\\n", "", text, perl = TRUE)
  text <- sub("^```(?:json|JSON|javascript|js)?[ \\t]*", "", text, perl = TRUE)
  text <- sub("\\r?\\n?```[ \\t]*$", "", text, perl = TRUE)
  trimws(text)
}

# Return the first balanced {...} or [...] substring outside strings.
find_balanced_json <- function(text, opener = "{", closer = "}") {
  if (!nzchar(text)) return(NULL)
  chars <- strsplit(text, "", fixed = TRUE)[[1]]
  depth <- 0L
  in_string <- FALSE
  escaped <- FALSE
  start <- NA_integer_
  for (i in seq_along(chars)) {
    ch <- chars[[i]]
    if (escaped) {
      escaped <- FALSE
      next
    }
    if (in_string && ch == "\\") {
      escaped <- TRUE
      next
    }
    if (ch == "\"") {
      in_string <- !in_string
      next
    }
    if (in_string) next
    if (ch == opener) {
      if (depth == 0L) start <- i
      depth <- depth + 1L
    } else if (ch == closer) {
      if (depth > 0L) {
        depth <- depth - 1L
        if (depth == 0L && !is.na(start)) {
          return(paste(chars[start:i], collapse = ""))
        }
      }
    }
  }
  NULL
}

# Parse a JSON string, tolerating fences and prose around the payload.
parse_json_text <- function(text, prefer = c("any", "object", "array")) {
  prefer <- match.arg(prefer)
  cleaned <- strip_json_fences(text)
  if (!nzchar(cleaned)) {
    return(list(ok = FALSE, value = NULL, error = "empty content"))
  }
  attempt <- function(x) {
    tryCatch(
      list(ok = TRUE, value = jsonlite::fromJSON(x, simplifyVector = FALSE)),
      error = function(e) list(ok = FALSE, value = NULL, error = conditionMessage(e))
    )
  }
  res <- attempt(cleaned)
  if (res$ok) return(res)

  openers <- switch(prefer,
    object = list(c("{", "}"), c("[", "]")),
    array = list(c("[", "]"), c("{", "}")),
    list(c("{", "}"), c("[", "]"))
  )
  for (pair in openers) {
    candidate <- find_balanced_json(cleaned, pair[[1]], pair[[2]])
    if (!is.null(candidate)) {
      res <- attempt(candidate)
      if (res$ok) return(res)
    }
  }
  list(ok = FALSE, value = NULL, error = "not valid JSON")
}

# Lightweight local JSON Schema validator used after JSON parsing so prompt-only
# schema providers are checked locally as well.
validate_json_schema <- function(value, schema, path = "$") {
  if (is.null(schema) || !is.list(schema)) return(NULL)

  matches_type <- function(val, expected) {
    switch(
      expected,
      "null" = is.null(val),
      "boolean" = is.logical(val) && length(val) == 1L && !is.na(val),
      "integer" = is.numeric(val) && length(val) == 1L && is.finite(val) && val == floor(val),
      "number" = is.numeric(val) && length(val) == 1L && is.finite(val),
      "string" = is.character(val) && length(val) == 1L && !is.na(val),
      "array" = is.list(val) && is.null(names(val)),
      "object" = is.list(val) && (!length(val) || !is.null(names(val))),
      TRUE
    )
  }

  if (!is.null(schema$type)) {
    types <- as.character(unlist(schema$type))
    if (!any(vapply(types, function(t) matches_type(value, t), logical(1)))) {
      return(sprintf("%s: expected %s", path, paste(types, collapse = " | ")))
    }
  }

  if (!is.null(schema$enum)) {
    allowed <- as.list(schema$enum)
    if (!any(vapply(allowed, function(a) identical(value, a), logical(1)))) {
      return(sprintf("%s: value not in enum", path))
    }
  }

  if (!is.null(schema$anyOf) && is.list(schema$anyOf)) {
    ok_any <- any(vapply(schema$anyOf, function(sub) is.null(validate_json_schema(value, sub, path)), logical(1)))
    if (!ok_any) return(sprintf("%s: failed anyOf constraint", path))
  }
  if (!is.null(schema$oneOf) && is.list(schema$oneOf)) {
    n_ok <- sum(vapply(schema$oneOf, function(sub) is.null(validate_json_schema(value, sub, path)), logical(1)))
    if (n_ok != 1L) return(sprintf("%s: failed oneOf constraint", path))
  }
  if (!is.null(schema$allOf) && is.list(schema$allOf)) {
    for (sub in schema$allOf) {
      err <- validate_json_schema(value, sub, path)
      if (!is.null(err)) return(err)
    }
  }

  if (is.list(value) && (!length(value) || !is.null(names(value)))) {
    if (!is.null(schema$required)) {
      req_keys <- as.character(unlist(schema$required))
      missing_keys <- setdiff(req_keys, names(value) %||% character())
      if (length(missing_keys)) {
        return(sprintf("%s: missing required field(s) %s", path, paste(missing_keys, collapse = ", ")))
      }
    }
    if (!is.null(schema$properties) && is.list(schema$properties)) {
      for (nm in intersect(names(schema$properties), names(value) %||% character())) {
        err <- validate_json_schema(value[[nm]], schema$properties[[nm]], paste0(path, ".", nm))
        if (!is.null(err)) return(err)
      }
      if (identical(schema$additionalProperties, FALSE)) {
        extra <- setdiff(names(value) %||% character(), names(schema$properties))
        if (length(extra)) {
          return(sprintf("%s: unexpected field(s) %s", path, paste(extra, collapse = ", ")))
        }
      }
    }
  }

  if (is.list(value) && is.null(names(value))) {
    if (!is.null(schema$minItems) && length(value) < schema$minItems) {
      return(sprintf("%s: expected at least %d item(s)", path, schema$minItems))
    }
    if (!is.null(schema$maxItems) && length(value) > schema$maxItems) {
      return(sprintf("%s: expected at most %d item(s)", path, schema$maxItems))
    }
    if (!is.null(schema$items) && is.list(schema$items)) {
      for (i in seq_along(value)) {
        err <- validate_json_schema(value[[i]], schema$items, sprintf("%s[%d]", path, i - 1L))
        if (!is.null(err)) return(err)
      }
    }
  }

  if (is.character(value) && length(value) == 1L) {
    nc <- nchar(value)
    if (!is.null(schema$minLength) && nc < schema$minLength) {
      return(sprintf("%s: string shorter than %d", path, schema$minLength))
    }
    if (!is.null(schema$maxLength) && nc > schema$maxLength) {
      return(sprintf("%s: string longer than %d", path, schema$maxLength))
    }
  }

  if (is.numeric(value) && length(value) == 1L) {
    if (!is.null(schema$minimum) && value < schema$minimum) {
      return(sprintf("%s: value < minimum (%s)", path, schema$minimum))
    }
    if (!is.null(schema$maximum) && value > schema$maximum) {
      return(sprintf("%s: value > maximum (%s)", path, schema$maximum))
    }
  }

  NULL
}

# Error information from a parsed error body.
body_error_info <- function(body, style = "openai") {
  if (is.null(body) || !is.list(body)) return(NULL)
  if (identical(style, "minimax") || !is.null(body$base_resp)) {
    br <- body$base_resp
    code <- br$status_code %||% 0
    if (!is.null(code) && !identical(as.integer(code), 0L)) {
      return(list(message = br$status_msg %||% "MiniMax error", code = code))
    }
  }
  err <- body$error
  if (!is.null(err)) {
    if (is.character(err)) return(list(message = err, code = NULL))
    msg <- err$message %||% err$msg %||% err$type %||% "API error"
    return(list(message = msg, code = err$code %||% NULL))
  }
  # DashScope native style: {code, message}
  if (!is.null(body$code) && !is.null(body$message) &&
      is.null(body$choices) && !identical(as.character(body$code), "0")) {
    return(list(message = body$message, code = body$code))
  }
  if (!is.null(body$message) && is.null(body$choices) && is.null(body$data)) {
    return(list(message = body$message, code = body$code %||% NULL))
  }
  NULL
}

extract_openai_text <- function(content) {
  if (is.null(content)) return("")
  if (is.character(content)) return(paste(content, collapse = ""))
  if (!is.list(content)) return(as.character(content))
  parts <- vapply(content, function(block) {
    if (is.null(block)) return("")
    if (is.list(block)) {
      b <- block$text %||% block$content %||% ""
      if (is.list(b)) return(extract_openai_text(b))
      return(paste(as.character(b), collapse = ""))
    }
    paste(as.character(block), collapse = "")
  }, character(1))
  paste(parts[nzchar(parts)], collapse = "\n")
}

normalize_usage_openai <- function(usage) {
  usage <- usage %||% list()
  prompt <- usage$prompt_tokens %||% usage$input_tokens %||% 0L
  completion <- usage$completion_tokens %||% usage$output_tokens %||% 0L
  cached <- usage$prompt_tokens_details$cached_tokens %||%
    usage$prompt_cache_hit_tokens %||% usage$cached_tokens %||% 0L
  total <- usage$total_tokens %||% (prompt + completion)
  list(
    prompt_tokens = as.numeric(prompt),
    completion_tokens = as.numeric(completion),
    total_tokens = as.numeric(total),
    cached_tokens = as.numeric(cached),
    cache_write_tokens = 0
  )
}

normalize_usage_anthropic <- function(usage) {
  usage <- usage %||% list()
  input <- as.numeric(usage$input_tokens %||% 0)
  output <- as.numeric(usage$output_tokens %||% 0)
  cache_read <- as.numeric(usage$cache_read_input_tokens %||% 0)
  cache_write <- as.numeric(usage$cache_creation_input_tokens %||% 0)
  list(
    prompt_tokens = input + cache_read + cache_write,
    completion_tokens = output,
    total_tokens = input + cache_read + cache_write + output,
    cached_tokens = cache_read,
    cache_write_tokens = cache_write
  )
}

# Parse an OpenAI-compatible chat completion body.
parse_openai_response <- function(body, error_style = "openai",
                                  reasoning_field = "reasoning_content") {
  if (is.null(body)) {
    return(list(ok = FALSE, error = "empty response body", error_type = "parse"))
  }
  choice <- nth_choice(body$choices, 1L)
  if (is.null(choice)) {
    err <- body_error_info(body, error_style)
    return(list(
      ok = FALSE,
      error = err$message %||% "response has no choices",
      error_type = "api", error_code = err$code
    ))
  }
  message <- choice$message %||% list()
  text <- extract_openai_text(message$content)
  rf <- if (is_nonempty_string(reasoning_field)) message[[reasoning_field]] else NULL
  reasoning <- rf %||% message$reasoning_content %||% message$reasoning %||% ""
  if (is.list(reasoning)) reasoning <- extract_openai_text(reasoning)
  list(
    ok = TRUE,
    text = text,
    reasoning = as.character(reasoning %||% ""),
    finish_reason = choice$finish_reason %||% NA_character_,
    usage = normalize_usage_openai(body$usage),
    request_id = body$id %||% NA_character_,
    model = body$model %||% NA_character_,
    refusal = FALSE,
    raw_content = message$content
  )
}

# Parse an Anthropic Messages API body.
parse_anthropic_response <- function(body) {
  if (is.null(body)) {
    return(list(ok = FALSE, error = "empty response body", error_type = "parse"))
  }
  blocks <- body$content
  if (is.null(blocks)) {
    err <- body_error_info(body, "anthropic")
    return(list(ok = FALSE, error = err$message %||% "response has no content",
                error_type = "api", error_code = err$code))
  }
  if (is.character(blocks)) {
    return(list(
      ok = TRUE, text = paste(blocks, collapse = ""), reasoning = "",
      finish_reason = body$stop_reason %||% NA_character_,
      usage = normalize_usage_anthropic(body$usage),
      request_id = body$id %||% NA_character_, model = body$model %||% NA_character_,
      refusal = identical(body$stop_reason, "refusal"), raw_content = blocks
    ))
  }
  if (!is.list(blocks)) blocks <- list(blocks)
  is_type <- function(x, type) is.list(x) && identical(x$type, type)
  text <- paste(vapply(Filter(function(b) is_type(b, "text"), blocks),
                       function(b) as.character(b$text %||% ""), character(1)),
                collapse = "")
  thinking <- paste(vapply(Filter(function(b) is_type(b, "thinking"), blocks),
                           function(b) as.character(b$thinking %||% ""), character(1)),
                    collapse = "\n")
  stop_reason <- body$stop_reason %||% NA_character_
  refusal <- identical(stop_reason, "refusal")
  list(
    ok = TRUE,
    text = text,
    reasoning = thinking,
    finish_reason = stop_reason,
    usage = normalize_usage_anthropic(body$usage),
    request_id = body$id %||% NA_character_,
    model = body$model %||% NA_character_,
    refusal = refusal,
    stop_details = body$stop_details %||% NULL,
    raw_content = blocks
  )
}

# A single error flag for a parsed response, or NULL when it is usable.
response_error_flag <- function(parsed) {
  if (!isTRUE(parsed$ok)) return(parsed$error %||% "parse error")
  if (identical(parsed$finish_reason, "content_filter")) return("content_filter")
  if (identical(parsed$finish_reason, "length")) return("max_tokens")
  if (isTRUE(parsed$refusal)) return("refusal")
  if (!is.null(parsed$parse_issue)) {
    return(paste0("json_parse_failed: ", parsed$parse_issue))
  }
  NULL
}

nth_choice <- function(choices, i = 1L) {
  if (is.null(choices)) return(NULL)
  if (is.data.frame(choices)) {
    if (nrow(choices) < i) return(NULL)
    return(as.list(choices[i, , drop = FALSE]))
  }
  if (is.list(choices)) {
    if (length(choices) < i) return(NULL)
    return(choices[[i]])
  }
  NULL
}

# Parse OpenAI-compatible embeddings.
parse_openai_embedding <- function(body) {
  if (is.null(body)) {
    return(list(ok = FALSE, error = "empty response body"))
  }
  data <- body$data
  if (is.null(data)) {
    err <- body_error_info(body, "openai")
    return(list(ok = FALSE, error = err$message %||% "response has no data"))
  }
  if (!is.list(data)) data <- list(data)
  idx <- vapply(data, function(d) as.integer(d$index %||% 0L), integer(1))
  if (length(idx) == length(data) && !anyDuplicated(idx)) {
    data <- data[order(idx)]
  }
  embeddings <- lapply(data, function(d) as.numeric(d$embedding))
  list(
    ok = TRUE,
    embeddings = embeddings,
    usage = normalize_usage_openai(body$usage),
    model = body$model %||% NA_character_
  )
}

# Parse DashScope native text embeddings.
parse_dashscope_embedding <- function(body) {
  if (is.null(body)) {
    return(list(ok = FALSE, error = "empty response body"))
  }
  out <- body$output$embeddings
  if (is.null(out)) {
    err <- body_error_info(body, "dashscope")
    return(list(ok = FALSE, error = err$message %||% "response has no embeddings"))
  }
  if (!is.list(out)) out <- list(out)
  out <- out[order(vapply(out, function(x) as.integer(x$index %||% 0), integer(1)))]
  embeddings <- lapply(out, function(x) as.numeric(x$embedding))
  usage <- body$usage %||% list()
  list(
    ok = TRUE,
    embeddings = embeddings,
    usage = list(
      prompt_tokens = as.numeric(usage$total_tokens %||% 0),
      completion_tokens = 0,
      total_tokens = as.numeric(usage$total_tokens %||% 0),
      cached_tokens = 0,
      cache_write_tokens = 0
    ),
    model = body$model %||% NA_character_
  )
}
