# Batch engine ---------------------------------------------------------------

# Resolve per-row images.
row_images <- function(images, df, n) {
  if (is.null(images)) return(rep(list(NULL), n))
  if (is.character(images) && length(images) == 1L && images %in% names(df)) {
    col <- df[[images]]
    if (is.list(col) && length(col) == n) {
      return(lapply(col, function(v) {
        if (is.null(v) || (is.character(v) && all(is.na(v) | !nzchar(v)))) NULL else v
      }))
    }
    if (is.character(col) && length(col) == n) {
      return(lapply(col, function(v) if (is.na(v) || !nzchar(v)) NULL else v))
    }
    images <- col
  }
  if (inherits(images, "parallm_image")) {
    return(rep(list(list(images)), n))
  }
  if (is.character(images) && length(images) == n) {
    return(lapply(images, function(v) if (is.na(v) || !nzchar(v)) NULL else v))
  }
  if (is.list(images) && length(images) == n) {
    return(lapply(images, function(v) {
      if (is.null(v) || (is.character(v) && all(is.na(v) | !nzchar(v)))) NULL else v
    }))
  }
  if (n == 1L && (is.character(images) || is.list(images))) {
    return(list(images))
  }
  if (is.character(images) && length(images) == 1L &&
      (is_url(images) || file.exists(images))) {
    return(rep(list(images), n))
  }
  if (is.list(images) && length(images) > 0L &&
      all(vapply(images, function(x) is.character(x) || inherits(x, "parallm_image"),
                 logical(1)))) {
    return(rep(list(images), n))
  }
  cli::cli_abort("{.arg images} must be NULL, a column name, or one value per row.")
}

# Build one chunk of rows (map mode is simply batch_size = 1).
build_chunk <- function(df, idx, prompt, system, images, cfg, batch_size,
                        pack_collapse, pack_key, pack_instruction, caller) {
  chunk_df <- df[idx, , drop = FALSE]
  ids <- chunk_df$.parallm_id
  if (batch_size == 1L) {
    prompt_text <- if (is.null(prompt)) {
      if (!".x" %in% names(chunk_df)) {
        cli::cli_abort("Supply {.arg prompt} when {.arg x} is a data frame.")
      }
      as.character(chunk_df$.x)
    } else if (is.function(prompt)) {
      as.character(prompt(chunk_df, idx[[1]]))
    } else {
      as.character(glue::glue_data(chunk_df, prompt, .envir = caller))
    }
    msgs <- normalize_messages(prompt_text, system, NULL,
                               images = images[[idx[[1]]]] %||% NULL)
    return(list(
      rows = idx, ids = ids, messages = msgs, key = make_request_key(cfg, msgs),
      pack = FALSE
    ))
  }

  has_img <- any(vapply(images[idx], function(x) !is.null(x) && length(x) > 0,
                        logical(1)))
  if (has_img) {
    cli::cli_abort("Pack mode ({.arg batch_size} > 1) does not support images; use {.code batch_size = 1}.")
  }

  if (is.null(prompt)) {
    if (!".x" %in% names(chunk_df)) {
      cli::cli_abort("Supply {.arg prompt} when {.arg x} is a data frame.")
    }
    prompt_text <- paste(as.character(chunk_df$.x), collapse = pack_collapse)
  } else if (is.function(prompt)) {
    fmls <- names(formals(prompt))
    prompt_text <- if (length(fmls) >= 2) {
      as.character(prompt(chunk_df, idx[[1]]))
    } else {
      as.character(prompt(chunk_df))
    }
  } else if (is.character(prompt) && length(prompt) == 1L) {
    per_row <- as.character(glue::glue_data(chunk_df, prompt, .envir = caller))
    prompt_text <- paste(per_row, collapse = pack_collapse)
  } else {
    cli::cli_abort("{.arg prompt} must be a string template or a function.")
  }

  sys <- system
  if (isTRUE(pack_instruction)) {
    instruction <- paste0(
      "Return a JSON array with exactly ", nrow(chunk_df),
      " objects, one for each input item, in the same order. ",
      if (!is.null(pack_key)) {
        paste0("Each object must contain the field \"", pack_key,
               "\" copied from the input item. ")
      },
      "Do not add prose or code fences."
    )
    sys <- if (is.null(sys)) instruction else paste(sys, instruction, sep = "\n\n")
  }
  msgs <- normalize_messages(prompt_text, sys, NULL, NULL)
  list(
    rows = idx, ids = ids, messages = msgs,
    key = make_request_key(cfg, msgs), pack = TRUE,
    chunk_df = chunk_df, pack_key = pack_key
  )
}

# A single output row (all fields are scalars; `json` is the JSON value).
make_row <- function(id, cfg, parsed = NULL, rec = NULL, error = NULL,
                     json_value = NULL, text = NULL, usage = NULL) {
  usage <- usage %||% list(prompt_tokens = 0, completion_tokens = 0,
                           total_tokens = 0, cached_tokens = 0,
                           cache_write_tokens = 0)
  list(
    id = id,
    provider = cfg$provider,
    model = cfg$model,
    text = text %||% (parsed$text %||% NA_character_),
    json = json_value,
    reasoning = parsed$reasoning %||% NA_character_,
    prompt_tokens = usage$prompt_tokens %||% 0,
    completion_tokens = usage$completion_tokens %||% 0,
    total_tokens = usage$total_tokens %||% 0,
    cached_tokens = usage$cached_tokens %||% 0,
    finish_reason = parsed$finish_reason %||% NA_character_,
    http_status = rec$status %||% NA_integer_,
    elapsed = NA_real_,
    attempts = rec$attempts %||% 0L,
    error = error
  )
}

error_rows <- function(ids, cfg, rec, error) {
  lapply(ids, function(id) {
    make_row(id, cfg, rec = rec, error = error)
  })
}

# Convert parsed response + record into rows.
rows_from_map <- function(chunk, rec, cfg, json_prefer,
                          schema = resolve_schema(cfg$schema)) {
  if (!is.null(rec$error) && is.null(rec$resp)) {
    return(error_rows(chunk$ids, cfg, rec, rec$error))
  }
  parsed <- parse_response_body(rec, cfg, json_prefer = json_prefer)
  if (!isTRUE(parsed$ok)) {
    return(error_rows(chunk$ids, cfg, rec, parsed$error %||% "parse error"))
  }
  parsed <- apply_json_parsing(parsed, cfg, json_prefer, schema = schema)
  usage <- parsed$usage
  error <- response_error_flag(parsed)
  if (!is.null(error) && !is.null(rec$status) && !is.na(rec$status) &&
      rec$status >= 300L && !grepl("^HTTP [0-9]+", error)) {
    error <- sprintf("HTTP %d: %s", as.integer(rec$status), error)
  }
  list(make_row(
    chunk$ids[[1]], cfg, parsed = parsed, rec = rec, error = error,
    json_value = parsed$json, usage = usage
  ))
}

.extract_pack_items <- function(json_value) {
  if (is.null(json_value)) return(NULL)
  if (is.list(json_value) && !is.null(names(json_value))) {
    for (nm in c("items", "results", "data", "output")) {
      if (is.list(json_value[[nm]]) && length(json_value[[nm]])) {
        return(json_value[[nm]])
      }
    }
  }
  if (!is.list(json_value) || !length(json_value)) return(NULL)
  is_item <- vapply(json_value, function(x) {
    is.list(x) || (is.atomic(x) && length(x) == 1L)
  }, logical(1))
  if (all(is_item)) return(json_value)
  NULL
}

.item_text <- function(item) {
  if (!is.list(item)) return(as.character(item))
  for (nm in c("text", "explanation", "content", "answer", "translation")) {
    if (is_nonempty_string(item[[nm]] %||% NULL)) return(as.character(item[[nm]]))
  }
  jsonlite::toJSON(item, auto_unbox = TRUE, null = "null", na = "null", digits = 12)
}

rows_from_pack <- function(chunk, rec, cfg, schema = NULL) {
  ids <- chunk$ids
  if (!is.null(rec$error) && is.null(rec$resp)) {
    return(error_rows(ids, cfg, rec, rec$error))
  }
  parsed <- parse_response_body(rec, cfg, json_prefer = "array")
  if (!isTRUE(parsed$ok)) {
    return(error_rows(ids, cfg, rec, parsed$error %||% "parse error"))
  }
  parsed <- apply_json_parsing(parsed, cfg, "array", schema = schema)
  items <- .extract_pack_items(parsed$json)
  # Accept an object keyed by task id: {"a": {...}, "b": {...}}
  if (is.null(items) && is.list(parsed$json) && !is.null(names(parsed$json)) &&
      all(as.character(ids) %in% names(parsed$json))) {
    items <- unname(parsed$json[as.character(ids)])
  }
  if (is.null(items) || length(items) != length(ids)) {
    msg <- if (is.null(parsed$json)) {
      paste0("json_parse_failed: ", parsed$parse_issue %||% "no JSON array")
    } else {
      sprintf("expected %d JSON items, got %d", length(ids), length(items %||% list()))
    }
    return(error_rows(ids, cfg, rec, msg))
  }

  key_field <- chunk$pack_key
  expected_keys <- if (!is.null(key_field) && !is.null(chunk$chunk_df) &&
                       key_field %in% names(chunk$chunk_df)) {
    as.character(chunk$chunk_df[[key_field]])
  } else {
    as.character(ids)
  }
  item_keys <- vapply(items, function(it) {
    if (!is.list(it)) return(NA_character_)
    val <- if (!is.null(key_field)) it[[key_field]] else it$id %||% NULL
    if (is.null(val)) NA_character_ else as.character(val)
  }, character(1))

  mapping <- if (!anyNA(item_keys) && all(expected_keys %in% item_keys)) {
    match(expected_keys, item_keys)
  } else if (length(items) == length(ids)) {
    if (!all(is.na(item_keys))) {
      warn_once(paste0("pack-pos:", chunk$key),
                "Could not match response items by key; matching by position.")
    }
    seq_along(ids)
  } else {
    return(error_rows(ids, cfg, rec, "could not match JSON response items to inputs"))
  }

  usage <- parsed$usage
  rows <- lapply(seq_along(ids), function(k) {
    it <- items[[mapping[[k]]]]
    make_row(
      ids[[k]], cfg, parsed = parsed, rec = rec,
      json_value = it, text = .item_text(it),
      usage = if (k == 1L) usage else list(prompt_tokens = 0,
                                           completion_tokens = 0,
                                           total_tokens = 0,
                                           cached_tokens = 0,
                                           cache_write_tokens = 0)
    )
  })
  rows
}

# Rebuild rows from a journal/cache entry.
rows_from_entry <- function(entry, ids, cfg) {
  rows <- entry$rows
  if (is.null(rows) || !length(rows)) return(NULL)
  # Rows are stored as JSON lists; re-add missing fields.
  num <- function(x, default = 0) {
    v <- suppressWarnings(as.numeric(x))
    if (length(v) == 0L || is.na(v)) default else v
  }
  int <- function(x, default = NA_integer_) {
    v <- suppressWarnings(as.integer(x))
    if (length(v) == 0L || is.na(v)) default else v
  }
  out <- lapply(rows, function(r) {
    list(
      id = r$id,
      provider = r$provider %||% cfg$provider,
      model = r$model %||% cfg$model,
      text = r$text %||% NA_character_,
      json = r$json,
      reasoning = r$reasoning %||% NA_character_,
      # Restored rows carry no current-run usage; historical usage stays in the
      # journal/cache entry for audit.
      prompt_tokens = 0,
      completion_tokens = 0,
      total_tokens = 0,
      cached_tokens = 0,
      finish_reason = r$finish_reason %||% NA_character_,
      http_status = int(r$http_status, NA_integer_),
      elapsed = num(r$elapsed, NA_real_),
      attempts = int(r$attempts, 0L),
      error = r$error
    )
  })
  if (length(out) != length(ids)) return(NULL)
  # Order by ids where possible, and keep current caller ids.
  if (length(ids) > 1L && all(vapply(out, function(r) !is.null(r$id), logical(1)))) {
    pos <- match(as.character(ids), vapply(out, function(r) as.character(r$id),
                                           character(1)))
    if (all(!is.na(pos))) out <- out[pos]
  }
  for (k in seq_along(ids)) {
    out[[k]]$id <- ids[[k]]
  }
  out
}

assemble_batch <- function(rows, cfg, started_at, finished_at, journal,
                           cache_used, flatten_json) {
  n <- length(rows)
  res <- tibble::tibble(
    id = vapply(rows, function(r) as.character(r$id %||% NA), character(1)),
    provider = vapply(rows, function(r) as.character(r$provider), character(1)),
    model = vapply(rows, function(r) as.character(r$model), character(1)),
    text = vapply(rows, function(r) as.character(r$text %||% NA_character_),
                  character(1)),
    json = lapply(rows, function(r) r$json),
    reasoning = vapply(rows, function(r) as.character(r$reasoning %||% NA_character_),
                       character(1)),
    prompt_tokens = vapply(rows, function(r) as.numeric(r$prompt_tokens %||% 0), numeric(1)),
    completion_tokens = vapply(rows, function(r) as.numeric(r$completion_tokens %||% 0), numeric(1)),
    total_tokens = vapply(rows, function(r) as.numeric(r$total_tokens %||% 0), numeric(1)),
    cached_tokens = vapply(rows, function(r) as.numeric(r$cached_tokens %||% 0), numeric(1)),
    finish_reason = vapply(rows, function(r) as.character(r$finish_reason %||% NA_character_),
                           character(1)),
    http_status = vapply(rows, function(r) as.integer(r$http_status %||% NA_integer_),
                         integer(1)),
    elapsed = vapply(rows, function(r) as.numeric(r$elapsed %||% NA_real_), numeric(1)),
    attempts = vapply(rows, function(r) as.integer(r$attempts %||% 0L), integer(1)),
    error = vapply(rows, function(r) as.character(r$error %||% NA_character_),
                   character(1))
  )

  if (isTRUE(flatten_json)) {
    fields <- unique(unlist(lapply(rows, function(r) {
      j <- r$json
      if (!is.list(j)) return(character())
      names(j)[vapply(j, is_scalar_atomic, logical(1))]
    })))
    fields <- fields[!is.na(fields) & nzchar(fields)]
    for (f in fields) {
      if (f %in% names(res)) next
      res[[f]] <- lapply(rows, function(r) {
        j <- r$json
        if (is.list(j) && is_scalar_atomic(j[[f]] %||% NULL)) j[[f]] else NA
      }) |> unlist(recursive = FALSE, use.names = FALSE)
      if (length(res[[f]]) != n) res[[f]] <- rep(NA, n)
    }
  }

  usage_total <- list(
    prompt_tokens = sum(res$prompt_tokens),
    completion_tokens = sum(res$completion_tokens),
    total_tokens = sum(res$total_tokens),
    cached_tokens = sum(res$cached_tokens)
  )
  attr(res, "journal") <- journal
  attr(res, "cache_used") <- cache_used
  attr(res, "started_at") <- started_at
  attr(res, "finished_at") <- finished_at
  attr(res, "usage_total") <- usage_total
  attr(res, "n_failed") <- sum(!is.na(res$error))
  res
}

is_scalar_atomic <- function(x) {
  is.atomic(x) && length(x) == 1L && !is.na(x)
}

#' Batch call an LLM over many inputs
#'
#' Runs one request per input (map mode), or packs several inputs into one
#' request and splits a JSON-array response back into rows (pack mode). Requests
#' run concurrently through `httr2` curl multi handles, with explicit retries,
#' optional rate limiting, JSONL journals and caching.
#'
#' @param x A data frame, or an atomic vector of prompts.
#' @param prompt A glue template (e.g. `"Translate: {name}"`) or a function.
#'   In pack mode a function receives `(chunk_df, index)`. `NULL` uses the `.x`
#'   column for vector input.
#' @param config Optional configuration from [llm_config()].
#' @param provider,model,api_key,base_url Override provider settings.
#' @param system System prompt.
#' @param temperature,max_tokens Sampling settings.
#' @param json Ask for JSON; `NULL` inherits the configuration.
#' @param schema JSON schema.
#' @param images A column name, a vector, or a list of image paths/URLs per row.
#' @param batch_size Rows per request. `1` is map mode; `> 1` is pack mode.
#' @param pack_collapse Separator used to join rendered prompts in pack mode.
#' @param pack_key Column used to match response items; defaults to `id`.
#' @param pack_instruction Add a "return one JSON object per item" instruction.
#' @param max_active Maximum concurrent requests.
#' @param rpm Optional requests-per-minute cap (enforced per wave).
#' @param retries,retry_wait Retry policy.
#' @param journal JSONL path used to resume interrupted runs.
#' @param retry_errors Re-run items recorded as errors on resume.
#' @param cache Use the response cache (`NULL` follows `getOption("parallm.cache")`).
#' @param flatten_json Spread scalar JSON fields into columns.
#' @param on_error `"continue"` (default) or `"stop"` after errors.
#' @param progress Show a progress bar.
#' @param id Optional id column name or vector.
#' @param timeout Request timeout in seconds.
#' @param json_retries Number of repair retries when JSON parsing or schema
#'   validation fails (default `0`).
#' @param extra_body,extra_headers Extra request fields/headers.
#' @param proxy Optional proxy; see [httr2::req_proxy()].
#' @param bind Bind original input columns onto the returned tibble (default
#'   `FALSE`).
#' @param dry_run Build prompts and request bodies without making API calls
#'   (default `FALSE`).
#' @param ... Reserved for future use.
#' @return A tibble with one row per input: `id`, `text`, parsed `json`,
#'   token usage, status, attempts and `error` (or a preview tibble when
#'   `dry_run = TRUE`).
#' @export
#' @examples
#' \dontrun{
#' df <- data.frame(id = 1:3, name = c("PageRank", "BERT", "LoRA"))
#' llm_batch(df, prompt = "Explain {name} in one sentence.",
#'           provider = "qwen", max_active = 3)
#' }
llm_batch <- function(x, prompt = NULL, config = NULL,
                      provider = NULL, model = NULL, api_key = NULL,
                      base_url = NULL, system = NULL, temperature = NULL,
                      max_tokens = NULL, json = NULL, schema = NULL,
                      images = NULL, batch_size = 1, pack_collapse = "\n",
                      pack_key = NULL, pack_instruction = TRUE,
                      max_active = NULL, rpm = NULL, retries = NULL,
                      retry_wait = NULL, journal = NULL, retry_errors = TRUE,
                      cache = NULL, flatten_json = FALSE,
                      on_error = c("continue", "stop"), progress = TRUE,
                      id = NULL, timeout = NULL, json_retries = NULL,
                      extra_body = list(), extra_headers = list(),
                      proxy = NULL, bind = FALSE, dry_run = FALSE, ...) {
  on_error <- match.arg(on_error)
  caller <- parent.frame()
  batch_size <- as.integer(batch_size)
  if (is.na(batch_size) || batch_size < 1L) {
    cli::cli_abort("{.arg batch_size} must be a positive integer.")
  }
  started_at <- Sys.time()

  cfg <- resolve_call_config(
    config = config, provider = provider, model = model, api_key = api_key,
    base_url = base_url, temperature = temperature, max_tokens = max_tokens,
    json = json, schema = schema, timeout = timeout, retries = retries,
    retry_wait = retry_wait, json_retries = json_retries,
    max_active = max_active, rpm = rpm,
    extra_body = extra_body, extra_headers = extra_headers, proxy = proxy
  )
  sch <- resolve_schema(cfg$schema)
  if (!isTRUE(cfg$json) && !is.null(sch)) cfg$json <- TRUE
  if (batch_size > 1L) cfg$json <- TRUE

  df <- if (is.data.frame(x)) {
    as.data.frame(x, stringsAsFactors = FALSE)
  } else {
    data.frame(.x = as.character(x), stringsAsFactors = FALSE)
  }
  n <- nrow(df)
  if (n == 0L) cli::cli_abort("{.arg x} has no rows.")

  ids <- if (!is.null(id)) {
    if (is.character(id) && length(id) == 1L && id %in% names(df)) {
      df[[id]]
    } else if (length(id) == n) {
      id
    } else {
      cli::cli_abort("{.arg id} must be a column name or one value per row.")
    }
  } else if ("id" %in% names(df)) {
    df$id
  } else {
    seq_len(n)
  }
  ids <- as.character(ids)
  df$.parallm_id <- ids
  # Make the row id available to glue templates as {id}.
  if (!"id" %in% names(df)) df$id <- ids

  imgs <- row_images(images, df, n)

  if (batch_size > 1L && is.null(pack_key) && "id" %in% names(df)) {
    pack_key <- "id"
  }

  # Chunk the input.
  chunk_indices <- split(seq_len(n),
                         (seq_len(n) - 1L) %/% batch_size)
  chunks <- lapply(seq_along(chunk_indices), function(k) {
    build_chunk(df, chunk_indices[[k]], prompt, system, imgs, cfg,
                batch_size, pack_collapse, pack_key, pack_instruction, caller)
  })

  if (isTRUE(dry_run)) {
    if (isTRUE(progress)) {
      cli::cli_alert_info("Dry run: {length(chunks)} request(s) for {n} row(s) ({cfg$provider}/{cfg$model}).")
    }
    extract_role_text <- function(msgs, role) {
      parts <- vapply(
        Filter(function(m) identical(m$role, role), msgs),
        function(m) m$text, character(1)
      )
      if (length(parts)) paste(parts, collapse = "\n") else NA_character_
    }
    return(tibble::tibble(
      chunk = seq_along(chunks),
      ids = lapply(chunks, function(c) c$ids),
      n_rows = vapply(chunks, function(c) length(c$ids), integer(1)),
      system = vapply(chunks, function(c) extract_role_text(c$messages, "system"), character(1)),
      prompt = vapply(chunks, function(c) extract_role_text(c$messages, "user"), character(1)),
      n_images = vapply(chunks, function(c) sum(vapply(c$messages, function(m) length(m$images), integer(1))), integer(1)),
      key = vapply(chunks, function(c) c$key, character(1)),
      request_body = lapply(chunks, function(c) build_chat_request(cfg, c$messages, schema = sch)$body$data)
    ))
  }

  # Journal / cache hydration.
  journal_entries_list <- journal_entries(journal)
  use_cache <- if (is.null(cache)) isTRUE(getOption("parallm.cache", FALSE)) else isTRUE(cache)
  collected <- vector("list", length(chunks))
  cache_used <- FALSE
  pending <- integer()
  for (k in seq_along(chunks)) {
    ch <- chunks[[k]]
    entry <- journal_entries_list[[ch$key]]
    if (!is.null(entry)) {
      status <- as.character(entry$status %||% "")
      restore <- identical(status, "ok") || (!retry_errors && identical(status, "error"))
      if (restore) {
        rows <- rows_from_entry(entry, ch$ids, cfg)
        if (!is.null(rows)) {
          collected[[k]] <- rows
          next
        }
        if (identical(status, "error") && !retry_errors) {
          collected[[k]] <- error_rows(ch$ids, cfg,
                                       list(status = NA_integer_, attempts = 0L),
                                       entry$error %||% "previous error")
          next
        }
      }
    }
    if (use_cache) {
      cached <- cache_get(ch$key)
      if (!is.null(cached) && !is.null(cached$rows)) {
        rows <- rows_from_entry(cached, ch$ids, cfg)
        if (!is.null(rows)) {
          collected[[k]] <- rows
          cache_used <- TRUE
          next
        }
      }
    }
    pending <- c(pending, k)
  }

  if (isTRUE(progress) && length(pending) < length(chunks)) {
    cli::cli_alert_info("Resumed: {length(chunks) - length(pending)} of {length(chunks)} request(s) already completed.")
  }

  if (length(pending)) {
    json_prefer_map <- if (!is.null(sch) && identical(sch$type, "object")) "object" else "any"
    pack_schema <- if (!is.null(sch) && identical(sch$type, "array")) sch else NULL
    max_json_retries <- cfg$json_retries %||% 0L
    json_retry_queue <- integer()

    finalize_chunk <- function(ch, rows) {
      errs <- vapply(rows, function(r) {
        if (is.null(r$error) || is.na(r$error)) NA_character_ else as.character(r$error)
      }, character(1))
      status <- if (all(is.na(errs))) "ok" else "error"
      first_err <- if (status == "error") errs[!is.na(errs)][[1]] else NULL
      entry <- journal_entry(
        ch$key, ch$ids, status = status, rows = rows,
        error = first_err, provider = cfg$provider, model = cfg$model
      )
      if (use_cache && identical(status, "ok")) {
        cache_put(ch$key, list(rows = rows, ts = as.character(Sys.time())))
      }
      list(entry = entry, status = status, first_err = first_err)
    }

    perform_requests(
      cfg = cfg, progress = progress, total = length(pending),
      req_builder = function(j) build_chat_request(cfg, chunks[[pending[[j]]]]$messages, schema = sch),
      n = length(pending),
      stop_fast = (on_error == "stop"),
      on_finish = function(done_j, done_recs) {
        wave_entries <- list()
        stop_err <- NULL
        for (pos in seq_along(done_j)) {
          j <- done_j[[pos]]
          k <- pending[[j]]
          ch <- chunks[[k]]
          rec <- done_recs[[pos]]
          rows <- if (ch$pack) {
            rows_from_pack(ch, rec, cfg, schema = pack_schema)
          } else {
            rows_from_map(ch, rec, cfg, json_prefer_map, schema = sch)
          }
          collected[[k]] <<- rows
          errs <- vapply(rows, function(r) {
            if (is.null(r$error) || is.na(r$error)) NA_character_ else as.character(r$error)
          }, character(1))
          can_json_retry <- max_json_retries > 0L && is.null(rec$error) &&
            any(!is.na(errs)) && any(grepl("^json_parse_failed:", errs[!is.na(errs)]))
          if (can_json_retry) {
            json_retry_queue <<- c(json_retry_queue, k)
            next
          }
          fin <- finalize_chunk(ch, rows)
          wave_entries <- c(wave_entries, list(fin$entry))
          if (is.null(stop_err) && on_error == "stop" && identical(fin$status, "error")) {
            stop_err <- fin$first_err
          }
        }
        if (length(wave_entries)) {
          journal_append_many(journal, wave_entries)
        }
        if (!is.null(stop_err)) {
          cli::cli_abort(c(
            "Batch stopped because a request failed ({stop_err}).",
            "i" = "Progress is journaled; re-run the same call to resume."
          ))
        }
      }
    )

    if (length(json_retry_queue) && max_json_retries > 0L) {
      retry_msgs <- lapply(json_retry_queue, function(k) chunks[[k]]$messages)
      for (j_try in seq_len(max_json_retries)) {
        if (!length(json_retry_queue)) break
        for (idx_pos in seq_along(json_retry_queue)) {
          k <- json_retry_queue[[idx_pos]]
          prev_rows <- collected[[k]]
          prev_err <- vapply(prev_rows, function(r) r$error %||% NA_character_, character(1))
          issue <- sub("^json_parse_failed: ", "", prev_err[!is.na(prev_err)][[1]])
          prev_txt <- prev_rows[[1]]$text
          repair_prompt <- sprintf(
            "Your previous output failed JSON validation (%s). Return ONLY valid JSON with no prose or Markdown code fences.",
            issue
          )
          if (!is.na(prev_txt) && nzchar(prev_txt)) {
            retry_msgs[[idx_pos]] <- c(retry_msgs[[idx_pos]], list(
              llm_message("assistant", prev_txt),
              llm_message("user", repair_prompt)
            ))
          } else {
            retry_msgs[[idx_pos]] <- c(retry_msgs[[idx_pos]], list(
              llm_message("user", repair_prompt)
            ))
          }
        }
        next_queue <- integer()
        next_msgs <- list()
        perform_requests(
          cfg = cfg, progress = FALSE, total = length(json_retry_queue),
          req_builder = function(j) build_chat_request(cfg, retry_msgs[[j]], schema = sch),
          n = length(json_retry_queue),
          on_finish = function(done_j, done_recs) {
            wave_entries <- list()
            stop_err <- NULL
            for (pos in seq_along(done_j)) {
              j <- done_j[[pos]]
              k <- json_retry_queue[[j]]
              ch <- chunks[[k]]
              rec <- done_recs[[pos]]
              prev_rows <- collected[[k]]
              new_rows <- if (ch$pack) {
                rows_from_pack(ch, rec, cfg, schema = pack_schema)
              } else {
                rows_from_map(ch, rec, cfg, json_prefer_map, schema = sch)
              }
              # Accumulate token usage & attempts from prior failed JSON attempt.
              for (fld in c("prompt_tokens", "completion_tokens", "total_tokens", "cached_tokens")) {
                new_rows[[1]][[fld]] <- (prev_rows[[1]][[fld]] %||% 0) + (new_rows[[1]][[fld]] %||% 0)
              }
              for (r_i in seq_along(new_rows)) {
                new_rows[[r_i]]$attempts <- (prev_rows[[r_i]]$attempts %||% 0L) + (new_rows[[r_i]]$attempts %||% 0L)
              }
              collected[[k]] <<- new_rows
              errs <- vapply(new_rows, function(r) {
                if (is.null(r$error) || is.na(r$error)) NA_character_ else as.character(r$error)
              }, character(1))
              still_json_err <- j_try < max_json_retries && is.null(rec$error) &&
                any(!is.na(errs)) && any(grepl("^json_parse_failed:", errs[!is.na(errs)]))
              if (still_json_err) {
                next_queue <<- c(next_queue, k)
                next_msgs <<- c(next_msgs, list(retry_msgs[[j]]))
                next
              }
              fin <- finalize_chunk(ch, new_rows)
              wave_entries <- c(wave_entries, list(fin$entry))
              if (is.null(stop_err) && on_error == "stop" && identical(fin$status, "error")) {
                stop_err <- fin$first_err
              }
            }
            if (length(wave_entries)) {
              journal_append_many(journal, wave_entries)
            }
            if (!is.null(stop_err)) {
              cli::cli_abort(c(
                "Batch stopped because a request failed ({stop_err}).",
                "i" = "Progress is journaled; re-run the same call to resume."
              ))
            }
          }
        )
        json_retry_queue <- next_queue
        retry_msgs <- next_msgs
      }
    }
  }

  rows <- unlist(collected, recursive = FALSE)
  finished_at <- Sys.time()
  res <- assemble_batch(rows, cfg, started_at, finished_at, journal,
                        cache_used, flatten_json)
  if (isTRUE(bind)) {
    attr_keys <- intersect(
      c("journal", "cache_used", "started_at", "finished_at", "usage_total", "n_failed"),
      names(attributes(res))
    )
    saved_attrs <- attributes(res)[attr_keys]
    if (is.data.frame(x)) {
      x_orig <- tibble::as_tibble(x)
      extra_cols <- setdiff(names(x_orig), names(res))
      if (length(extra_cols)) {
        res <- tibble::tibble(res[1], x_orig[extra_cols], res[-1])
      }
    } else if (!"input" %in% names(res)) {
      res <- tibble::tibble(res[1], input = as.character(x), res[-1])
    }
    for (nm in attr_keys) attr(res, nm) <- saved_attrs[[nm]]
  }
  if (isTRUE(progress)) {
    failed <- attr(res, "n_failed")
    usage <- attr(res, "usage_total")
    cli::cli_alert_success(
      "Done: {nrow(res)} row(s), {failed} failure(s), {usage$total_tokens} tokens."
    )
  }
  res
}
