# Request keys, journals and cache ------------------------------------------

make_request_key <- function(cfg, msgs) {
  rlang::hash(list(
    provider = cfg$provider,
    model = cfg$model,
    base_url = cfg$base_url,
    adapter = cfg$spec$adapter,
    messages = msgs,
    images = message_image_hashes(msgs),
    temperature = cfg$temperature,
    max_tokens = cfg$max_tokens,
    json = isTRUE(cfg$json),
    schema = cfg$schema,
    extra_body = cfg$extra_body
  ))
}

cache_dir <- function() {
  dir <- getOption("parallm.cache_dir", tools::R_user_dir("parallm", "cache"))
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

cache_path <- function(key) {
  file.path(cache_dir(), paste0(key, ".json.gz"))
}

cache_get <- function(key) {
  path <- cache_path(key)
  if (!file.exists(path)) return(NULL)
  txt <- tryCatch({
    con <- gzfile(path, "r", encoding = "UTF-8")
    on.exit(close(con), add = TRUE)
    paste(readLines(con, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  }, error = function(e) NULL)
  if (is.null(txt)) return(NULL)
  tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
}

cache_put <- function(key, value) {
  path <- cache_path(key)
  tmp <- paste0(path, ".tmp")
  ok <- FALSE
  tryCatch({
    con <- gzfile(tmp, "w", encoding = "UTF-8")
    tryCatch({
      writeLines(
        jsonlite::toJSON(value, auto_unbox = TRUE, null = "null", na = "null", digits = 12),
        con, useBytes = TRUE
      )
    }, finally = close(con))
    ok <- file.rename(tmp, path)
  }, error = function(e) {
    if (file.exists(tmp)) unlink(tmp)
    stop(e)
  })
  if (!ok && file.exists(tmp)) unlink(tmp)
  invisible(path)
}

# Journal -------------------------------------------------------------------

journal_entry <- function(key, ids, status, rows = NULL, error = NULL,
                          provider = NULL, model = NULL) {
  list(
    key = key,
    ids = unname(as.list(ids)),
    status = status,
    provider = provider,
    model = model,
    rows = rows,
    error = error,
    ts = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  )
}

journal_append_many <- function(path, entries) {
  if (is.null(path) || !length(entries)) return(invisible(NULL))
  dir <- dirname(path)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  lines <- vapply(entries, function(entry) {
    as.character(jsonlite::toJSON(entry, auto_unbox = TRUE, null = "null",
                                  na = "null", digits = 12))
  }, character(1))
  con <- file(path, open = "a", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  writeLines(lines, con, useBytes = TRUE)
  flush(con)
  invisible(path)
}

journal_append <- function(path, entry) {
  journal_append_many(path, list(entry))
}

journal_entries <- function(path) {
  if (is.null(path) || !file.exists(path)) return(list())
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(trimws(lines))]
  entries <- lapply(lines, function(line) {
    tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
  })
  entries <- Filter(function(e) !is.null(e) && !is.null(e$key), entries)
  # Last write wins, matching append-only semantics.
  keys <- vapply(entries, function(e) as.character(e$key), character(1))
  entries <- entries[!duplicated(keys, fromLast = TRUE)]
  names(entries) <- vapply(entries, function(e) as.character(e$key), character(1))
  entries
}

#' Read a journal
#'
#' Journals are append-only JSONL files written by [llm_batch()] and
#' [llm_embed()]. This function deduplicates by request key (last write wins) and
#' returns one row per request.
#'
#' @param path Journal path.
#' @return A tibble with `key`, `ids` (list), `status`, `provider`, `model`,
#'   `error`, `n_rows`, `ts`.
#' @export
llm_journal <- function(path) {
  entries <- journal_entries(path)
  if (!length(entries)) {
    return(tibble::tibble(
      key = character(), ids = list(), status = character(),
      provider = character(), model = character(), error = character(),
      n_rows = integer(), ts = character()
    ))
  }
  rows <- lapply(entries, function(e) {
    tibble::tibble(
      key = as.character(e$key),
      ids = list(unlist(e$ids %||% list())),
      status = as.character(e$status %||% NA_character_),
      provider = as.character(e$provider %||% NA_character_),
      model = as.character(e$model %||% NA_character_),
      error = as.character(e$error %||% NA_character_),
      n_rows = length(e$rows %||% list()),
      ts = as.character(e$ts %||% NA_character_)
    )
  })
  do.call(rbind, rows)
}

#' Compact a journal
#'
#' Rewrites the journal keeping only the last entry per request key.
#'
#' @param path Journal path.
#' @param backup Write a `.bak` copy first.
#' @return Invisibly, the number of entries kept.
#' @export
llm_journal_compact <- function(path, backup = TRUE) {
  entries <- journal_entries(path)
  if (isTRUE(backup) && file.exists(path)) {
    file.copy(path, paste0(path, ".bak"), overwrite = TRUE)
  }
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  for (e in entries) {
    writeLines(jsonlite::toJSON(e, auto_unbox = TRUE, null = "null", na = "null", digits = 12),
               con, useBytes = TRUE)
  }
  invisible(length(entries))
}

# JSONL helpers --------------------------------------------------------------

row_as_json_list <- function(x, i) {
  row <- as.list(x[i, , drop = FALSE])
  for (nm in names(row)) {
    v <- row[[nm]]
    if (is.list(v) && length(v) == 1L) {
      if (is.null(v[[1]])) row[nm] <- list(NULL) else row[[nm]] <- v[[1]]
    }
  }
  row
}

#' Write a data frame as JSONL
#'
#' Writes one JSON object per row. List columns containing a single value are
#' unwrapped, so a parsed JSON column is written as nested JSON.
#'
#' @param x A data frame.
#' @param path Output path.
#' @param append Append to an existing file (default `TRUE`).
#' @return Invisibly, the number of rows written.
#' @export
llm_write_jsonl <- function(x, path, append = TRUE) {
  if (!is.data.frame(x)) cli::cli_abort("{.arg x} must be a data frame.")
  dir <- dirname(path)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  con <- file(path, open = if (append) "a" else "w", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  for (i in seq_len(nrow(x))) {
    writeLines(jsonlite::toJSON(row_as_json_list(x, i), auto_unbox = TRUE,
                                null = "null", na = "null", digits = 12),
               con, useBytes = TRUE)
  }
  flush(con)
  invisible(nrow(x))
}

#' Read a JSONL file
#'
#' Reads each line as a JSON object, skipping blank or corrupt lines.
#'
#' @param path Input path.
#' @param simplify Return a tibble instead of a list of lists.
#' @return A list of lists, or a tibble when `simplify = TRUE`.
#' @export
llm_read_jsonl <- function(path, simplify = FALSE) {
  if (!file.exists(path)) cli::cli_abort("File not found: {.path {path}}.")
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(trimws(lines))]
  out <- lapply(lines, function(line) {
    tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
  })
  out <- Filter(Negate(is.null), out)
  if (!isTRUE(simplify)) return(out)
  if (!length(out)) {
    return(tibble::tibble(text = character(), json = list()))
  }
  do.call(rbind, lapply(out, function(o) {
    tibble::tibble(
      text = as.character(o$text %||% NA_character_),
      json = list(o$json)
    )
  }))
}
