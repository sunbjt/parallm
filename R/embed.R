# Embeddings -----------------------------------------------------------------

make_embed_config <- function(config = NULL, provider = NULL, model = NULL,
                              api_key = NULL, base_url = NULL, dimensions = NULL,
                              extra_body = list(), timeout = 120, retries = 3,
                              retry_wait = c(2, 5, 10), max_active = 5,
                              rpm = NULL, proxy = NULL) {
  if (!is.null(config)) {
    if (!inherits(config, "parallm_config")) {
      cli::cli_abort("{.arg config} must be created with {.fun llm_config}.")
    }
    switching_provider <- !is.null(provider) &&
      !identical(resolve_provider_id(provider), config$provider)
    if (switching_provider) {
      id <- resolve_provider_id(provider)
      spec <- llm_provider(id)
      base <- resolve_base_url(spec, base_url)
      key <- resolve_api_key(spec, api_key, base)
      base_eb <- spec$extra_body
      base_eh <- spec$extra_headers
    } else {
      id <- config$provider
      spec <- config$spec
      base <- resolve_base_url(spec, base_url %||% config$base_url)
      key <- if (!is.null(api_key)) resolve_api_key(spec, api_key, base) else config$api_key
      base_eb <- config$extra_body
      base_eh <- config$extra_headers
    }
    proxy <- proxy %||% config$proxy %||% getOption("parallm.proxy")
  } else {
    id <- resolve_provider_id(provider)
    spec <- llm_provider(id)
    base <- resolve_base_url(spec, base_url)
    key <- resolve_api_key(spec, api_key, base)
    base_eb <- spec$extra_body
    base_eh <- spec$extra_headers
    proxy <- proxy %||% getOption("parallm.proxy")
  }
  if (!isTRUE(spec$supports$embedding)) {
    cli::cli_abort("Provider {.val {id}} does not support embeddings in this package.")
  }
  model <- model %||% spec$embed_model
  if (is.null(model)) {
    cli::cli_abort("Provider {.val {id}} has no default embedding model; supply {.arg model}.")
  }
  eb <- merge_extra_body(base_eb, extra_body)
  if (!is.null(dimensions)) eb$dimensions <- dimensions
  structure(
    list(
      provider = id, spec = spec, model = model, base_url = base,
      api_key = key, temperature = NULL, max_tokens = NULL, json = FALSE,
      schema = NULL, timeout = timeout, retries = as.integer(retries),
      retry_wait = retry_wait, max_active = as.integer(max_active), rpm = rpm,
      extra_body = eb, extra_headers = base_eh %||% list(), proxy = proxy
    ),
    class = "parallm_config"
  )
}

embed_rows <- function(ids, texts, embeddings, usage, error = NULL) {
  lapply(seq_along(ids), function(k) {
    list(
      id = ids[[k]], text = texts[[k]],
      embedding = embeddings[[k]],
      prompt_tokens = if (k == 1L) usage$prompt_tokens else 0,
      total_tokens = if (k == 1L) usage$total_tokens else 0,
      error = error
    )
  })
}

embed_error_rows <- function(ids, texts, error) {
  lapply(seq_along(ids), function(k) {
    list(id = ids[[k]], text = texts[[k]], embedding = NULL,
         prompt_tokens = 0, total_tokens = 0, error = error)
  })
}

#' Embed texts in batches
#'
#' @param x A character vector, or a data frame with a text column.
#' @param column Column name when `x` is a data frame.
#' @param config Optional configuration from [llm_config()].
#' @param provider,model,api_key,base_url Provider settings. `model` defaults
#'   to the provider's embedding model.
#' @param batch_size Texts per request (default 32, clamped to the provider
#'   limit).
#' @param max_active Maximum concurrent requests.
#' @param dimensions Optional embedding dimension (where supported).
#' @param normalize L2-normalise each embedding.
#' @param journal,cache Optional journal path / cache flag.
#' @param progress Show progress.
#' @param id Optional id vector or column name.
#' @param timeout,retries,retry_wait,rpm Request controls.
#' @param extra_body,extra_headers Extra request fields/headers.
#' @param proxy Optional proxy.
#' @return An object of class `parallm_embedding` (a tibble with an
#'   `embedding` list-column). `as.matrix()` returns the numeric matrix.
#' @export
#' @examples
#' \dontrun{
#' emb <- llm_embed(c("gradient descent", "attention"), provider = "qwen")
#' dim(as.matrix(emb))
#' }
llm_embed <- function(x, column = NULL, config = NULL, provider = NULL,
                      model = NULL, api_key = NULL, base_url = NULL,
                      batch_size = NULL, max_active = NULL, dimensions = NULL,
                      normalize = FALSE, journal = NULL, cache = NULL,
                      progress = TRUE, id = NULL, timeout = 120, retries = 3,
                      retry_wait = c(2, 5, 10), rpm = NULL,
                      extra_body = list(), extra_headers = list(),
                      proxy = NULL) {
  cfg <- make_embed_config(
    config = config, provider = provider, model = model, api_key = api_key,
    base_url = base_url, dimensions = dimensions, extra_body = extra_body,
    timeout = timeout, retries = retries, retry_wait = retry_wait,
    max_active = max_active %||% 5L, rpm = rpm, proxy = proxy
  )
  spec <- cfg$spec
  cfg$extra_headers <- utils::modifyList(cfg$extra_headers, extra_headers %||% list())
  if (is.data.frame(x)) {
    if (is.null(column)) {
      chr_cols <- names(x)[vapply(x, function(col) is.character(col) || is.factor(col),
                                  logical(1))]
      if (length(chr_cols) != 1L) {
        cli::cli_abort("Supply {.arg column} when {.arg x} has zero or several text columns.")
      }
      column <- chr_cols[[1]]
    }
    texts <- as.character(x[[column]])
    ids <- if (!is.null(id) && is.character(id) && length(id) == 1L &&
               id %in% names(x)) x[[id]] else if ("id" %in% names(x)) x$id else seq_len(nrow(x))
  } else {
    texts <- as.character(x)
    ids <- if (!is.null(id)) id else seq_along(texts)
  }
  if (!length(texts)) cli::cli_abort("{.arg x} has no texts.")
  if (anyNA(texts)) cli::cli_abort("Texts must not contain {.val NA}.")

  batch_size <- batch_size %||% min(32L, spec$embed_batch_max)
  batch_size <- max(1L, min(as.integer(batch_size), spec$embed_batch_max))

  ids <- as.character(ids)

  chunks <- split(seq_along(texts), (seq_along(texts) - 1L) %/% batch_size)
  chunk_keys <- vapply(chunks, function(idx) {
    rlang::hash(list(provider = cfg$provider, model = cfg$model,
                     base_url = cfg$base_url, texts = texts[idx],
                     extra_body = cfg$extra_body))
  }, character(1))

  entries <- journal_entries(journal)
  use_cache <- if (is.null(cache)) isTRUE(getOption("parallm.cache", FALSE)) else isTRUE(cache)
  use_journal <- !is.null(journal)
  org <- list()
  pending <- integer()
  for (k in seq_along(chunks)) {
    idx <- chunks[[k]]
    ch_ids <- ids[idx]
    ch_texts <- texts[idx]
    if (use_journal) {
      e <- entries[[chunk_keys[[k]]]]
      if (!is.null(e) && identical(as.character(e$status %||% ""), "ok") &&
          length(e$rows %||% list()) == length(idx)) {
        org[[k]] <- lapply(seq_along(idx), function(pos) {
          r <- e$rows[[pos]]
          list(id = ch_ids[[pos]],
               text = as.character(r$text),
               embedding = if (is.null(r$embedding)) NULL else as.numeric(unlist(r$embedding)),
               prompt_tokens = 0,
               total_tokens = 0,
               error = r$error)
        })
        next
      }
    }
    if (use_cache) {
      cached <- cache_get(paste0("emb-", chunk_keys[[k]]))
      if (!is.null(cached) && !is.null(cached$rows) &&
          length(cached$rows) == length(idx)) {
        org[[k]] <- lapply(seq_along(idx), function(pos) {
          r <- cached$rows[[pos]]
          list(id = ch_ids[[pos]], text = as.character(r$text),
               embedding = if (is.null(r$embedding)) NULL else as.numeric(unlist(r$embedding)),
               prompt_tokens = 0,
               total_tokens = 0,
               error = r$error)
        })
        next
      }
    }
    pending <- c(pending, k)
  }

  if (length(pending)) {
    perform_requests(
      cfg = cfg, progress = progress, total = length(pending),
      req_builder = function(j) build_embed_request(cfg, texts[chunks[[pending[[j]]]]]),
      n = length(pending),
      on_finish = function(done_j, done_recs) {
        wave_entries <- list()
        for (pos in seq_along(done_j)) {
          j <- done_j[[pos]]
          k <- pending[[j]]
          rec <- done_recs[[pos]]
          idx <- chunks[[k]]
          ch_texts <- texts[idx]
          ch_ids <- ids[idx]
          error <- NULL
          rows <- NULL
          if (!is.null(rec$error) && is.null(rec$resp)) {
            error <- rec$error
          } else {
            body <- tryCatch(jsonlite::fromJSON(rec$body_text, simplifyVector = FALSE),
                             error = function(e) NULL)
            parsed <- if (identical(cfg$spec$id, "qwen") &&
                          grepl("multimodal", cfg$model, fixed = TRUE)) {
              parse_dashscope_embedding(body)
            } else {
              parse_openai_embedding(body)
            }
            if (!isTRUE(parsed$ok) || length(parsed$embeddings) != length(idx)) {
              error <- parsed$error %||% "embedding count mismatch"
            } else {
              usage <- parsed$usage
              rows <- embed_rows(ch_ids, ch_texts, parsed$embeddings, usage)
            }
          }
          if (is.null(rows)) {
            if (!is.null(rec$status) && !is.na(rec$status) && rec$status >= 300L &&
                !is.null(error) && !grepl("^HTTP [0-9]+", error)) {
              error <- sprintf("HTTP %d: %s", as.integer(rec$status), error)
            }
            rows <- embed_error_rows(ch_ids, ch_texts,
                                     error %||% "embedding failed")
          }
          org[[k]] <<- rows
          if (use_journal) {
            wave_entries <- c(wave_entries, list(journal_entry(
              chunk_keys[[k]], ch_ids,
              status = if (is.null(error)) "ok" else "error",
              rows = rows, error = error,
              provider = cfg$provider, model = cfg$model
            )))
          }
          if (use_cache && is.null(error)) {
            cache_put(paste0("emb-", chunk_keys[[k]]), list(rows = rows))
          }
        }
        if (use_journal && length(wave_entries)) {
          journal_append_many(journal, wave_entries)
        }
      }
    )
  }

  rows <- unlist(org, recursive = FALSE)
  if (isTRUE(normalize)) {
    for (i in seq_along(rows)) {
      e <- rows[[i]]$embedding
      if (!is.null(e)) {
        nrm <- sqrt(sum(e^2))
        if (is.finite(nrm) && nrm > 0) rows[[i]]$embedding <- e / nrm
      }
    }
  }
  res <- tibble::tibble(
    id = vapply(rows, function(r) as.character(r$id), character(1)),
    text = vapply(rows, function(r) as.character(r$text), character(1)),
    embedding = lapply(rows, function(r) r$embedding),
    prompt_tokens = vapply(rows, function(r) as.numeric(r$prompt_tokens %||% 0), numeric(1)),
    total_tokens = vapply(rows, function(r) as.numeric(r$total_tokens %||% 0), numeric(1)),
    error = vapply(rows, function(r) as.character(r$error %||% NA_character_),
                   character(1))
  )
  class(res) <- c("parallm_embedding", class(res))
  attr(res, "provider") <- cfg$provider
  attr(res, "model") <- cfg$model
  attr(res, "usage") <- list(
    prompt_tokens = sum(res$prompt_tokens),
    total_tokens = sum(res$total_tokens)
  )
  if (isTRUE(progress)) {
    cli::cli_alert_success("Embeddings ready: {nrow(res)} item(s), {sum(!is.na(res$error))} failure(s).")
  }
  res
}

#' @export
as.matrix.parallm_embedding <- function(x, ...) {
  dims <- vapply(x$embedding, function(e) if (is.null(e)) NA_integer_ else length(e),
                 integer(1))
  d <- stats::na.omit(dims)
  if (!length(d)) {
    return(matrix(numeric(), nrow = nrow(x), ncol = 0,
                  dimnames = list(x$id, NULL)))
  }
  max_d <- max(d)
  mat <- matrix(NA_real_, nrow = nrow(x), ncol = max_d,
                dimnames = list(make.unique(as.character(x$id)),
                                paste0("d", seq_len(max_d))))
  for (i in seq_len(nrow(x))) {
    e <- x$embedding[[i]]
    if (!is.null(e)) mat[i, seq_along(e)] <- e
  }
  mat
}

#' @export
print.parallm_embedding <- function(x, ...) {
  dims <- vapply(x$embedding, function(e) if (is.null(e)) NA_integer_ else length(e),
                 integer(1))
  d <- unique(stats::na.omit(dims))
  cli::cli_text("<parallm_embedding> {nrow(x)} item(s), dimension {if (length(d)) d[[1]] else NA}, {sum(!is.na(x$error))} failure(s)")
  invisible(x)
}
