# Diagnostics ---------------------------------------------------------------

#' Last request metadata
#'
#' Returns metadata (never the API key) of the most recent request built by
#' [llm_chat()] or [llm_batch()]. Useful for debugging endpoints and bodies.
#'
#' @return A list or `NULL`.
#' @export
llm_last_request <- function() {
  .parallm_env$last_request
}

#' Smoke-test a provider
#'
#' Sends a tiny chat request (and optionally an embedding request) to verify the
#' key, base URL and model. Errors are reported rather than thrown.
#'
#' @param provider Provider id. Supply it explicitly (see [llm_config()]).
#' @param model Chat model (defaults to the provider's default).
#' @param api_key Optional key.
#' @param base_url Optional base URL.
#' @param embed Also test embeddings.
#' @param timeout Timeout in seconds.
#' @param ... Passed to [llm_config()].
#' @return Invisibly, a list of results.
#' @export
#' @examples
#' \dontrun{
#' llm_test("deepseek")
#' }
llm_test <- function(provider = NULL, model = NULL, api_key = NULL,
                     base_url = NULL, embed = FALSE, timeout = 30, ...) {
  id <- resolve_provider_id(provider)
  spec <- llm_provider(id)
  resolved_url <- tryCatch(resolve_base_url(spec, base_url), error = function(e) NA_character_)
  results <- list(provider = id, model = model %||% spec$default_model)

  cfg <- tryCatch({
    k <- llm_key(id, api_key)
    results$key_source <- k$source
    llm_config(
      provider = id, model = model, api_key = k$key, base_url = base_url,
      timeout = timeout, ...
    )
  }, error = function(e) {
    results$key_error <<- conditionMessage(e)
    NULL
  })

  if (is.null(cfg)) {
    chat <- list(ok = FALSE, text = NA_character_, tokens = NA_real_,
                 error = results$key_error)
  } else {
    chat <- tryCatch({
      r <- llm_chat(
        "Reply with the single word: pong",
        config = cfg, max_tokens = 16, verbose = FALSE
      )
      list(ok = is.null(r$error), text = r$text, tokens = r$usage$total_tokens,
           error = r$error)
    }, error = function(e) {
      list(ok = FALSE, text = NA_character_, tokens = NA_real_,
           error = conditionMessage(e))
    })
  }
  results$chat <- chat

  if (isTRUE(embed)) {
    results$embed <- if (is.null(cfg)) {
      list(ok = FALSE, error = results$key_error)
    } else {
      tryCatch({
        if (!isTRUE(spec$supports$embedding)) {
          list(ok = FALSE, error = "provider does not support embeddings")
        } else {
          e <- llm_embed(c("hello", "world"), config = cfg, progress = FALSE)
          list(ok = all(is.na(e$error)), dim = length(e$embedding[[1]]),
               error = e$error[1])
        }
      }, error = function(e) {
        list(ok = FALSE, error = conditionMessage(e))
      })
    }
  }

  cli::cli_h2("parallm provider test: {id}")
  cli::cli_text("base_url: {.url {resolved_url}}")
  cli::cli_text("model:    {.val {model %||% spec$default_model}}")
  cli::cli_text("key:      {results$key_source %||% results$key_error %||% 'unknown'}")
  if (isTRUE(chat$ok)) {
    cli::cli_alert_success("chat ok ({chat$tokens} tokens)")
  } else {
    cli::cli_alert_danger("chat failed: {chat$error}")
  }
  if (isTRUE(embed)) {
    if (isTRUE(results$embed$ok)) {
      cli::cli_alert_success("embedding ok (dimension {results$embed$dim})")
    } else {
      cli::cli_alert_danger("embedding failed: {results$embed$error}")
    }
  }
  invisible(results)
}
