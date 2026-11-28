# Token usage ------------------------------------------------------------------

#' Extract token usage
#'
#' @param x A `parallm_response` or a batch result from [llm_batch()] /
#'   [llm_embed()].
#' @return A one-row tibble for a single response, or the usage columns of a
#'   batch result.
#' @export
llm_usage <- function(x) {
  if (inherits(x, "parallm_response")) {
    u <- x$usage %||% list()
    return(tibble::tibble(
      prompt_tokens = u$prompt_tokens %||% 0,
      completion_tokens = u$completion_tokens %||% 0,
      total_tokens = u$total_tokens %||% 0,
      cached_tokens = u$cached_tokens %||% 0,
      cache_write_tokens = u$cache_write_tokens %||% 0
    ))
  }
  if (is.data.frame(x)) {
    cols <- intersect(c("id", "prompt_tokens", "completion_tokens",
                        "total_tokens", "cached_tokens"), names(x))
    return(tibble::as_tibble(x[cols]))
  }
  cli::cli_abort("Unsupported input for {.fun llm_usage}.")
}
