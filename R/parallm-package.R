#' parallm: Parallel Batch Calls to Large Language Model APIs
#'
#' A unified interface for calling large language model APIs, with first-class
#' support for Chinese providers and high-throughput batch workflows.
#'
#' @section Provider configuration:
#' API keys are read from environment variables. See [llm_providers()] for the
#' list of built-in providers and the environment variables each accepts.
#'
#' @section Global options:
#' * `parallm.provider`: default provider id used when `provider` is omitted;
#'   there is no hard-coded default.
#' * `parallm.key.<provider>`: API key for a provider.
#' * `parallm.base_url.<provider>`: base URL override for a provider.
#' * `parallm.proxy`: HTTP proxy passed to [httr2::req_proxy()].
#' * `parallm.cache`: default for the `cache` argument (default `FALSE`).
#'
#' @keywords internal
#' @importFrom tibble as_tibble
"_PACKAGE"

NULL
