# Shared helpers: offline mocks, no real network in tests.

mock_response <- function(body, status = 200L,
                          headers = list(`Content-Type` = "application/json")) {
  httr2::response(
    status_code = status,
    headers = headers,
    body = charToRaw(as.character(body))
  )
}

# A chat completion body for OpenAI-compatible providers.
openai_body <- function(content = "hello", model = "test-model",
                        finish = "stop", usage = list(prompt_tokens = 10,
                                                       completion_tokens = 5,
                                                       total_tokens = 15)) {
  paste0(
    '{"id":"req_test","object":"chat.completion","model":"', model, '",',
    '"choices":[{"index":0,"message":{"role":"assistant","content":',
    jsonlite::toJSON(content, auto_unbox = TRUE), '},',
    '"finish_reason":"', finish, '"}],',
    '"usage":', jsonlite::toJSON(usage, auto_unbox = TRUE), "}"
  )
}

anthropic_body <- function(text = "hello", stop_reason = "end_turn") {
  paste0(
    '{"id":"msg_test","type":"message","model":"claude-test",',
    '"content":[{"type":"text","text":', jsonlite::toJSON(text, auto_unbox = TRUE), '}],',
    '"stop_reason":"', stop_reason, '",',
    '"usage":{"input_tokens":12,"output_tokens":4}}'
  )
}

embeddings_body <- function(n, dim = 3L, model = "test-embed") {
  items <- vapply(seq_len(n), function(i) {
    vec <- paste(seq_len(dim) * i, collapse = ",")
    sprintf('{"object":"embedding","index":%d,"embedding":[%s]}', i - 1L, vec)
  }, character(1))
  sprintf(
    '{"object":"list","model":"%s","data":[%s],"usage":{"prompt_tokens":%d,"total_tokens":%d}}',
    model, paste(items, collapse = ","), n * 2L, n * 2L
  )
}

# Install a mock for the duration of `code`.
with_mock <- function(mock, code) {
  withr::with_options(list(httr2_mock = mock), code)
}

# Mock that always returns a successful chat completion echoing the prompt.
echo_mock <- function(model = "test-model") {
  function(req) {
    body <- req$body$data
    msgs <- body$messages %||% list()
    last <- msgs[[length(msgs)]]
    content <- if (is.list(last$content)) {
      paste(vapply(Filter(function(b) identical(b$type, "text"), last$content),
                   function(b) b$text, character(1)), collapse = "\n")
    } else {
      as.character(last$content %||% "")
    }
    mock_response(openai_body(paste0("echo: ", content), model = model))
  }
}

# Counting mock wrapper.
counting_mock <- function(inner, counter = new.env(parent = emptyenv())) {
  counter$n <- 0L
  list(
    mock = function(req) {
      counter$n <- counter$n + 1L
      inner(req)
    },
    counter = counter
  )
}

with_qwen_env <- function(code, key = "sk-test") {
  withr::with_envvar(c(DASHSCOPE_API_KEY = key), code)
}

# Capture everything cli may write, whichever stream it picks.
capture_all <- function(code) {
  f <- tempfile()
  con <- file(f, open = "wt")
  sink(con)
  sink(con, type = "message")
  on.exit({
    sink(type = "message")
    sink()
    close(con)
  }, add = TRUE)
  force(code)
  readLines(f, warn = FALSE)
}
