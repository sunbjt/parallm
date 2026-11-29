test_that("retry classification", {
  expect_true(retryable_status(429L))
  expect_true(retryable_status(500L))
  expect_true(retryable_status(503L))
  expect_true(retryable_status(NA_integer_))
  expect_false(retryable_status(400L))
  expect_false(retryable_status(401L))
  expect_false(retryable_status(403L))
  expect_false(retryable_status(404L))
})

test_that("backoff honours retry_after and caps", {
  set.seed(1)
  w <- backoff_time(1, c(2), retry_after = 17)
  expect_gte(w, 17)
  w2 <- replicate(20, backoff_time(10, c(2), retry_after = NULL))
  expect_true(all(w2 <= 31))
})

test_that("single call retries 429 then succeeds", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  mock <- function(req) {
    counter$n <- counter$n + 1L
    if (counter$n == 1L) {
      return(mock_response('{"error":{"message":"slow down"}}', 429,
                           list(`Content-Type` = "application/json",
                                `Retry-After` = "0")))
    }
    mock_response(openai_body("recovered"))
  }
  with_qwen_env({
    with_mock(mock, {
      r <- llm_chat("hi", provider = "qwen", retries = 2, retry_wait = 0.01,
                    verbose = FALSE)
      expect_identical(r$text, "recovered")
      expect_identical(r$attempts, 2L)
      expect_null(r$error)
    })
  })
})

test_that("batch progress bar survives retries without losing bar id", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  mock <- function(req) {
    counter$n <- counter$n + 1L
    if (counter$n == 1L) {
      return(mock_response('{"error":{"message":"slow down"}}', 429,
                           list(`Content-Type` = "application/json",
                                `Retry-After` = "0")))
    }
    mock_response(openai_body("ok"))
  }
  with_qwen_env({
    with_mock(mock, {
      withr::local_options(list(cli.progress_show_after = 0))
      expect_no_error(capture_all({
        res <- llm_batch(c("a", "b"), provider = "qwen", retries = 2,
                         retry_wait = 0.01, progress = TRUE)
      }))
      expect_identical(res$text, c("ok", "ok"))
    })
  })
})

test_that("non-retryable 400 fails fast", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  mock <- function(req) {
    counter$n <- counter$n + 1L
    mock_response('{"error":{"message":"bad request"}}', 400)
  }
  with_qwen_env({
    with_mock(mock, {
      expect_silent({
        r <- llm_chat("hi", provider = "qwen", retries = 3, verbose = FALSE)
      })
      expect_identical(counter$n, 1L)
      expect_match(r$error, "400")
      expect_match(r$error, "bad request")
    })
  })
})

test_that("401 aborts with a key diagnosis", {
  mock <- function(req) mock_response('{"error":{"message":"no auth"}}', 401)
  with_qwen_env({
    with_mock(mock, {
      expect_error(llm_chat("hi", provider = "qwen", verbose = FALSE),
                   "Authentication failed")
    })
  })
})

test_that("transport failures (httr2_failure) are classified retryable", {
  # curl-level failures are returned by req_perform_parallel as httr2_failure
  # conditions with no $status; those must always be retryable.
  e <- simpleError("boom")
  expect_true(is.na(parallm:::resp_status_any(list(error = e))))
  expect_true(is.null(parallm:::resp_status_any(list(error = e))) ||
                is.na(parallm:::resp_status_any(list(error = e))))
})

test_that("retry_after header is parsed", {
  resp <- mock_response("{}", 429, list(`Retry-After` = "5"))
  expect_identical(retry_after_seconds(list(resp = resp)), 5)
  resp2 <- mock_response("{}", 429)
  expect_null(retry_after_seconds(list(resp = resp2)))
})

test_that("responses are parsed to tibble rows", {
  with_qwen_env({
    with_mock(echo_mock(), {
      r <- llm_chat("ping", provider = "qwen", verbose = FALSE)
      tb <- tibble::as_tibble(r)
      expect_identical(tb$text, "echo: ping")
      expect_identical(tb$provider, "qwen")
      expect_true(is.list(tb$json))
      expect_identical(as.character(r), "echo: ping")
    })
  })
})

test_that("refusal is surfaced as an error but keeps text", {
  with_qwen_env({
    with_mock(function(req) mock_response(openai_body("partial", finish = "content_filter")), {
      r <- llm_chat("hi", provider = "qwen", verbose = FALSE)
      expect_identical(r$error, "content_filter")
      expect_identical(r$text, "partial")
    })
  })
})

test_that("max_tokens truncation is flagged", {
  with_qwen_env({
    with_mock(function(req) mock_response(openai_body("cut", finish = "length")), {
      r <- llm_chat("hi", provider = "qwen", verbose = FALSE)
      expect_identical(r$error, "max_tokens")
    })
  })
})

test_that("llm_chat json_retries repairs invalid JSON and accumulates usage", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  mock <- function(req) {
    counter$n <- counter$n + 1L
    if (counter$n == 1L) {
      return(mock_response(openai_body("not json at all")))
    }
    mock_response(openai_body('{"answer":"ok"}'))
  }
  schema <- list(type = "object", required = "answer",
                 properties = list(answer = list(type = "string")))
  with_qwen_env({
    with_mock(mock, {
      r <- llm_chat("hi", provider = "qwen", schema = schema,
                    json_retries = 1, verbose = FALSE)
      expect_identical(counter$n, 2L)
      expect_null(r$error)
      expect_identical(r$json$answer, "ok")
      expect_identical(r$attempts, 2L)
      expect_identical(r$usage$total_tokens, 30)
    })
  })
})

test_that("llm_append builds multi-turn message lists", {
  with_qwen_env({
    with_mock(echo_mock(), {
      m0 <- list(llm_message("user", "first"))
      r1 <- llm_chat(messages = m0, provider = "qwen", verbose = FALSE)
      m1 <- llm_append(m0, r1, prompt = "second")
      expect_length(m1, 3L)
      expect_identical(vapply(m1, function(m) m$role, character(1)),
                       c("user", "assistant", "user"))
      expect_identical(m1[[2]]$text, "echo: first")
      expect_identical(m1[[3]]$text, "second")
    })
  })
})
