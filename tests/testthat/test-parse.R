test_that("fences are stripped", {
  expect_identical(strip_json_fences('```json\n{"a":1}\n```'), '{"a":1}')
  expect_identical(strip_json_fences('```\n{"a":1}\n```'), '{"a":1}')
  expect_identical(strip_json_fences('```json{"a":1}```'), '{"a":1}')
  expect_identical(strip_json_fences('  {"a":1}  '), '{"a":1}')
  expect_identical(strip_json_fences(""), "")
  expect_identical(strip_json_fences(NULL), "")
})

test_that("balanced JSON extraction ignores braces in strings", {
  txt <- 'Sure! Here it is: {"a": "}{", "b": [1,2]} and that is all.'
  got <- find_balanced_json(txt, "{", "}")
  expect_identical(got, '{"a": "}{", "b": [1,2]}')
  arr <- find_balanced_json('prefix [1,2,{"x":[3]}] suffix', "[", "]")
  expect_identical(arr, '[1,2,{"x":[3]}]')
  expect_null(find_balanced_json("no json here", "{", "}"))
})

test_that("json parsing tolerates prose and fences", {
  r1 <- parse_json_text('```json\n[{"id":1}]\n```', prefer = "array")
  expect_true(r1$ok)
  expect_length(r1$value, 1L)
  r2 <- parse_json_text('The answer is {"x": {"y": 2}} done.', prefer = "object")
  expect_true(r2$ok)
  expect_identical(r2$value$x$y, 2L)
  r3 <- parse_json_text("not json at all")
  expect_false(r3$ok)
  expect_match(r3$error, "not valid JSON")
  r4 <- parse_json_text("")
  expect_false(r4$ok)
  expect_match(r4$error, "empty content")
})

test_that("json parsing prefers objects when requested", {
  r <- parse_json_text('{"first": {"k": 1}} then [1,2]', prefer = "object")
  expect_true(r$ok)
  expect_identical(r$value$first$k, 1L)
  r2 <- parse_json_text('[1,2] then {"k":1}', prefer = "array")
  expect_true(r2$ok)
  expect_length(r2$value, 2L)
})

test_that("openai parsing handles content strings, arrays and reasoning", {
  body <- jsonlite::fromJSON(openai_body("plain text"), simplifyVector = FALSE)
  p <- parse_openai_response(body)
  expect_true(p$ok)
  expect_identical(p$text, "plain text")
  expect_identical(p$finish_reason, "stop")
  expect_identical(p$usage$total_tokens, 15)

  arr_body <- list(choices = list(list(message = list(content = list(
    list(type = "text", text = "part 1 "),
    list(type = "text", text = "part 2")
  )), finish_reason = "stop")))
  p2 <- parse_openai_response(arr_body)
  expect_identical(p2$text, "part 1 \npart 2")

  reasoning_body <- list(
    choices = list(list(message = list(content = "", reasoning_content = "why"),
                        finish_reason = "stop")),
    usage = list(prompt_tokens = 1, completion_tokens = 2, total_tokens = 3)
  )
  p3 <- parse_openai_response(reasoning_body)
  expect_identical(p3$reasoning, "why")
  expect_identical(p3$text, "")
})

test_that("openai parsing reports errors", {
  p <- parse_openai_response(NULL)
  expect_false(p$ok)
  p2 <- parse_openai_response(list(error = list(message = "bad key")))
  expect_false(p2$ok)
  expect_match(p2$error, "bad key")
  p3 <- parse_openai_response(list(choices = list()))
  expect_false(p3$ok)
})

test_that("dashscope and minimax error bodies are recognised", {
  ds <- list(code = "InvalidApiKey", message = "Invalid API-key provided.")
  expect_match(body_error_info(ds, "dashscope")$message, "Invalid API-key")
  mm <- list(base_resp = list(status_code = 1004, status_msg = "login fail"))
  expect_match(body_error_info(mm, "minimax")$message, "login fail")
  ok <- list(base_resp = list(status_code = 0), choices = list(list()))
  expect_null(body_error_info(ok, "minimax"))
  plain <- list(error = "string error")
  expect_identical(body_error_info(plain, "openai")$message, "string error")
})

test_that("anthropic parsing extracts text blocks and usage", {
  body <- jsonlite::fromJSON(anthropic_body("hi there"), simplifyVector = FALSE)
  p <- parse_anthropic_response(body)
  expect_true(p$ok)
  expect_identical(p$text, "hi there")
  expect_identical(p$finish_reason, "end_turn")
  expect_identical(p$usage$prompt_tokens, 12)
  expect_identical(p$usage$completion_tokens, 4)
})

test_that("anthropic refusals and thinking blocks", {
  body <- list(
    content = list(list(type = "thinking", thinking = "reasoning..."),
                   list(type = "text", text = "answer")),
    stop_reason = "refusal",
    usage = list(input_tokens = 1, output_tokens = 2)
  )
  p <- parse_anthropic_response(body)
  expect_true(p$ok)
  expect_true(p$refusal)
  expect_identical(p$text, "answer")
  expect_identical(p$reasoning, "reasoning...")
})

test_that("anthropic errors surface", {
  p <- parse_anthropic_response(list(error = list(message = "overloaded")))
  expect_false(p$ok)
  expect_match(p$error, "overloaded")
})

test_that("usage normalisation handles provider variants", {
  u1 <- normalize_usage_openai(list(prompt_tokens = 10, completion_tokens = 5,
                                    total_tokens = 15,
                                    prompt_tokens_details = list(cached_tokens = 4)))
  expect_identical(u1$prompt_tokens, 10)
  expect_identical(u1$cached_tokens, 4)
  u2 <- normalize_usage_openai(list(input_tokens = 3, output_tokens = 2))
  expect_identical(u2$total_tokens, 5)
  u3 <- normalize_usage_anthropic(list(input_tokens = 10, output_tokens = 2,
                                       cache_read_input_tokens = 6,
                                       cache_creation_input_tokens = 4))
  expect_identical(u3$prompt_tokens, 20)
  expect_identical(u3$cached_tokens, 6)
  expect_identical(u3$cache_write_tokens, 4)
  expect_identical(u3$total_tokens, 22)
})

test_that("embedding parsers order by index", {
  b <- list(data = list(
    list(index = 1, embedding = c(3, 4)),
    list(index = 0, embedding = c(1, 2))
  ), usage = list(prompt_tokens = 2, total_tokens = 2))
  p <- parse_openai_embedding(b)
  expect_true(p$ok)
  expect_identical(p$embeddings[[1]], c(1, 2))
  expect_identical(p$embeddings[[2]], c(3, 4))

  ds <- list(output = list(embeddings = list(
    list(index = 1, embedding = list(0.3, 0.4)),
    list(index = 0, embedding = list(0.1, 0.2))
  )), usage = list(total_tokens = 4))
  p2 <- parse_dashscope_embedding(ds)
  expect_true(p2$ok)
  expect_identical(p2$embeddings[[1]], c(0.1, 0.2))
  expect_identical(p2$usage$total_tokens, 4)
})

test_that("local JSON schema validation catches missing fields, types and enums", {
  schema <- list(
    type = "object",
    required = c("sentiment", "score"),
    additionalProperties = FALSE,
    properties = list(
      sentiment = list(type = "string", enum = c("pos", "neg")),
      score = list(type = "number", minimum = 0, maximum = 1)
    )
  )
  expect_null(validate_json_schema(list(sentiment = "pos", score = 0.8), schema))
  expect_match(validate_json_schema(list(sentiment = "pos"), schema), "missing required")
  expect_match(validate_json_schema(list(sentiment = "meh", score = 0.8), schema), "enum")
  expect_match(validate_json_schema(list(sentiment = "pos", score = "high"), schema), "expected number")
  expect_match(validate_json_schema(list(sentiment = "pos", score = 2), schema), "maximum")
  expect_match(validate_json_schema(list(sentiment = "pos", score = 0.5, extra = 1), schema), "unexpected field")
})

test_that("parse_openai_response honours custom reasoning_field", {
  body <- list(choices = list(list(
    message = list(content = "ans", thoughts = "deep thought"),
    finish_reason = "stop"
  )))
  p <- parse_openai_response(body, reasoning_field = "thoughts")
  expect_identical(p$reasoning, "deep thought")
})
