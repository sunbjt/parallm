test_that("openai request body has the expected shape", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "k"), {
    cfg <- llm_config(provider = "qwen", model = "qwen3.7-flash",
                      temperature = 0.2, max_tokens = 64)
    msgs <- normalize_messages("hello", system = "be brief")
    req <- build_chat_request(cfg, msgs)
    expect_match(req$url, "dashscope\\.aliyuncs\\.com/compatible-mode/v1/chat/completions$")
    body <- req$body$data
    expect_identical(body$model, "qwen3.7-flash")
    expect_identical(body$temperature, 0.2)
    expect_identical(body$max_tokens, 64)
    expect_false(body$stream)
    expect_identical(body$messages[[1]]$role, "system")
    expect_identical(body$messages[[1]]$content, "be brief")
    expect_identical(body$messages[[2]]$role, "user")
    expect_identical(body$messages[[2]]$content, "hello")
    expect_false(body$enable_thinking)
    # httr2 redacts Authorization when printing, so inspect the header list we
    # construct rather than the normalised request headers.
    expect_identical(request_headers(cfg)$Authorization, "Bearer k")
  })
})

test_that("json mode sets response_format where supported", {
  withr::with_envvar(c(OPENAI_API_KEY = "k"), {
    cfg <- llm_config(provider = "openai", model = "gpt-4o-mini", json = TRUE)
    req <- build_chat_request(cfg, normalize_messages("hi"))
    expect_identical(req$body$data$response_format$type, "json_object")
  })
})

test_that("schema mode uses json_schema and strictifies", {
  withr::with_envvar(c(OPENAI_API_KEY = "k"), {
    schema <- list(type = "object",
                   properties = list(a = list(type = "string"),
                                     b = list(type = "object",
                                              properties = list(c = list(type = "number")))))
    cfg <- llm_config(provider = "openai", model = "gpt-4o", schema = schema)
    req <- build_chat_request(cfg, normalize_messages("hi"))
    rf <- req$body$data$response_format
    expect_identical(rf$type, "json_schema")
    expect_true(rf$json_schema$strict)
    expect_false(rf$json_schema$schema$additionalProperties)
    expect_identical(rf$json_schema$schema$required, c("a", "b"))
    expect_false(rf$json_schema$schema$properties$b$additionalProperties)
  })
})

test_that("providers without json support get a prompt instruction", {
  withr::with_envvar(c(GEMINI_API_KEY = "k"), {
    cfg <- llm_config(provider = "gemini", model = "gemini-2.5-flash", json = TRUE)
    req <- build_chat_request(cfg, normalize_messages("hi"))
    body <- req$body$data
    expect_null(body$response_format)
    expect_identical(body$messages[[1]]$role, "system")
    expect_match(body$messages[[1]]$content, "JSON")
  })
})

test_that("schema for unsupported providers is embedded in the prompt", {
  withr::with_envvar(c(GEMINI_API_KEY = "k"), {
    schema <- list(type = "object", properties = list(a = list(type = "string")))
    cfg <- llm_config(provider = "gemini", model = "gemini-2.5-flash", schema = schema)
    req <- build_chat_request(cfg, normalize_messages("hi"))
    expect_match(req$body$data$messages[[1]]$content, "schema")
  })
})

test_that("anthropic requests use headers, top-level system and output_config", {
  withr::with_envvar(c(ANTHROPIC_API_KEY = "ak"), {
    schema <- list(type = "object",
                   properties = list(answer = list(type = "string")))
    cfg <- llm_config(provider = "anthropic", model = "claude-opus-5-5",
                      max_tokens = 256, schema = schema)
    req <- build_chat_request(cfg, normalize_messages("hi", system = "terse"))
    expect_match(req$url, "/v1/messages$")
    expect_identical(req$headers[["x-api-key"]], "ak")
    expect_identical(req$headers[["anthropic-version"]], "2026-10-21")
    expect_identical(req$body$data$system, "terse")
    expect_identical(req$body$data$max_tokens, 256)
    expect_identical(req$body$data$messages[[1]]$role, "user")
    expect_identical(req$body$data$output_config$format$type, "json_schema")
    expect_false(req$body$data$output_config$format$schema$additionalProperties)
    expect_null(req$body$data$temperature)
  })
})

test_that("anthropic default max_tokens is set", {
  withr::with_envvar(c(ANTHROPIC_API_KEY = "ak"), {
    cfg <- llm_config(provider = "anthropic")
    req <- build_chat_request(cfg, normalize_messages("hi"))
    expect_identical(req$body$data$max_tokens, 4096)
  })
})

test_that("deepseek reasoner drops temperature", {
  withr::with_envvar(c(DEEPSEEK_API_KEY = "k"), {
    cfg <- llm_config(provider = "deepseek", model = "deepseek-reasoner",
                      temperature = 0.5)
    req <- build_chat_request(cfg, normalize_messages("hi"))
    expect_null(req$body$data$temperature)
  })
})

test_that("image messages are converted per adapter", {
  img_file <- tempfile(fileext = ".png")
  writeBin(as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A,
                    rep(0, 16))), img_file)
  msgs <- normalize_messages("look", images = img_file)

  withr::with_envvar(c(DASHSCOPE_API_KEY = "k"), {
    cfg <- llm_config(provider = "qwen", model = "qwen3-vl-plus")
    req <- build_chat_request(cfg, msgs)
    content <- req$body$data$messages[[1]]$content
    expect_identical(content[[1]]$type, "text")
    expect_identical(content[[2]]$type, "image_url")
    expect_match(content[[2]]$image_url$url, "^data:image/png;base64,")
  })

  withr::with_envvar(c(ANTHROPIC_API_KEY = "ak"), {
    cfg <- llm_config(provider = "anthropic")
    req <- build_chat_request(cfg, msgs)
    content <- req$body$data$messages[[1]]$content
    expect_identical(content[[1]]$type, "image")
    expect_identical(content[[1]]$source$type, "base64")
    expect_identical(content[[1]]$source$media_type, "image/png")
  })
})

test_that("anthropic rejects URL images", {
  msgs <- normalize_messages("look", images = "https://example.com/a.png")
  withr::with_envvar(c(ANTHROPIC_API_KEY = "ak"), {
    cfg <- llm_config(provider = "anthropic")
    expect_error(build_chat_request(cfg, msgs), "base64")
  })
})

test_that("request metadata is recorded without the key", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "secret-key"), {
    cfg <- llm_config(provider = "qwen")
    build_chat_request(cfg, normalize_messages("hi"))
    meta <- llm_last_request()
    expect_identical(meta$provider, "qwen")
    expect_false(any(grepl("secret-key", unlist(meta), fixed = TRUE)))
  })
})

test_that("embedding request bodies", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "k"), {
    cfg <- make_embed_config(provider = "qwen")
    req <- build_embed_request(cfg, c("a", "b"))
    expect_match(req$url, "/embeddings$")
    expect_identical(req$body$data$input, list("a", "b"))
    expect_identical(req$body$data$model, "text-embedding-v4")
  })
})

test_that("unsupported embedding providers error", {
  withr::with_envvar(c(DEEPSEEK_API_KEY = "k"), {
    expect_error(make_embed_config(provider = "deepseek"),
                 "does not support embeddings")
  })
})

test_that("strictify_schema is recursive and idempotent", {
  s <- list(
    type = "object",
    properties = list(
      items = list(type = "array",
                   items = list(type = "object",
                                properties = list(x = list(type = "string"))))
    )
  )
  s1 <- strictify_schema(s)
  expect_false(s1$additionalProperties)
  expect_identical(s1$required, "items")
  expect_false(s1$properties$items$items$additionalProperties)
  expect_identical(s1$properties$items$items$required, "x")
  s2 <- strictify_schema(s1)
  expect_identical(s1, s2)
})

test_that("single-property schema serializes required and enum as JSON arrays", {
  withr::with_envvar(c(OPENAI_API_KEY = "k"), {
    s <- list(
      type = "object",
      properties = list(label = list(type = "string", enum = "only"))
    )
    cfg <- llm_config(provider = "openai", model = "gpt-4o", schema = s)
    req <- build_chat_request(cfg, normalize_messages("hi"))
    json_txt <- as.character(jsonlite::toJSON(req$body$data, auto_unbox = TRUE))
    expect_match(json_txt, '"required":\\["label"\\]')
    expect_match(json_txt, '"enum":\\["only"\\]')
  })
})

test_that("anthropic omits empty text block when only images are supplied", {
  img_file <- tempfile(fileext = ".png")
  writeBin(as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, rep(0, 16))), img_file)
  msgs <- normalize_messages(prompt = NULL, images = img_file)
  withr::with_envvar(c(ANTHROPIC_API_KEY = "ak"), {
    cfg <- llm_config(provider = "anthropic")
    req <- build_chat_request(cfg, msgs)
    content <- req$body$data$messages[[1]]$content
    expect_length(content, 1L)
    expect_identical(content[[1]]$type, "image")
  })
})
