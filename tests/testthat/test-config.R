test_that("key resolution: explicit argument wins", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "env-key"), {
    k <- llm_key("qwen", api_key = "arg-key")
    expect_identical(k$key, "arg-key")
    expect_identical(k$source, "argument")
  })
})

test_that("an explicit key works with every environment variable empty", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "", ALIYUN_API_KEY = "",
                       aliyun_key = "", aliyun_plan = ""), {
    cfg <- llm_config(provider = "qwen", model = "qwen3.7-flash",
                      api_key = "explicit-key")
    expect_identical(cfg$api_key, "explicit-key")
    expect_identical(llm_key("qwen", api_key = "explicit-key")$source, "argument")
  })
})

test_that("config objects carry the explicit key into requests", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "wrong-env-key"), {
    cfg <- llm_config(provider = "qwen", model = "qwen3.7-flash",
                      api_key = "right-key")
    expect_identical(parallm:::request_headers(cfg)$Authorization,
                     "Bearer right-key")
  })
})

test_that("key resolution: option wins over environment", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "env-key"), {
    withr::local_options(parallm.key.qwen = "opt-key")
    k <- llm_key("qwen")
    expect_identical(k$key, "opt-key")
    expect_identical(k$source, "parallm.key.qwen")
  })
})

test_that("key resolution: environment candidates in order", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "", ALIYUN_API_KEY = "", aliyun_key = "legacy"), {
    k <- llm_key("qwen")
    expect_identical(k$key, "legacy")
    expect_identical(k$source, "aliyun_key")
  })
})

test_that("legacy deepseek env names work", {
  withr::with_envvar(c(DEEPSEEK_API_KEY = "", deepseek_API_KEY = "ds-legacy"), {
    expect_identical(llm_key("deepseek")$key, "ds-legacy")
  })
})

test_that("missing key error lists candidates", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "", ALIYUN_API_KEY = "",
                       aliyun_key = "", aliyun_plan = ""), {
    err <- tryCatch(llm_key("qwen"), error = function(e) e)
    msg <- conditionMessage(err)
    expect_match(msg, "DASHSCOPE_API_KEY")
    expect_match(msg, "aliyun_key")
  })
})

test_that("keys are hidden in print methods", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "super-secret-key"), {
    k <- llm_key("qwen")
    out <- capture_all(print(k))
    expect_false(any(grepl("super-secret-key", out, fixed = TRUE)))
    expect_true(any(grepl("hidden", out, fixed = TRUE)))
    cfg <- llm_config(provider = "qwen")
    out2 <- capture_all(print(cfg))
    expect_false(any(grepl("super-secret-key", out2, fixed = TRUE)))
    expect_true(any(grepl("hidden", out2, fixed = TRUE)))
  })
})

test_that("llm_config validates and stores settings", {
  withr::with_envvar(c(MOONSHOT_API_KEY = "mk"), {
    cfg <- llm_config(provider = "moonshot", model = "kimi-k2-0905-preview",
                      temperature = 0.3, json = TRUE, timeout = 60,
                      retries = 1, max_active = 4)
    expect_s3_class(cfg, "parallm_config")
    expect_identical(cfg$provider, "moonshot")
    expect_identical(cfg$base_url, "https://api.moonshot.cn/v1")
    expect_identical(cfg$temperature, 0.3)
    expect_true(cfg$json)
    expect_identical(cfg$timeout, 60)
  })
})

test_that("base URL overrides work", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "k"), {
    cfg <- llm_config(provider = "qwen", base_url = "https://my-proxy.example.com/v1/")
    expect_identical(cfg$base_url, "https://my-proxy.example.com/v1")
    withr::local_options(parallm.base_url.qwen = "https://opt-proxy.example.com/v1")
    expect_identical(llm_config(provider = "qwen")$base_url,
                     "https://opt-proxy.example.com/v1")
  })
})

test_that("custom provider requires a base URL", {
  withr::with_envvar(c(LLM_API_KEY = "k"), {
    expect_error(llm_config(provider = "custom", model = "m"),
                 "requires a `base_url`")
  })
})

test_that("ollama works without a key", {
  cfg <- llm_config(provider = "ollama", model = "qwen2.5:7b")
  expect_identical(cfg$api_key, "")
  expect_identical(cfg$base_url, "http://localhost:11434/v1")
})

test_that("OLLAMA_HOST configures the base URL", {
  withr::with_envvar(c(OLLAMA_HOST = "http://192.168.1.5:11434"), {
    expect_identical(llm_config(provider = "ollama")$base_url,
                     "http://192.168.1.5:11434/v1")
  })
})

test_that("omitting provider without a session default is an actionable error", {
  withr::local_options(parallm.provider = NULL)
  err <- tryCatch(llm_config(model = "x"), error = function(e) e)
  expect_match(conditionMessage(err), "Supply `provider` explicitly")
  expect_match(conditionMessage(err), "deepseek")
})

test_that("provider defaults are merged with extra_body", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "k"), {
    cfg <- llm_config(provider = "qwen")
    expect_false(cfg$extra_body$enable_thinking)
    cfg2 <- llm_config(provider = "qwen", extra_body = list(enable_thinking = TRUE))
    expect_true(cfg2$extra_body$enable_thinking)
    cfg3 <- llm_config(provider = "qwen", extra_body = list(enable_thinking = NULL))
    expect_null(cfg3$extra_body$enable_thinking)
  })
})

test_that("resolve_call_config merges call overrides", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "k"), {
    cfg <- llm_config(provider = "qwen", temperature = 0.1)
    cfg2 <- resolve_call_config(config = cfg, temperature = 0.9, max_tokens = 128)
    expect_identical(cfg2$temperature, 0.9)
    expect_identical(cfg2$max_tokens, 128)
    expect_identical(cfg2$provider, "qwen")
    expect_error(resolve_call_config(config = list(a = 1)), "llm_config")
  })
})

test_that("schemas accept lists, JSON strings and paths", {
  expect_identical(resolve_schema(list(type = "object"))$type, "object")
  expect_identical(resolve_schema('{"type":"object"}')$type, "object")
  f <- tempfile(fileext = ".json")
  writeLines('{"type":"object","properties":{}}', f)
  expect_identical(resolve_schema(f)$type, "object")
  expect_error(resolve_schema(1), "schema")
})

test_that("overriding provider on existing config resets model, base_url and key", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "qk", DEEPSEEK_API_KEY = "dk"), {
    cfg_q <- llm_config(provider = "qwen", model = "qwen3.7-flash")
    cfg_d <- resolve_call_config(cfg_q, provider = "deepseek")
    expect_identical(cfg_d$provider, "deepseek")
    expect_identical(cfg_d$model, "deepseek-chat")
    expect_identical(cfg_d$base_url, "https://api.deepseek.com/v1")
    expect_identical(cfg_d$api_key, "dk")
    expect_null(cfg_d$extra_body$enable_thinking)
  })
})

test_that("parallm.proxy option and OLLAMA_HOST without scheme work", {
  withr::local_options(parallm.proxy = "http://127.0.0.1:7890")
  cfg <- llm_config(provider = "ollama")
  expect_identical(cfg$proxy, "http://127.0.0.1:7890")
  withr::with_envvar(c(OLLAMA_HOST = "127.0.0.1:11434"), {
    expect_identical(llm_config(provider = "ollama")$base_url,
                     "http://127.0.0.1:11434/v1")
  })
})
