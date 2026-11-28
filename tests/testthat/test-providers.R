test_that("registry is well formed", {
  p <- llm_providers()
  expect_s3_class(p, "tbl_df")
  expect_false(anyDuplicated(p$id) > 0)
  expect_true(all(c("deepseek", "qwen", "zhipu", "moonshot", "ark",
                    "siliconflow", "minimax", "qianfan", "hunyuan", "stepfun",
                    "spark", "openai", "anthropic", "gemini", "openrouter",
                    "groq", "mistral", "xai", "together", "ollama",
                    "custom") %in% p$id))
  expect_true(all(p$region %in% c("CN", "INTL", "LOCAL", "ANY")))
  expect_true(all(c("id", "label", "region", "adapter", "base_url",
                    "default_model", "key_env") %in% names(p)))
})

test_that("base URLs are valid or intentionally unset", {
  p <- llm_providers()
  for (i in seq_len(nrow(p))) {
    url <- p$base_url[[i]]
    if (is.na(url)) {
      expect_true(p$id[[i]] == "custom")
    } else {
      expect_match(url, "^https?://", info = p$id[[i]])
      expect_false(grepl("/$", url), info = p$id[[i]])
    }
  }
})

test_that("keyed providers declare env candidates", {
  p <- llm_providers()
  keyed <- p[p$id != "ollama", ]
  expect_true(all(nzchar(keyed$key_env)))
})

test_that("llm_provider resolves ids and aliases", {
  expect_identical(llm_provider("qwen")$id, "qwen")
  expect_identical(llm_provider("dashscope")$id, "qwen")
  expect_identical(llm_provider("bailian")$id, "qwen")
  expect_identical(llm_provider("kimi")$id, "moonshot")
  expect_identical(llm_provider("doubao")$id, "ark")
  expect_identical(llm_provider("glm")$id, "zhipu")
  expect_identical(llm_provider("claude")$id, "anthropic")
  expect_identical(llm_provider("local")$id, "ollama")
  expect_identical(llm_provider("QWEN")$id, "qwen")
})

test_that("unknown providers error with suggestions", {
  expect_error(llm_provider("nope"), "Unknown provider")
  expect_error(llm_provider("qwn"), "Unknown provider")
})

test_that("provider must be explicit unless an option sets a default", {
  withr::with_options(list(parallm.provider = "deepseek"), {
    expect_identical(llm_provider()$id, "deepseek")
  })
  withr::local_options(parallm.provider = NULL)
  expect_error(llm_provider(), "Supply `provider` explicitly")
  expect_error(llm_config(), "Supply `provider` explicitly")
})

test_that("custom providers can be added and removed", {
  withr::defer(parallm:::all_providers())
  spec <- llm_provider_add(
    "myproxy", base_url = "https://proxy.example.com/v1",
    label = "My proxy", api_key_env = "MY_PROXY_KEY",
    default_model = "custom-model"
  )
  expect_identical(spec$id, "myproxy")
  expect_identical(llm_provider("myproxy")$base_url, "https://proxy.example.com/v1")
  expect_true("myproxy" %in% llm_providers()$id)
  expect_true(llm_providers()[llm_providers()$id == "myproxy", ]$custom)
  expect_true(llm_provider_remove("myproxy"))
  expect_error(llm_provider("myproxy"), "Unknown provider")
})

test_that("built-in providers cannot be removed", {
  expect_error(llm_provider_remove("qwen"), "not a custom provider")
})

test_that("provider support flags", {
  expect_true(llm_provider("qwen")$supports$vision)
  expect_true(llm_provider("qwen")$supports$embedding)
  expect_false(llm_provider("deepseek")$supports$embedding)
  expect_true(llm_provider("anthropic")$supports$json_schema)
  expect_false(llm_provider("gemini")$supports$json_schema)
})

test_that("aliyun_plan is only preferred for Token Plan base URLs", {
  spec <- llm_provider("qwen")
  withr::with_envvar(c(aliyun_plan = "sk-sp-plan", DASHSCOPE_API_KEY = "sk-normal"), {
    expect_identical(
      parallm:::resolve_api_key(spec, NULL,
                                "https://token-plan.cn-beijing.maas.aliyuncs.com/compatible-mode/v1"),
      "sk-sp-plan"
    )
    expect_identical(
      parallm:::resolve_api_key(spec, NULL,
                                "https://dashscope.aliyuncs.com/compatible-mode/v1"),
      "sk-normal"
    )
  })
})

test_that("llm_models parses OpenAI and Anthropic /models payloads", {
  with_qwen_env({
    mock <- function(req) {
      expect_match(req$url, "/models$")
      mock_response('{"object":"list","data":[{"id":"qwen3.7-flash","owned_by":"qwen","created":1700000000},{"id":"qwen4-max","owned_by":"qwen","created":1700000000},{"id":"deepseek-v3","owned_by":"qwen","created":1700000000}]}')
    }
    with_mock(mock, {
      m <- llm_models("qwen")
      expect_s3_class(m, "tbl_df")
      expect_identical(nrow(m), 3L)
      expect_identical(m$owned_by[[1]], "qwen")
      expect_match(m$created[[1]], "^2023-11-14T")

      m_flash <- llm_models("qwen", filter = "flash")
      expect_identical(m_flash$id, "qwen3.7-flash")

      m_multi <- llm_models("qwen", filter = c("qwen", "max"))
      expect_identical(m_multi$id, "qwen4-max")
    })
  })
  withr::with_envvar(c(ANTHROPIC_API_KEY = "ak"), {
    mock <- function(req) {
      mock_response('{"data":[{"id":"claude-opus-5-5","display_name":"Claude Opus 5.5","created_at":"2026-10-21T00:00:00Z"},{"id":"claude-haiku-5-5","display_name":"Claude Haiku 5.5","created_at":"2026-10-21T00:00:00Z"}]}')
    }
    with_mock(mock, {
      m <- llm_models("anthropic", filter = "haiku")
      expect_identical(m$id, "claude-haiku-5-5")
      expect_identical(m$display_name, "Claude Haiku 5.5")
    })
  })
})

test_that("llm_providers supports keyword filtering", {
  p <- llm_providers(filter = "deepseek")
  expect_true(all(c("deepseek", "siliconflow") %in% p$id))
  expect_false("anthropic" %in% p$id)
})
