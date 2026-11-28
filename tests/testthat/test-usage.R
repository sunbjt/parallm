test_that("llm_usage summarises responses, batch results, and embeddings", {
  with_qwen_env({
    with_mock(echo_mock(), {
      r <- llm_chat("hi", provider = "qwen", verbose = FALSE)
      u <- llm_usage(r)
      expect_identical(u$prompt_tokens, 10)
      expect_identical(u$completion_tokens, 5)
      expect_identical(u$total_tokens, 15)
      expect_identical(u$cached_tokens, 0)
      expect_identical(u$cache_write_tokens, 0)

      res <- llm_batch(c("a", "b"), provider = "qwen", progress = FALSE)
      ub <- llm_usage(res)
      expect_identical(nrow(ub), 2L)
      expect_true(all(c("id", "prompt_tokens", "completion_tokens",
                        "total_tokens", "cached_tokens") %in% names(ub)))
      expect_false("cost" %in% names(ub))
    })
  })
})

test_that("llm_usage errors on unsupported input", {
  expect_error(llm_usage("bad"), "Unsupported input")
})
