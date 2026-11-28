test_that("embeddings batch and return a matrix", {
  mock <- function(req) {
    n <- length(req$body$data$input)
    mock_response(embeddings_body(n))
  }
  with_qwen_env({
    with_mock(mock, {
      e <- llm_embed(c("a", "b", "c"), provider = "qwen", batch_size = 2,
                     progress = FALSE)
      expect_s3_class(e, "parallm_embedding")
      expect_identical(nrow(e), 3L)
      expect_true(all(is.na(e$error)))
      m <- as.matrix(e)
      expect_identical(dim(m), c(3L, 3L))
      expect_identical(rownames(m), c("1", "2", "3"))
      expect_identical(unname(m[1, ]), c(1, 2, 3))
      expect_identical(attr(e, "usage")$total_tokens, 6)
    })
  })
})

test_that("data frame input with column and ids", {
  mock <- function(req) mock_response(embeddings_body(length(req$body$data$input)))
  with_qwen_env({
    with_mock(mock, {
      df <- data.frame(key = c("x", "y"), txt = c("a", "b"), stringsAsFactors = FALSE)
      e <- llm_embed(df, column = "txt", id = "key", provider = "qwen",
                     progress = FALSE)
      expect_identical(e$id, c("x", "y"))
      expect_identical(rownames(as.matrix(e)), c("x", "y"))
    })
  })
})

test_that("normalize scales embeddings to unit length", {
  mock <- function(req) mock_response(embeddings_body(length(req$body$data$input)))
  with_qwen_env({
    with_mock(mock, {
      e <- llm_embed(c("a"), provider = "qwen", normalize = TRUE, progress = FALSE)
      v <- e$embedding[[1]]
      expect_equal(sqrt(sum(v^2)), 1)
    })
  })
})

test_that("embedding failures become NA rows", {
  with_qwen_env({
    with_mock(function(req) mock_response('{"error":{"message":"nope"}}', 400), {
      e <- llm_embed(c("a", "b"), provider = "qwen", progress = FALSE)
      expect_identical(nrow(e), 2L)
      expect_true(all(grepl("400", e$error)))
      expect_true(all(vapply(e$embedding, is.null, logical(1))))
      m <- as.matrix(e)
      expect_true(all(is.na(m)))
    })
  })
})

test_that("batch size is clamped to the provider limit", {
  sizes <- integer()
  mock <- function(req) {
    sizes <<- c(sizes, length(req$body$data$input))
    mock_response(embeddings_body(length(req$body$data$input)))
  }
  with_qwen_env({
    with_mock(mock, {
      e <- llm_embed(letters[1:15], provider = "qwen", batch_size = 100,
                     progress = FALSE)
      expect_identical(nrow(e), 15L)
      expect_true(all(sizes <= 10L))
    })
  })
})

test_that("embedding journal resumes without requests", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  mock <- function(req) {
    counter$n <- counter$n + 1L
    mock_response(embeddings_body(length(req$body$data$input)))
  }
  with_qwen_env({
    with_mock(mock, {
      f <- tempfile(fileext = ".jsonl")
      e1 <- llm_embed(c("a", "b"), provider = "qwen", journal = f, progress = FALSE)
      expect_identical(counter$n, 1L)
      e2 <- llm_embed(c("a", "b"), provider = "qwen", journal = f, progress = FALSE)
      expect_identical(counter$n, 1L)
      expect_identical(as.matrix(e1), as.matrix(e2))
      expect_identical(attr(e2, "usage")$total_tokens, 0)
    })
  })
})

test_that("unsupported embedding providers error", {
  withr::with_envvar(c(GEMINI_API_KEY = "k"), {
    expect_error(llm_embed("a", provider = "gemini", progress = FALSE),
                 "does not support embeddings")
  })
})
