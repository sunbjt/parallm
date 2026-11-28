test_that("journal entries dedupe with last write winning", {
  f <- tempfile(fileext = ".jsonl")
  journal_append(f, journal_entry("k1", "a", "error", error = "first"))
  journal_append(f, journal_entry("k2", "b", "ok", rows = list(list(id = "b"))))
  journal_append(f, journal_entry("k1", "a", "ok", rows = list(list(id = "a"))))
  j <- llm_journal(f)
  expect_identical(nrow(j), 2L)
  expect_identical(j$status[j$key == "k1"], "ok")
  expect_identical(length(readLines(f)), 3L)  # file stays append-only
})

test_that("journal compacts to one line per key", {
  f <- tempfile(fileext = ".jsonl")
  journal_append(f, journal_entry("k1", "a", "error", error = "first"))
  journal_append(f, journal_entry("k1", "a", "ok"))
  n <- llm_journal_compact(f)
  expect_identical(n, 1L)
  lines <- readLines(f)
  expect_identical(length(lines), 1L)
  expect_true(file.exists(paste0(f, ".bak")))
  expect_identical(llm_journal(f)$status, "ok")
})

test_that("corrupt and blank lines are tolerated", {
  f <- tempfile(fileext = ".jsonl")
  writeLines(c("", '{"key":"k1","status":"ok"}', "not json", '{"no_key":1}'), f)
  j <- llm_journal(f)
  expect_identical(nrow(j), 1L)
  expect_identical(j$key, "k1")
})

test_that("missing journal returns an empty tibble", {
  j <- llm_journal(tempfile(fileext = ".jsonl"))
  expect_s3_class(j, "tbl_df")
  expect_identical(nrow(j), 0L)
})

test_that("jsonl round trip preserves nested json and NA", {
  f <- tempfile(fileext = ".jsonl")
  df <- data.frame(id = 1:2, text = c("a", NA), score = c(0.1, NA))
  df$json <- list(list(x = list(y = 1)), NULL)
  llm_write_jsonl(df, f, append = FALSE)
  out <- llm_read_jsonl(f)
  expect_identical(out[[1]]$json$x$y, 1L)
  expect_null(out[[2]]$text)
  expect_null(out[[2]]$json)
})

test_that("write jsonl overwrite versus append", {
  f <- tempfile(fileext = ".jsonl")
  llm_write_jsonl(data.frame(a = 1), f, append = FALSE)
  llm_write_jsonl(data.frame(a = 2), f, append = TRUE)
  expect_identical(length(readLines(f)), 2L)
  llm_write_jsonl(data.frame(a = 3), f, append = FALSE)
  expect_identical(length(readLines(f)), 1L)
})

test_that("request keys are stable and sensitive to content", {
  withr::with_envvar(c(DASHSCOPE_API_KEY = "k"), {
    cfg <- llm_config(provider = "qwen", model = "m1", temperature = 0.2)
    k1 <- make_request_key(cfg, normalize_messages("hello"))
    k2 <- make_request_key(cfg, normalize_messages("hello"))
    k3 <- make_request_key(cfg, normalize_messages("hello!"))
    cfg2 <- llm_config(provider = "qwen", model = "m2", temperature = 0.2)
    k4 <- make_request_key(cfg2, normalize_messages("hello"))
    expect_identical(k1, k2)
    expect_false(k1 == k3)
    expect_false(k1 == k4)
  })
})

test_that("cache round trip and corrupt cache tolerance", {
  withr::local_options(list(parallm.cache_dir = tempfile("cache-")))
  key <- rlang::hash("test-key")
  expect_null(cache_get(key))
  cache_put(key, list(rows = list(list(id = "1", text = "hi"))))
  got <- cache_get(key)
  expect_identical(got$rows[[1]]$text, "hi")
  writeLines("not json", cache_path(key))
  expect_null(cache_get(key))
})

test_that("rpm limiter honours Retry-After for waves", {
  expect_identical(retry_after_seconds(list(resp = mock_response("{}", 429,
                                                                list(`Retry-After` = "2")))), 2)
})

test_that("llm_write_jsonl creates parent directories and llm_read_jsonl handles empty", {
  dir <- tempfile("jsonl-dir-")
  path <- file.path(dir, "sub", "out.jsonl")
  llm_write_jsonl(data.frame(text = "hi"), path, append = FALSE)
  expect_true(file.exists(path))
  empty_f <- tempfile(fileext = ".jsonl")
  writeLines("", empty_f)
  tb <- llm_read_jsonl(empty_f, simplify = TRUE)
  expect_s3_class(tb, "tbl_df")
  expect_identical(nrow(tb), 0L)
})
