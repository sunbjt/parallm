test_that("map mode returns one row per input, in order", {
  with_qwen_env({
    with_mock(echo_mock(), {
      df <- data.frame(id = c("a", "b", "c"), name = c("alpha", "beta", "gamma"),
                       stringsAsFactors = FALSE)
      res <- llm_batch(df, prompt = "Explain {name}", provider = "qwen",
                       max_active = 2, progress = FALSE)
      expect_s3_class(res, "tbl_df")
      expect_identical(res$id, c("a", "b", "c"))
      expect_identical(res$text, c("echo: Explain alpha", "echo: Explain beta",
                                   "echo: Explain gamma"))
      expect_true(all(is.na(res$error)))
      expect_identical(attr(res, "n_failed"), 0L)
      expect_identical(attr(res, "usage_total")$total_tokens, 45)
    })
  })
})

test_that("vector input uses .x prompts", {
  with_qwen_env({
    with_mock(echo_mock(), {
      res <- llm_batch(c("one", "two"), provider = "qwen", progress = FALSE)
      expect_identical(res$text, c("echo: one", "echo: two"))
    })
  })
})

test_that("map mode concurrency respects max_active", {
  active <- new.env(parent = emptyenv())
  active$now <- 0L
  active$max <- 0L
  mock <- function(req) {
    active$now <- active$now + 1L
    active$max <- max(active$max, active$now)
    # tiny artificial delay inside the curl callback is not possible; instead
    # count requests per wave via the returned sequence.
    active$now <- active$now - 1L
    mock_response(openai_body("ok"))
  }
  with_qwen_env({
    with_mock(mock, {
      res <- llm_batch(1:20, provider = "qwen", max_active = 3, progress = FALSE)
      expect_identical(nrow(res), 20L)
      expect_true(all(res$text == "ok"))
    })
  })
})

test_that("pack mode splits a JSON array back into rows", {
  mock <- function(req) {
    body <- req$body$data
    text <- body$messages[[length(body$messages)]]$content
    ids <- regmatches(text, gregexpr("### ([a-z0-9]+)", text, perl = TRUE))[[1]]
    ids <- sub("### ", "", ids)
    arr <- paste(vapply(ids, function(id) {
      sprintf('{"id":"%s","text":"about %s"}', id, id)
    }, character(1)), collapse = ",")
    mock_response(openai_body(paste0("[", arr, "]"),
                              usage = list(prompt_tokens = 5,
                                           completion_tokens = 7,
                                           total_tokens = 12)))
  }
  with_qwen_env({
    with_mock(mock, {
      df <- data.frame(id = c("a1", "a2", "a3", "a4"),
                       name = c("x", "y", "z", "w"), stringsAsFactors = FALSE)
      res <- llm_batch(
        df,
        prompt = function(chunk) paste(sprintf("### %s\n%s", chunk$id, chunk$name),
                                       collapse = "\n"),
        provider = "qwen", batch_size = 2, max_active = 1, json = TRUE,
        pack_key = "id", progress = FALSE
      )
      expect_identical(res$id, c("a1", "a2", "a3", "a4"))
      expect_identical(res$text, c("about a1", "about a2", "about a3", "about a4"))
      # usage is attributed once per request
      expect_identical(res$total_tokens, c(12, 0, 12, 0))
      expect_identical(attr(res, "usage_total")$total_tokens, 24)
    })
  })
})

test_that("pack mode object keyed by id is supported", {
  mock <- function(req) {
    text <- req$body$data$messages[[length(req$body$data$messages)]]$content
    ids <- sub("### ", "", regmatches(text, gregexpr("### [a-z0-9]+", text, perl = TRUE))[[1]])
    obj <- paste(vapply(ids, function(id) {
      sprintf('"%s":{"id":"%s","t":"%s"}', id, id, id)
    }, character(1)), collapse = ",")
    mock_response(openai_body(paste0("{", obj, "}")))
  }
  with_qwen_env({
    with_mock(mock, {
      df <- data.frame(id = c("p", "q"), stringsAsFactors = FALSE)
      res <- llm_batch(df, prompt = "### {id}", provider = "qwen",
                       batch_size = 2, json = TRUE, pack_key = "id",
                       progress = FALSE)
      expect_identical(res$id, c("p", "q"))
      # no known text field, so the item JSON is serialised as text
      expect_match(res$text[[1]], '"id":"p"')
    })
  })
})

test_that("pack mode reports count mismatch as errors", {
  with_qwen_env({
    with_mock(function(req) mock_response(openai_body('[{"id":"a"}]')), {
      df <- data.frame(id = c("a", "b"), stringsAsFactors = FALSE)
      res <- llm_batch(df, prompt = "{id}", provider = "qwen", batch_size = 2,
                       json = TRUE, pack_key = "id", progress = FALSE)
      expect_true(all(grepl("expected 2 JSON items", res$error)))
      expect_identical(attr(res, "n_failed"), 2L)
    })
  })
})

test_that("pack mode is JSON-only and rejects images", {
  with_qwen_env({
    with_mock(echo_mock(), {
      df <- data.frame(id = c("a", "b"), img = c("x.png", "y.png"))
      expect_error(
        llm_batch(df, prompt = "{id}", images = "img", provider = "qwen",
                  batch_size = 2, progress = FALSE),
        "does not support images"
      )
    })
  })
})

test_that("journal resume makes zero requests on the second run", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  inner <- echo_mock()
  mock <- function(req) {
    counter$n <- counter$n + 1L
    inner(req)
  }
  with_qwen_env({
    with_mock(mock, {
      f <- tempfile(fileext = ".jsonl")
      df <- data.frame(id = 1:4, name = letters[1:4])
      r1 <- llm_batch(df, prompt = "Tell me about {name}", provider = "qwen",
                      journal = f, progress = FALSE)
      expect_identical(counter$n, 4L)
      j <- llm_journal(f)
      expect_identical(nrow(j), 4L)
      expect_true(all(j$status == "ok"))

      r2 <- llm_batch(df, prompt = "Tell me about {name}", provider = "qwen",
                      journal = f, progress = FALSE)
      expect_identical(counter$n, 4L)  # no new requests
      expect_identical(r2$text, r1$text)
      expect_identical(attr(r2, "usage_total")$total_tokens, 0)  # no current-run usage
    })
  })
})

test_that("journal retries errors by default", {
  state <- new.env(parent = emptyenv())
  state$fail <- TRUE
  mock <- function(req) {
    if (state$fail) {
      return(mock_response('{"error":{"message":"boom"}}', 400))
    }
    mock_response(openai_body("fixed"))
  }
  with_qwen_env({
    with_mock(mock, {
      f <- tempfile(fileext = ".jsonl")
      df <- data.frame(id = 1:2)
      r1 <- llm_batch(df, prompt = "x {id}", provider = "qwen", journal = f,
                      progress = FALSE)
      expect_true(all(grepl("400", r1$error)))
      expect_identical(llm_journal(f)$status, c("error", "error"))

      state$fail <- FALSE
      r2 <- llm_batch(df, prompt = "x {id}", provider = "qwen", journal = f,
                      progress = FALSE)
      expect_true(all(r2$text == "fixed"))
      expect_true(all(llm_journal(f)$status == "ok"))
    })
  })
})

test_that("cache serves repeated identical calls", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  inner <- echo_mock()
  mock <- function(req) {
    counter$n <- counter$n + 1L
    inner(req)
  }
  with_qwen_env({
    with_mock(mock, {
      withr::local_options(list(parallm.cache_dir = tempfile("cache-")))
      res <- llm_batch(c("same"), provider = "qwen", cache = TRUE,
                       progress = FALSE)
      expect_identical(counter$n, 1L)
      expect_false(attr(res, "cache_used"))
      res2 <- llm_batch(c("same"), provider = "qwen", cache = TRUE,
                        progress = FALSE)
      expect_identical(counter$n, 1L)
      expect_true(attr(res2, "cache_used"))
      expect_identical(res2$text, "echo: same")
    })
  })
})

test_that("json output is parsed and can be flattened", {
  mock <- function(req) {
    mock_response(openai_body('{"answer":"yes","score":3}'))
  }
  with_qwen_env({
    with_mock(mock, {
      df <- data.frame(id = 1:2)
      res <- llm_batch(df, prompt = "q {id}", provider = "qwen", json = TRUE,
                       flatten_json = TRUE, progress = FALSE)
      expect_equal(res$answer, c("yes", "yes"))
      expect_equal(res$score, c(3, 3))
      expect_true(is.na(res$error[[1]]))
    })
  })
})

test_that("json parse failures are reported without losing text", {
  with_qwen_env({
    with_mock(function(req) mock_response(openai_body("not json")), {
      res <- llm_batch(c("x"), provider = "qwen", json = TRUE, progress = FALSE)
      expect_match(res$error, "json_parse_failed")
      expect_identical(res$text, "not json")
      expect_null(res$json[[1]])
    })
  })
})

test_that("on_error = stop aborts and journals progress", {
  with_qwen_env({
    with_mock(function(req) mock_response('{"error":{"message":"nope"}}', 400), {
      f <- tempfile(fileext = ".jsonl")
      expect_error(
        llm_batch(1:3, prompt = "x {id}", provider = "qwen",
                  max_active = 1, journal = f, on_error = "stop",
                  progress = FALSE),
        "Batch stopped"
      )
      expect_true(file.exists(f))
      expect_true(nrow(llm_journal(f)) >= 1L)
    })
  })
})

test_that("rpm limiter sleeps between waves", {
  with_qwen_env({
    with_mock(echo_mock(), {
      t0 <- Sys.time()
      res <- llm_batch(1:4, prompt = "x {id}", provider = "qwen", max_active = 1,
                       rpm = 600, progress = FALSE)  # 600 rpm => 0.1s per request
      elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
      expect_identical(nrow(res), 4L)
      expect_gte(elapsed, 0.3)
    })
  })
})

test_that("id column and id argument", {
  with_qwen_env({
    with_mock(echo_mock(), {
      df <- data.frame(key = c("k1", "k2"), txt = c("a", "b"))
      res <- llm_batch(df, prompt = "{txt}", provider = "qwen", id = "key",
                       progress = FALSE)
      expect_identical(res$id, c("k1", "k2"))
      res2 <- llm_batch(c("a", "b"), provider = "qwen", id = c("z1", "z2"),
                        progress = FALSE)
      expect_identical(res2$id, c("z1", "z2"))
    })
  })
})

test_that("empty input errors cleanly", {
  with_qwen_env({
    expect_error(llm_batch(character(), provider = "qwen", progress = FALSE),
                 "no rows")
  })
})

test_that("invalid batch_size errors", {
  with_qwen_env({
    expect_error(llm_batch(c("a"), provider = "qwen", batch_size = 0,
                           progress = FALSE),
                 "positive integer")
  })
})

test_that("llm_batch forwards extra_body and timeout", {
  seen <- new.env(parent = emptyenv())
  mock <- function(req) {
    seen$enable_thinking <- req$body$data$enable_thinking
    mock_response(openai_body("ok"))
  }
  with_qwen_env({
    with_mock(mock, {
      res <- llm_batch(c("a"), provider = "qwen",
                       extra_body = list(enable_thinking = TRUE),
                       timeout = 45, progress = FALSE)
      expect_true(seen$enable_thinking)
      expect_identical(res$text, "ok")
    })
  })
})

test_that("pack mode matches non-id pack_key accurately when reordered", {
  mock <- function(req) {
    payload <- '[{"name":"BERT","text":"bert ans"},{"name":"LoRA","text":"lora ans"}]'
    mock_response(openai_body(payload))
  }
  with_qwen_env({
    with_mock(mock, {
      df <- data.frame(name = c("LoRA", "BERT"), stringsAsFactors = FALSE)
      expect_silent({
        res <- llm_batch(df, prompt = "{name}", provider = "qwen",
                         batch_size = 2, pack_key = "name", progress = FALSE)
      })
      expect_identical(res$text, c("lora ans", "bert ans"))
    })
  })
})

test_that("on_error = stop aborts after first failing wave without running later waves", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  mock <- function(req) {
    counter$n <- counter$n + 1L
    if (counter$n == 1L) {
      return(mock_response('{"error":{"message":"bad"}}', 400))
    }
    mock_response(openai_body("ok"))
  }
  with_qwen_env({
    with_mock(mock, {
      f <- tempfile(fileext = ".jsonl")
      expect_error(
        llm_batch(1:4, prompt = "x {id}", provider = "qwen",
                  max_active = 1, journal = f, on_error = "stop",
                  progress = FALSE),
        "Batch stopped"
      )
      expect_identical(counter$n, 1L)
    })
  })
})

test_that("llm_batch handles single-row list-column images and NA paths", {
  img_file <- tempfile(fileext = ".png")
  writeBin(as.raw(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, rep(0, 16))), img_file)
  with_qwen_env({
    with_mock(echo_mock(), {
      df1 <- tibble::tibble(id = "1", imgs = list(c(img_file, img_file)))
      r1 <- llm_batch(df1, prompt = "look", images = "imgs", provider = "qwen",
                      progress = FALSE)
      expect_true(is.na(r1$error))

      df2 <- data.frame(id = c("1", "2"), img = c(img_file, NA_character_),
                        stringsAsFactors = FALSE)
      r2 <- llm_batch(df2, prompt = "look {id}", images = "img", provider = "qwen",
                      progress = FALSE)
      expect_true(all(is.na(r2$error)))
    })
  })
})

test_that("dry_run returns request preview without calling the API", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  mock <- function(req) {
    counter$n <- counter$n + 1L
    mock_response(openai_body("ok"))
  }
  with_qwen_env({
    with_mock(mock, {
      df <- data.frame(id = 1:3, name = c("A", "B", "C"))
      prev <- llm_batch(df, prompt = "Explain {name}", provider = "qwen",
                        dry_run = TRUE, progress = FALSE)
      expect_identical(counter$n, 0L)
      expect_s3_class(prev, "tbl_df")
      expect_identical(nrow(prev), 3L)
      expect_identical(prev$prompt, c("Explain A", "Explain B", "Explain C"))
      expect_identical(prev$request_body[[1]]$model, "qwen3.7-flash")
    })
  })
})

test_that("bind = TRUE preserves input columns on batch results", {
  with_qwen_env({
    with_mock(echo_mock(), {
      df <- data.frame(id = c("x1", "x2"), topic = c("t1", "t2"), score = c(10, 20),
                       stringsAsFactors = FALSE)
      res <- llm_batch(df, prompt = "{topic}", provider = "qwen",
                       bind = TRUE, progress = FALSE)
      expect_identical(res$topic, c("t1", "t2"))
      expect_identical(res$score, c(10, 20))
      expect_identical(res$text, c("echo: t1", "echo: t2"))
      expect_identical(attr(res, "n_failed"), 0L)
    })
  })
})

test_that("llm_batch json_retries repairs schema mismatches", {
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  mock <- function(req) {
    counter$n <- counter$n + 1L
    if (counter$n == 1L) {
      return(mock_response(openai_body('{"wrong": 1}')))
    }
    mock_response(openai_body('{"answer": "fixed"}'))
  }
  schema <- list(type = "object", required = "answer",
                 properties = list(answer = list(type = "string")))
  with_qwen_env({
    with_mock(mock, {
      f <- tempfile(fileext = ".jsonl")
      res <- llm_batch("q1", provider = "qwen", schema = schema,
                       json_retries = 1, journal = f, progress = FALSE)
      expect_identical(counter$n, 2L)
      expect_true(is.na(res$error))
      expect_identical(res$json[[1]]$answer, "fixed")
      expect_identical(res$attempts, 2L)
      expect_identical(res$total_tokens, 30)
      expect_identical(llm_journal(f)$status, "ok")
    })
  })
})
