# Images and messages --------------------------------------------------------

image_base64 <- function(path) {
  h <- hash_file(path)
  cached <- .parallm_env$image_cache[[h]]
  if (!is.null(cached)) return(cached)

  check_image_size(path)
  info <- list(
    base64 = jsonlite::base64_enc(read_binary(path)),
    media_type = sniff_image_mime(path),
    hash = h
  )
  # Keep the session cache bounded so large multimodal batches do not exhaust RAM.
  if (length(.parallm_env$image_cache) >= 64L) {
    rm(list = ls(.parallm_env$image_cache), envir = .parallm_env$image_cache)
  }
  .parallm_env$image_cache[[h]] <- info
  info
}

#' Create an image input
#'
#' Accepts a local file path or an `http(s)://` / `data:` URL. Local files are
#' read once per session and base64-encoded lazily.
#'
#' @param x File path or URL.
#' @param detail Image detail hint for OpenAI-compatible providers
#'   (`"auto"`, `"low"`, `"high"`).
#' @return An image specification used by [llm_message()] and [llm_chat()].
#' @export
#' @examples
#' \dontrun{
#' img <- llm_image("chart.png")
#' llm_chat("Describe this chart.", images = list(img))
#' }
llm_image <- function(x, detail = "auto") {
  if (!is_nonempty_string(x)) cli::cli_abort("{.arg x} must be one image path or URL.")
  if (is_url(x)) {
    return(structure(
      list(url = x, path = NULL, media_type = NULL, hash = rlang::hash(x),
           detail = detail),
      class = "parallm_image"
    ))
  }
  if (!file.exists(x)) {
    cli::cli_abort("Image file not found: {.path {x}}.")
  }
  mime <- sniff_image_mime(x)
  if (is.null(mime)) {
    cli::cli_abort("Unsupported image type: {.path {basename(x)}}.")
  }
  structure(
    list(url = NULL, path = normalizePath(x, mustWork = FALSE),
         media_type = mime, hash = hash_file(x), detail = detail),
    class = "parallm_image"
  )
}

#' @export
print.parallm_image <- function(x, ...) {
  if (!is.null(x$url)) {
    cli::cli_text("<parallm_image> url {.url {x$url}}")
  } else {
    cli::cli_text("<parallm_image> {.path {basename(x$path)}} ({x$media_type}, hash {substr(x$hash, 1, 8)})")
  }
  invisible(x)
}

#' Normalise a list of images
#'
#' @param x A character vector of paths/URLs, a single `parallm_image`, or a
#'   list of them.
#' @param detail Detail hint applied to plain paths.
#' @return A list of `parallm_image` objects.
#' @export
llm_image_batch <- function(x, detail = "auto") {
  if (inherits(x, "parallm_image")) return(list(x))
  if (is.null(x)) return(list())
  if (is.character(x)) return(lapply(x, llm_image, detail = detail))
  if (is.list(x)) {
    return(lapply(x, function(el) {
      if (inherits(el, "parallm_image")) el else llm_image(el, detail = detail)
    }))
  }
  cli::cli_abort("Unsupported {.arg images} specification.")
}

#' Create a message
#'
#' A provider-neutral message. The request builder converts it to the format
#' required by the selected provider.
#'
#' @param role `"system"`, `"user"` or `"assistant"`.
#' @param text Text content.
#' @param images Optional images (paths, URLs, or `parallm_image` objects).
#' @return A `parallm_message` object.
#' @export
#' @examples
#' m <- llm_message("user", "Summarise this.", images = NULL)
llm_message <- function(role = "user", text = NULL, images = NULL) {
  role <- match.arg(role, c("system", "user", "assistant"))
  structure(
    list(role = role, text = text %||% "", images = llm_image_batch(images)),
    class = "parallm_message"
  )
}

#' @export
print.parallm_message <- function(x, ...) {
  cli::cli_text("<parallm_message> role {.val {x$role}}, {nchar(x$text)} chars, {length(x$images)} image(s)")
  invisible(x)
}

#' Append a response or turn to a message history
#'
#' Helper for multi-turn conversations with [llm_chat()]. Appends the assistant's
#' text from `response` (if supplied) and an optional follow-up user message.
#'
#' @param messages Existing message list (or `NULL` to start a new history),
#'   a single `parallm_message`, or OpenAI-style message list.
#' @param response Optional `parallm_response` from a previous [llm_chat()] call.
#' @param prompt Optional next user prompt string.
#' @param images Optional images for the next user turn.
#' @return A list of `parallm_message` objects.
#' @export
#' @examples
#' \dontrun{
#' r1 <- llm_chat("Hello!", provider = "qwen")
#' msgs <- llm_append(list(llm_message("user", "Hello!")), r1,
#'                    prompt = "Now give an example.")
#' r2 <- llm_chat(messages = msgs, provider = "qwen")
#' }
llm_append <- function(messages = NULL, response = NULL, prompt = NULL,
                       images = NULL) {
  msgs <- if (is.null(messages)) {
    list()
  } else if (inherits(messages, "parallm_message")) {
    list(messages)
  } else if (is.list(messages)) {
    if (!is.null(messages$role)) messages <- list(messages)
    lapply(messages, normalize_one_message)
  } else {
    cli::cli_abort("{.arg messages} must be NULL, a {.fun llm_message}, or a list of messages.")
  }

  if (!is.null(response)) {
    if (!inherits(response, "parallm_response")) {
      cli::cli_abort("{.arg response} must be a {.cls parallm_response} object.")
    }
    if (is.null(response$text) || is.na(response$text) || !nzchar(response$text)) {
      cli::cli_abort("Cannot append a {.cls parallm_response} with empty text.")
    }
    msgs <- c(msgs, list(llm_message("assistant", response$text)))
  }

  if (!is.null(prompt) || !is.null(images)) {
    if (!is.null(prompt) && !is_nonempty_string(prompt)) {
      cli::cli_abort("{.arg prompt} must be a single non-empty string.")
    }
    msgs <- c(msgs, list(llm_message("user", prompt %||% "", images = images)))
  }

  msgs
}

# Convert user-supplied messages (character, OpenAI-style lists, neutral
# messages) into a list of neutral messages.
normalize_messages <- function(prompt = NULL, system = NULL, messages = NULL,
                               images = NULL) {
  msgs <- list()

  if (!is.null(messages)) {
    if (is.character(messages)) {
      msgs <- list(llm_message("user", paste(messages, collapse = "\n")))
    } else if (inherits(messages, "parallm_message")) {
      msgs <- list(messages)
    } else if (is.list(messages)) {
      # A single OpenAI-style message?
      if (!is.null(messages$role)) messages <- list(messages)
      msgs <- lapply(messages, normalize_one_message)
    } else {
      cli::cli_abort("{.arg messages} must be a character vector, a list of messages, or {.fun llm_message} objects.")
    }
  }

  if (!is.null(system)) {
    sys_msgs <- if (is.character(system)) {
      list(llm_message("system", paste(system, collapse = "\n")))
    } else if (inherits(system, "parallm_message")) {
      list(system)
    } else if (is.list(system)) {
      lapply(system, normalize_one_message)
    } else {
      cli::cli_abort("{.arg system} must be a string or message.")
    }
    msgs <- c(sys_msgs, msgs)
  }

  if (!is.null(prompt)) {
    if (!is_nonempty_string(prompt)) {
      cli::cli_abort("{.arg prompt} must be a single string.")
    }
    user <- llm_message("user", prompt)
  } else {
    user <- NULL
  }
  imgs <- if (!is.null(images)) llm_image_batch(images) else list()
  if (length(imgs)) {
    if (is.null(user) && is.null(prompt)) {
      # Attach images to the last user message if there is one.
      idx <- rev(which(vapply(msgs, function(m) identical(m$role, "user"), logical(1))))
      if (length(idx)) {
        msgs[[idx[[1]]]]$images <- c(msgs[[idx[[1]]]]$images, imgs)
      } else {
        user <- llm_message("user", "", images = imgs)
      }
    } else if (is.null(user)) {
      user <- llm_message("user", "", images = imgs)
    } else {
      user <- llm_message("user", prompt, images = imgs)
    }
  }
  if (!is.null(user)) msgs <- c(msgs, list(user))

  if (!length(msgs)) {
    cli::cli_abort("No messages to send: supply {.arg prompt} or {.arg messages}.")
  }
  msgs
}

normalize_one_message <- function(m) {
  if (inherits(m, "parallm_message")) return(m)
  if (!is.list(m) || is.null(m$role)) {
    cli::cli_abort("Each message must be a list with {.field role} and {.field content}, or a {.fun llm_message} object.")
  }
  role <- m$role
  content <- m$content %||% m$text %||% ""
  images <- list()
  if (is.list(content)) {
    text_parts <- character()
    for (block in content) {
      if (is.list(block) && identical(block$type, "text")) {
        text_parts <- c(text_parts, as.character(block$text %||% ""))
      } else if (is.list(block) && identical(block$type, "image_url")) {
        u <- block$image_url$url %||% ""
        if (nzchar(u)) images <- c(images, list(llm_image(u)))
      } else if (is.character(block)) {
        text_parts <- c(text_parts, block)
      }
    }
    content <- paste(text_parts, collapse = "")
  }
  if (length(images)) {
    llm_message(role, as.character(content), images = images)
  } else {
    llm_message(role, as.character(content))
  }
}

# Provider-specific message conversion ---------------------------------------

image_data_uri <- function(img) {
  if (!is.null(img$url)) return(img$url)
  info <- image_base64(img$path)
  paste0("data:", info$media_type, ";base64,", info$base64)
}

message_image_hashes <- function(msgs) {
  unlist(lapply(msgs, function(m) vapply(m$images, function(i) i$hash, character(1))))
}

as_openai_messages <- function(msgs) {
  lapply(msgs, function(m) {
    if (length(m$images) == 0L) {
      return(list(role = m$role, content = m$text))
    }
    blocks <- if (nzchar(m$text)) list(list(type = "text", text = m$text)) else list()
    for (img in m$images) {
      blocks <- c(blocks, list(list(
        type = "image_url",
        image_url = list(url = image_data_uri(img), detail = img$detail)
      )))
    }
    list(role = m$role, content = blocks)
  })
}

as_anthropic_messages <- function(msgs) {
  system_text <- paste(vapply(
    Filter(function(m) identical(m$role, "system"), msgs),
    function(m) m$text, character(1)
  ), collapse = "\n")
  chat <- Filter(function(m) !identical(m$role, "system"), msgs)
  converted <- lapply(chat, function(m) {
    if (length(m$images) == 0L) {
      return(list(role = m$role, content = m$text))
    }
    blocks <- lapply(m$images, function(img) {
      if (!is.null(img$url) && grepl("^data:", img$url, ignore.case = TRUE)) {
        m_uri <- regmatches(
          img$url,
          regexec("^data:([^;,]+)(?:;[^,]*)?;base64,(.*)$", img$url,
                  perl = TRUE, ignore.case = TRUE)
        )[[1]]
        if (length(m_uri) < 3L || !nzchar(m_uri[2]) || !nzchar(m_uri[3])) {
          cli::cli_abort("Anthropic requires base64 image data URIs (data:<mime>;base64,...).")
        }
        return(list(type = "image", source = list(
          type = "base64", media_type = m_uri[2], data = m_uri[3]
        )))
      }
      if (!is.null(img$url)) {
        cli::cli_abort(c(
          "Anthropic requires base64 image data, not a URL.",
          "i" = "Download the image first and pass the local path."
        ))
      }
      info <- image_base64(img$path)
      list(type = "image", source = list(
        type = "base64", media_type = info$media_type, data = info$base64
      ))
    })
    if (nzchar(m$text)) {
      blocks <- c(blocks, list(list(type = "text", text = m$text)))
    }
    list(role = m$role, content = blocks)
  })
  list(system = system_text, messages = converted)
}
