# Internal state -------------------------------------------------------------

.parallm_env <- new.env(parent = emptyenv())
.parallm_env$custom_providers <- list()
.parallm_env$warned <- character()
.parallm_env$image_cache <- new.env(parent = emptyenv())
.parallm_env$last_request <- NULL

# Small helpers --------------------------------------------------------------

is_nonempty_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

is_flag <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)

compact_list <- function(x) {
  x[!vapply(x, is.null, logical(1))]
}

# Drop NULL entries (recursively at the top level) so callers can remove
# provider defaults by setting them to NULL.
drop_nulls <- function(x) {
  if (!is.list(x)) return(x)
  x <- x[!vapply(x, is.null, logical(1))]
  x
}

# Merge body defaults with user overrides. A NULL override removes the field.
merge_extra_body <- function(base, over) {
  if (is.null(base)) base <- list()
  if (is.null(over)) over <- list()
  for (nm in names(over)) {
    if (is.null(over[[nm]])) base[[nm]] <- NULL else base[[nm]] <- over[[nm]]
  }
  base
}

warn_once <- function(key, message) {
  if (key %in% .parallm_env$warned) return(invisible(FALSE))
  .parallm_env$warned <- c(.parallm_env$warned, key)
  cli::cli_warn(message)
  invisible(TRUE)
}

truncate_text <- function(x, n = 800) {
  if (is.null(x) || length(x) == 0) return("")
  x <- paste(as.character(x), collapse = "\n")
  if (nchar(x, type = "chars") <= n) return(x)
  paste0(substr(x, 1, n), "...")
}

url_join <- function(base, path) {
  base <- sub("/+$", "", base)
  path <- sub("^/+", "", path)
  paste0(base, "/", path)
}

`%||%` <- rlang::`%||%`

# Time helpers ---------------------------------------------------------------

backoff_time <- function(attempt, retry_wait = c(2, 5, 10), retry_after = NULL) {
  base <- if (length(retry_wait) == 0L) 2 else retry_wait[min(attempt, length(retry_wait))]
  if (is.null(base) || is.na(base)) base <- 2
  wait <- base * 2^(attempt - 1)
  wait <- min(wait, 30)
  jitter <- stats::runif(1, 0, min(1, wait * 0.3))
  if (!is.null(retry_after) && is.finite(retry_after)) {
    wait <- max(wait, retry_after)
  }
  wait + jitter
}

sleep_seconds <- function(x) {
  if (is.null(x) || is.na(x) || x <= 0) return(invisible(NULL))
  Sys.sleep(x)
  invisible(NULL)
}

# File / image helpers -------------------------------------------------------

image_mime <- function(path) {
  ext <- tolower(tools::file_ext(path))
  switch(
    ext,
    jpg = "image/jpeg", jpeg = "image/jpeg", png = "image/png",
    webp = "image/webp", gif = "image/gif", bmp = "image/bmp",
    NULL
  )
}

# Detect common image types from magic bytes; falls back to the extension.
sniff_image_mime <- function(path) {
  sig <- tryCatch(readBin(path, "raw", n = 12L), error = function(e) raw(0))
  has_sig <- function(bytes) {
    length(sig) >= length(bytes) && all(sig[seq_along(bytes)] == as.raw(bytes))
  }
  if (has_sig(c(0xFF, 0xD8, 0xFF))) return("image/jpeg")
  if (has_sig(c(0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A))) return("image/png")
  if (has_sig(c(0x47, 0x49, 0x46, 0x38, 0x39, 0x61)) ||
      has_sig(c(0x47, 0x49, 0x46, 0x38, 0x37, 0x61))) return("image/gif")
  if (has_sig(c(0x42, 0x4D))) return("image/bmp")
  if (has_sig(c(0x52, 0x49, 0x46, 0x46)) &&
      length(sig) >= 12 && all(sig[9:12] == as.raw(c(0x57, 0x45, 0x42, 0x50)))) {
    return("image/webp")
  }
  image_mime(path)
}

is_url <- function(x) {
  is.character(x) && length(x) == 1L && grepl("^(https?|data):", x, ignore.case = TRUE)
}

hash_file <- function(path) {
  digest::digest(file = path, algo = "xxhash64", serialize = FALSE)
}

read_binary <- function(path) {
  size <- file.size(path)
  if (is.na(size)) cli::cli_abort("Cannot read image {.path {path}}.")
  readBin(path, what = "raw", n = size)
}

check_image_size <- function(path) {
  size <- file.size(path)
  if (is.na(size)) cli::cli_abort("Cannot read image {.path {path}}.")
  if (size > 40 * 1024^2) {
    cli::cli_abort("Image {.path {basename(path)}} is larger than 40 MB; resize it first.")
  }
  if (size > 15 * 1024^2) {
    warn_once(paste0("size:", hash_file(path)),
              "Image {.path {basename(path)}} is {round(size / 1024^2, 1)} MB; requests may be slow.")
  }
  size
}

# Response helpers ----------------------------------------------------------

resp_is_response <- function(x) inherits(x, "httr2_response")

resp_status_any <- function(x) {
  if (resp_is_response(x)) return(httr2::resp_status(x))
  status <- x$status
  if (is.null(status)) return(NA_integer_)
  as.integer(status)
}

resp_body_text_any <- function(x) {
  if (resp_is_response(x)) {
    return(tryCatch(httr2::resp_body_string(x), error = function(e) ""))
  }
  body <- tryCatch(httr2::resp_body_string(x$resp), error = function(e) "")
  if (is.null(body) || length(body) == 0) body <- ""
  body
}

resp_body_any <- function(x) {
  txt <- resp_body_text_any(x)
  if (!nzchar(txt)) return(NULL)
  tryCatch(
    jsonlite::fromJSON(txt, simplifyVector = FALSE),
    error = function(e) NULL
  )
}

# Misc -----------------------------------------------------------------------

suggest_id <- function(x, candidates) {
  if (!length(candidates)) return(character())
  d <- utils::adist(x, candidates, ignore.case = TRUE)[1, ]
  candidates[order(d)][seq_len(min(3, length(candidates)))]
}
