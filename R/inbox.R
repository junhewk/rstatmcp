request_inbox <- function(text, platform = desktop_platform(text)) {
  root <- if (platform == "darwin") {
    tryCatch(suppressWarnings(system2("/usr/bin/getconf", "DARWIN_USER_TEMP_DIR",
                                       stdout = TRUE, stderr = FALSE, timeout = 3L)),
             error = function(error) character())
  } else dirname(tempdir())
  if (length(root) != 1L || !is.null(attr(root, "status")) || !dir.exists(root)) return(NULL)
  file.path(normalize_directory(root), "rstatmcp-inbox")
}

# ChatGPT for Windows gives its commands a temporary folder of their own. They can read the
# exchange folder of the open R session, which run.cmd names, but leave calls in their own.
session_inbox <- function(text, path = Sys.getenv("RSTATMCP_INBOX")) {
  if (nzchar(path)) chartr("\\", "/", path) else request_inbox(text)
}

call_inbox <- function(inbox, text, own = request_inbox(text)) {
  if (!is.null(own) && grepl("/packages/openai[.]codex_[^/]+/ac/", tolower(own))) {
    inbox_directory(own, text, create = TRUE)
  } else inbox
}

sandbox_inboxes <- function(root = if (.Platform$OS.type == "windows") Sys.getenv("LOCALAPPDATA") else "") {
  if (!nzchar(root)) return(character())
  containers <- file.path(chartr("\\", "/", root), "Packages", "OpenAI.Codex_*", "AC")
  found <- chartr("\\", "/", Sys.glob(file.path(containers, c("Temp", "*/Temp"), "rstatmcp-inbox")))
  found[!inbox_link(found)]
}

inbox_link <- function(paths) {
  if (.Platform$OS.type == "windows") {
    # Sys.readlink() does not report Windows links or junctions.
    parent <- normalizePath(dirname(paths), winslash = "/", mustWork = FALSE)
    resolved <- normalizePath(paths, winslash = "/", mustWork = FALSE)
    return(tolower(resolved) != tolower(file.path(parent, basename(paths))))
  }
  links <- Sys.readlink(paths)
  !is.na(links) & nzchar(links)
}

inbox_directory <- function(path, text, create = FALSE) {
  if (is.null(path) || isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) {
    stop(simpleError(text$inbox_unavailable))
  }
  if (!file.exists(path)) {
    if (!create) return(NULL)
    dir.create(path, showWarnings = FALSE, mode = "0700")
  }
  if (!dir.exists(path) || inbox_link(path)) {
    stop(simpleError(text$inbox_unavailable))
  }
  if (.Platform$OS.type == "unix") {
    info <- file.info(c(path, tempdir()))
    if (anyNA(info$uid) || info$uid[[1L]] != info$uid[[2L]]) stop(simpleError(text$inbox_unavailable))
    if (!isTRUE(info$mode[1L] == as.octmode("0700")) &&
        !(create && isTRUE(Sys.chmod(path, "0700", use_umask = FALSE)))) {
      stop(simpleError(text$inbox_unavailable))
    }
  }
  path
}

inbox_file <- function(path, limit) {
  if (any(inbox_link(c(dirname(path), path)))) return(FALSE)
  info <- file.info(path, extra_cols = FALSE)
  # Nonempty data files exclude directories and zero-size special files, including FIFOs.
  isFALSE(info$isdir) && !is.na(info$size) && info$size >= 1L && info$size <= limit
}

read_inbox_bytes <- function(path, limit) {
  if (!inbox_file(path, limit)) return(NULL)
  input <- file(path, open = "rb", raw = TRUE, blocking = FALSE)
  on.exit(close(input))
  # A FIFO opened without blocking gives no bytes.
  bytes <- readBin(input, "raw", n = limit + 1L)
  if (length(bytes) && length(bytes) <= limit) bytes
}

session_record_limit <- 1024L
# A reply can contain up to 700,000 base64 characters in addition to its text.
answer_record_limit <- 1024L * 1024L

read_inbox_json <- function(path, limit) {
  tryCatch(suppressWarnings({
    bytes <- read_inbox_bytes(path, limit)
    if (is.null(bytes)) return(NULL)
    value <- jsonlite::parse_json(utf8_text(bytes), simplifyVector = FALSE)
    if (is_json_object(value) && !anyDuplicated(names(value))) value
  }), error = function(error) NULL)
}

write_inbox_json <- function(path, value, limit, text) {
  json <- encode_json(value)
  if (nchar(enc2utf8(json), type = "bytes") + 1L > limit) {
    stop(simpleError(text$inbox_unavailable))
  }
  write_queue_json(path, json, text)
}

read_inbox_session <- function(inbox) {
  value <- read_inbox_json(file.path(inbox, "session.json"), session_record_limit)
  token <- value[["token"]]
  pid <- value[["pid"]]
  if (is_json_string(token) && grepl("^[a-f0-9]{32}\\z", token, perl = TRUE) &&
      is_json_number(pid) && pid == trunc(pid) && pid >= 1 && pid <= .Machine$integer.max) {
    value
  }
}

session_marker <- function(inbox, token) file.path(inbox, paste0("live-", token))

session_process_alive <- function(pid) {
  # The ChatGPT sandbox can hide the open R process. On Windows it may also run as another user.
  # Only the session marker counts there.
  if (!identical(Sys.info()[["sysname"]], "Linux")) return(TRUE)
  !is.na(tools::psnice(as.integer(pid)))
}

relay_call <- function(name, arguments, inbox, text, wait = 45, total = 54, sleep = Sys.sleep,
                       outbox = call_inbox(inbox, text)) {
  start <- as.numeric(Sys.time())
  tryCatch({
    inbox <- if (!is.null(inbox)) inbox_directory(inbox, text)
    session <- if (!is.null(inbox)) read_inbox_session(inbox)
    if (is.null(session) || !inbox_file(session_marker(inbox, session$token), session_record_limit) ||
        !session_process_alive(session$pid)) {
      return(tool_content(text$no_live_session, error = TRUE))
    }

    exchange <- tempfile(paste0("call-", session$token, "-"), tmpdir = outbox)
    if (!dir.create(exchange, mode = "0700", showWarnings = FALSE)) {
      stop(simpleError(text$inbox_unavailable))
    }
    on.exit(unlink(exchange, recursive = TRUE, expand = FALSE))
    pending <- file.path(exchange, "call.json")
    claimed <- file.path(exchange, "claimed.json")
    answer <- file.path(exchange, "answer.json")
    claim_by <- start + wait
    reply_by <- start + total
    write_inbox_json(pending, list(name = name, arguments = arguments, claim_by = claim_by,
                                   reply_by = reply_by), mcp_line_limit, text)
    repeat {
      if (file.exists(answer) || isTRUE(nzchar(Sys.readlink(answer), keepNA = TRUE))) {
        result <- read_inbox_json(answer, answer_record_limit)
        if (!is_json_array(result[["content"]])) stop(simpleError(text$inbox_unavailable))
        return(result)
      }
      now <- as.numeric(Sys.time())
      if (now >= claim_by && !file.exists(claimed)) {
        # A rename of call.json can succeed on only one side of this race.
        withdrawn <- suppressWarnings(file.rename(pending, file.path(exchange, "withdrawn.json")))
        if (withdrawn || !file.exists(claimed)) break
      }
      if (now >= reply_by) break
      sleep(0.05)
    }
    tool_content(text$session_busy, error = TRUE)
  }, error = function(error) {
    tool_content(text$inbox_unavailable, error = TRUE)
  })
}
