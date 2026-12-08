.live_state <- new.env(parent = emptyenv())

pause_listener <- function() {
  previous <- .live_state$busy
  .live_state$busy <- TRUE
  function() .live_state$busy <- previous
}

session_record <- function(data_dir = tools::R_user_dir(package_name(), "data")) {
  file.path(data_dir, "session.json")
}

read_session_record <- function(path) {
  info <- file.info(path, extra_cols = FALSE)
  if (!isFALSE(info$isdir) || is.na(info$size) || info$size < 1L || info$size > 1024L ||
      isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) return(NULL)
  value <- tryCatch(suppressWarnings({
    bytes <- readBin(path, "raw", n = 1025L)
    if (length(bytes) <= 1024L) jsonlite::parse_json(utf8_text(bytes), simplifyVector = FALSE)
  }), error = function(error) NULL)
  if (!is_json_object(value) || anyDuplicated(names(value))) return(NULL)
  port <- value[["port"]]
  token <- value[["token"]]
  pid <- value[["pid"]]
  if (is_json_number(port) && port == trunc(port) && port >= 1L && port <= 65535L &&
      is_json_string(token) && grepl("^[a-f0-9]{32}\\z", token, perl = TRUE) &&
      is_json_number(pid) && pid == trunc(pid) && pid >= 1 && pid <= 4294967295) value
}

with_session_record <- function(path, expr) {
  directory <- enc2utf8(normalize_directory(dirname(path)))
  key <- if (.Platform$OS.type == "windows") {
    digest <- openssl::sha256(charToRaw(enc2utf8(tolower(directory))))
    paste0("Local\\rstatmcp-", as.character(digest))
  } else ""
  .Call(C_with_record_lock, directory, key, function() force(expr))
}

owns_record <- function(session) {
  record <- read_session_record(session$path)
  identical(session$token, record$token) && isTRUE(session$pid == record$pid)
}

release_listener <- function(session) {
  if (session$pid != Sys.getpid()) return(invisible(NULL))
  if (is.function(session$cancel_release)) session$cancel_release()
  later::destroy_loop(session$loop)
  if (!is.null(session$handle)) .Call(C_listener_release, session$handle)
  .live_state$closing[[session$token]] <- NULL
}

stop_listener <- function(session = .live_state$session) {
  if (is.null(session) || session$pid != Sys.getpid() || isTRUE(session$stopped)) return(invisible(NULL))
  suspendInterrupts({
    session$stopped <- TRUE
    if (identical(session, .live_state$session)) .live_state$session <- NULL
    if (!is.null(session$handle)) .Call(C_listener_stop, session$handle)
    if (identical(later::current_loop(), session$loop)) {
      # Release a dispatching loop after its callback has returned.
      .live_state$closing[[session$token]] <- session
      session$cancel_release <- later::later(function() release_listener(session),
                                            loop = later::global_loop())
    } else {
      release_listener(session)
    }
    if (dir.exists(dirname(session$path))) {
      with_session_record(session$path, {
        if (owns_record(session)) unlink(session$path, expand = FALSE)
      })
    }
  })
  invisible(NULL)
}

dispatch_live_call <- function(request, remaining, session, queue, home, ai) {
  if (session$pid != Sys.getpid()) return(NULL)
  previous <- .live_state$dispatching
  .live_state$dispatching <- TRUE
  on.exit(.live_state$dispatching <- previous)
  if (is.null(request) || !owns_record(session)) {
    stop_listener(session)
    cat(user_text()$session_replaced, "\n", sep = "")
    return(NULL)
  }
  deadline <- as.numeric(Sys.time()) + remaining
  if (remaining <= 0 || isTRUE(.live_state$busy)) {
    return(encode_json(tool_content(ai$session_busy, error = TRUE)))
  }
  call <- jsonlite::parse_json(request, simplifyVector = FALSE)
  name <- call[["name"]]
  if (!is_json_string(name) || !name %in% tool_names(ai)) {
    return(encode_json(tool_content(ai$rpc_unknown_tool, error = TRUE)))
  }
  resume <- pause_listener()
  on.exit(resume(), add = TRUE)
  encode_json(call_session_tool(name, call[["arguments"]], queue, home, ai, deadline = deadline))
}

start_listener <- function(path, queue, home, text) {
  if (.live_state$pid != Sys.getpid()) return(invisible(FALSE))
  previous <- .live_state$session
  if (!is.null(previous) && identical(previous$path, path) && owns_record(previous) &&
      isTRUE(.Call(C_listener_running, previous$handle))) return(invisible(TRUE))

  ensure_directory(dirname(path), text)
  session <- new.env(parent = emptyenv())
  session$pid <- Sys.getpid()
  session$path <- path
  session$token <- paste0(sprintf("%02x", as.integer(openssl::rand_bytes(16L))), collapse = "")
  session$loop <- create_loop(parent = later::global_loop())
  ready <- FALSE
  on.exit(if (!ready) stop_listener(session))
  ai <- ai_text()

  suspendInterrupts({
    listener <- .Call(C_listener_start, session$token, session$loop$id,
                      function(request, remaining) dispatch_live_call(request, remaining, session, queue, home, ai))
    session$handle <- listener$handle
    old <- with_session_record(path, {
      record <- read_session_record(path)
      current <- list(port = listener$port, token = session$token, pid = session$pid)
      write_queue_json(path, encode_json(current), text)
      record
    })
    .live_state$session <- session
    ready <- TRUE
    if (!is.null(previous)) stop_listener(previous)
    if (!is.null(old) && !identical(old$token, previous$token)) {
      .Call(C_listener_retire, old$port, old$token)
    }
  })
  invisible(TRUE)
}

complete_data_session <- function(queue, text, data_dir = tools::R_user_dir(package_name(), "data"),
                                  home = os_home(list(platform = desktop_platform(text), text = text))) {
  if (unlink(file.path(data_dir, c("vault", "queue")), recursive = TRUE, expand = FALSE) != 0L) {
    message(text$legacy_cleanup_failed)
  }
  tryCatch(refresh_chatgpt_runner(data_dir, home, text), error = function(error) {
    message(text$runner_refresh_failed)
  })
  started <- tryCatch(start_listener(session_record(data_dir), queue, home, text),
                      error = function(error) FALSE)
  cat(if (started) text$session_ready else text$listener_unavailable, "\n", sep = "")
  invisible(NULL)
}

.onLoad <- function(libname, pkgname) {
  .live_state$pid <- Sys.getpid()
  .live_state$closing <- list()
  reg.finalizer(.live_state, function(state) {
    if (state$pid == Sys.getpid()) {
      tryCatch(stop_listener(state$session), error = function(error) invisible(NULL))
      for (session in state$closing) tryCatch(release_listener(session), error = function(error) invisible(NULL))
    }
  }, onexit = TRUE)
}
.onDetach <- function(libpath) stop_listener()
.onUnload <- function(libpath) {
  stop_listener()
  if (!isTRUE(.live_state$dispatching) && .live_state$pid == Sys.getpid()) {
    for (session in .live_state$closing) release_listener(session)
    library.dynam.unload(package_name(), libpath)
  }
}
