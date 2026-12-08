.live_state <- new.env(parent = emptyenv())

pause_listener <- function() {
  previous <- .live_state$busy
  .live_state$busy <- TRUE
  function() .live_state$busy <- previous
}

register_live_session <- function(inbox, text) {
  inbox <- inbox_directory(inbox, text, create = TRUE)
  token <- paste0(sprintf("%02x", as.integer(openssl::rand_bytes(16L))), collapse = "")
  marker <- session_marker(inbox, token)
  registered <- FALSE
  on.exit(if (!registered) unlink(marker, expand = FALSE))
  write_queue_json(marker, "{}", text)
  write_inbox_json(file.path(inbox, "session.json"), list(token = token, pid = Sys.getpid()),
                   session_record_limit, text)
  registered <- TRUE
  list(inbox = inbox, token = token, marker = marker)
}

listen_once <- function(session, queue, home, text) {
  if (!identical(read_inbox_session(session$inbox)$token, session$token)) return(FALSE)
  if (isTRUE(.live_state$busy)) return(TRUE)
  pattern <- paste0("^call-", session$token, "-[a-z0-9]+$")
  entries <- list.files(session$inbox, pattern = pattern, full.names = TRUE)
  if (!length(entries)) return(TRUE)
  pending <- file.path(entries, "call.json")
  links <- Sys.readlink(pending)
  waiting <- entries[file.exists(pending) | (!is.na(links) & nzchar(links))]
  if (!length(waiting)) return(TRUE)
  ordered <- waiting[order(file.mtime(waiting), waiting)]
  for (exchange in ordered) {
    if (is.null(inbox_directory(session$inbox, text))) return(FALSE)
    accepted <- tryCatch(inbox_directory(exchange, text), error = function(error) NULL)
    if (is.null(accepted)) next
    claimed <- file.path(exchange, "claimed.json")
    if (file.exists(claimed) || isTRUE(nzchar(Sys.readlink(claimed), keepNA = TRUE)) ||
        !suppressWarnings(file.rename(file.path(exchange, "call.json"), claimed))) next
    call <- read_inbox_json(claimed, mcp_line_limit)
    keep <- identical(read_inbox_session(session$inbox)$token, session$token)
    now <- as.numeric(Sys.time())
    result <- if (!keep) {
      tool_content(text$session_busy, error = TRUE)
    } else if (!is_json_string(call[["name"]]) || !call$name %in% tool_names(text) ||
                  !is_json_number(call[["claim_by"]]) || !is_json_number(call[["reply_by"]])) {
      tool_content(text$inbox_unavailable, error = TRUE)
    } else if (call$claim_by <= now || call$reply_by <= now) {
      tool_content(text$session_busy, error = TRUE)
    } else {
      resume <- pause_listener()
      on.exit(resume())
      call_session_tool(call$name, call[["arguments"]], queue, home, text, deadline = call$reply_by)
    }
    if (dir.exists(exchange)) {
      answer <- file.path(exchange, "answer.json")
      tryCatch(write_inbox_json(answer, result, answer_record_limit, text),
               error = function(error) invisible(NULL))
    }
    return(keep)
  }
  TRUE
}

stop_listener <- function() {
  if (is.function(.live_state$cancel)) .live_state$cancel()
  .live_state$cancel <- NULL
  marker <- .live_state$session$marker
  if (!is.null(marker)) unlink(marker, expand = FALSE)
  .live_state$session <- NULL
  invisible(NULL)
}

schedule_listener <- function(session, queue, home, text) {
  poll <- function() {
    if (!identical(.live_state$session$token, session$token)) return(invisible(NULL))
    keep <- tryCatch(listen_once(session, queue, home, text),
                     error = function(error) TRUE, interrupt = function(error) TRUE)
    if (keep) {
      .live_state$cancel <- later::later(poll, delay = 0.5, loop = later::global_loop())
    } else {
      stop_listener()
      cat(text$session_replaced, "\n", sep = "")
    }
    invisible(NULL)
  }
  .live_state$cancel <- later::later(poll, delay = 0.5, loop = later::global_loop())
}

.onAttach <- function(libname, pkgname) {
  if (!interactive()) return(invisible(NULL))
  text <- install_text()
  queue <- queue_directory()
  home <- os_home(list(platform = desktop_platform(text), text = text))
  session <- tryCatch(register_live_session(request_inbox(text), text), error = function(error) NULL)
  if (is.null(session)) {
    packageStartupMessage(text$inbox_unavailable)
    return(invisible(NULL))
  }
  .live_state$session <- session
  reg.finalizer(.live_state, function(state) {
    marker <- state$session$marker
    if (!is.null(marker)) unlink(marker, expand = FALSE)
  }, onexit = TRUE)
  schedule_listener(session, queue, home, text)
  packageStartupMessage(text$session_ready)
  dataset <- tryCatch(read_dataset(queue, text), error = function(error) NULL)
  if (is.null(dataset)) packageStartupMessage(text$choose_data)
  invisible(NULL)
}

.onDetach <- function(libpath) stop_listener()
