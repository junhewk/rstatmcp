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

listen_once <- function(session, queue, home, text = ai_text(), user = user_text(),
                        sandboxes = sandbox_inboxes()) {
  if (!identical(read_inbox_session(session$inbox)$token, session$token)) return(FALSE)
  if (isTRUE(.live_state$busy)) return(TRUE)
  pattern <- paste0("^call-", session$token, "-[a-z0-9]+$")
  entries <- list.files(c(session$inbox, sandboxes), pattern = pattern, full.names = TRUE)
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
      call_session_tool(call$name, call[["arguments"]], queue, home, text, deadline = call$reply_by, user = user)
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

later_timer <- function(poll) function() later::later(poll, delay = 0.5, loop = later::global_loop())

tcl_timer <- function(poll) {
  id <- NULL
  # tcltk keeps every callback function, so reuse this one.
  run <- function() {
    # Tcl also runs timers while R code is busy. R is idle if the first active call is
    # the try() that tcltk puts around this function.
    first <- as.list(sys.call(1L))
    idle <- identical(first[[1L]], quote(try)) && is.call(first[[2L]]) && identical(first[[2L]][[1L]], run)
    if (idle) poll() else start()
    invisible(NULL)
  }
  start <- function() {
    id <<- tcltk::tclvalue(tcltk::tcl("after", 500L, run))
    function() invisible(tcltk::tcl("after", "cancel", id))
  }
  start
}

listener_timer <- function() {
  if (requireNamespace("later", quietly = TRUE)) return(later_timer)
  # Windows can block the compiled code that later needs. R for Windows includes tcltk.
  if (.Platform$OS.type == "windows" && requireNamespace("tcltk", quietly = TRUE)) return(tcl_timer)
  NULL
}

schedule_listener <- function(session, queue, home, timer) {
  text <- ai_text()
  poll <- function() {
    if (!identical(.live_state$session$token, session$token)) return(invisible(NULL))
    keep <- tryCatch(listen_once(session, queue, home, text),
                     error = function(error) TRUE, interrupt = function(error) TRUE)
    if (keep) {
      .live_state$cancel <- start()
    } else {
      stop_listener()
      cat(user_text()$session_replaced, "\n", sep = "")
    }
    invisible(NULL)
  }
  start <- timer(poll)
  .live_state$cancel <- start()
}

start_listener <- function(inbox, queue, home, text, timer = listener_timer()) {
  previous <- .live_state$session
  if (!is.null(previous) && identical(previous$inbox, inbox) &&
      identical(read_inbox_session(inbox)$token, previous$token) && file.exists(previous$marker)) {
    return(invisible(TRUE))
  }
  session <- tryCatch(register_live_session(inbox, text), error = function(error) NULL)
  if (is.null(session)) return(invisible(FALSE))
  stop_listener()
  .live_state$session <- session
  if (!isTRUE(.live_state$has_finalizer)) {
    reg.finalizer(.live_state, function(state) {
      marker <- state$session$marker
      if (!is.null(marker)) unlink(marker, expand = FALSE)
    }, onexit = TRUE)
    .live_state$has_finalizer <- TRUE
  }
  schedule_listener(session, queue, home, timer)
  invisible(TRUE)
}

complete_data_session <- function(queue, text, data_dir = tools::R_user_dir(package_name(), "data"),
                                  inbox = request_inbox(text),
                                  home = os_home(list(platform = desktop_platform(text), text = text))) {
  if (unlink(file.path(data_dir, c("vault", "queue")), recursive = TRUE, expand = FALSE) != 0L) {
    message(text$legacy_cleanup_failed)
  }
  tryCatch(refresh_chatgpt_runner(data_dir, home, text), error = function(error) {
    message(text$runner_refresh_failed)
  })
  timer <- listener_timer()
  status <- if (is.null(timer)) {
    text$listener_unavailable
  } else if (start_listener(inbox, queue, home, text, timer)) {
    text$session_ready
  } else text$inbox_unavailable
  cat(status, "\n", sep = "")
  invisible(NULL)
}

.onDetach <- function(libpath) stop_listener()
