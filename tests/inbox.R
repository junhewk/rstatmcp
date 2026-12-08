library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$user_text("en")
ai <- package_ns$ai_text()

check_relay <- function() {
  text <- ai
  root <- tempfile("relay-test-")
  stopifnot(dir.create(root))
  on.exit(unlink(root, recursive = TRUE))
  inbox <- file.path(root, "exchange")
  queue <- file.path(root, "queue")
  message_text <- function(result) result$content[[1L]]$text
  for (name in package_ns$tool_names(text)) {
    result <- package_ns$relay_call(name, NULL, inbox, text)
    stopifnot(isTRUE(result$isError), identical(message_text(result), text$no_live_session))
  }

  old <- package_ns$register_live_session(inbox, text)
  record <- file.path(inbox, "session.json")
  bytes <- package_ns$read_file_bytes(record)
  stopifnot(identical(package_ns$read_inbox_bytes(record, length(bytes)), bytes),
            is.null(package_ns$read_inbox_bytes(record, length(bytes) - 1L)),
            is.null(package_ns$read_inbox_bytes(inbox, package_ns$session_record_limit)))
  if (.Platform$OS.type == "unix") {
    stopifnot(file.mode(inbox) == as.octmode("0700"),
              all(file.mode(c(old$marker, record)) == as.octmode("0600")))
    if (nzchar(Sys.which("mkfifo"))) {
      fifo <- file.path(inbox, "record.fifo")
      stopifnot(system2("mkfifo", shQuote(fifo)) == 0L,
                is.null(package_ns$read_inbox_bytes(fifo, length(bytes))))
    }
  }
  listen <- function(session) package_ns$listen_once(session, queue, root, text)
  call <- function(session, name, arguments = NULL) {
    package_ns$relay_call(name, arguments, inbox, text, sleep = function(delay) {
      stopifnot(listen(session))
    })
  }
  empty <- call(old, "describe_data")
  stopifnot(identical(message_text(empty),
                      paste(text$connected, text$practice_rule, text$pick_rule, text$language_rule, sep = "\n\n")),
            !length(list.files(inbox, pattern = "^call-")))

  dataset <- list(id = "relay-test", columns = list(score = list(type = "number", range = list(0, 9))))
  package_ns$write_dataset(dataset, queue, text)
  dataset <- package_ns$read_dataset(queue, text)
  result <- call(old, "describe_data")
  stopifnot(identical(message_text(result),
                      paste(package_ns$describe_snapshot(dataset, text), text$practice_rule,
                            text$pick_rule, text$language_rule, sep = "\n\n")))

  resume <- package_ns$pause_listener()
  result <- tryCatch(package_ns$relay_call("request_packages", list(packages = list("stats")),
    inbox, text, wait = 0.15, total = 1, sleep = function(delay) {
      stopifnot(listen(old), !length(package_ns$request_ids(queue)))
      Sys.sleep(delay)
    }), finally = resume())
  stopifnot(isTRUE(result$isError), identical(message_text(result), text$session_busy),
            listen(old), !length(package_ns$request_ids(queue)),
            !length(list.files(inbox, pattern = "^call-")))

  newest <- package_ns$register_live_session(inbox, text)
  stopifnot(!identical(old$token, newest$token), !listen(old))
  result <- call(newest, "request_packages", list(packages = list("stats")))
  stopifnot(identical(message_text(result), sprintf(text$request_queued, 1L)),
            identical(message_text(call(newest, "get_status", list(id = 1L))),
                      sprintf(text$request_waiting, 1L)))

  put <- function() {
    folder <- tempfile(paste0("call-", newest$token, "-"), tmpdir = inbox)
    stopifnot(dir.create(folder, mode = "0700"))
    folder
  }
  expired <- put()
  now <- as.numeric(Sys.time())
  request <- list(name = "request_packages", arguments = list(packages = list("utils")),
                  claim_by = now - 1, reply_by = now + 10)
  package_ns$write_inbox_json(file.path(expired, "call.json"), request, package_ns$mcp_line_limit, text)
  stopifnot(listen(newest), identical(package_ns$request_ids(queue), 1L))
  response <- file.path(expired, "answer.json")
  stopifnot(identical(message_text(package_ns$read_json_file(response)), text$session_busy))

  big <- put()
  writeBin(raw(package_ns$mcp_line_limit + 1L), file.path(big, "call.json"))
  stopifnot(listen(newest), identical(package_ns$request_ids(queue), 1L),
            identical(message_text(package_ns$read_json_file(file.path(big, "answer.json"))),
                      text$inbox_unavailable))

  result <- package_ns$relay_call("describe_data", NULL, inbox, text, sleep = function(delay) {
    folders <- list.files(inbox, pattern = "^call-", full.names = TRUE)
    pending <- folders[file.exists(file.path(folders, "call.json"))]
    stopifnot(length(pending) == 1L)
    writeBin(raw(package_ns$answer_record_limit + 1L), file.path(pending, "answer.json"))
  })
  stopifnot(isTRUE(result$isError), identical(message_text(result), text$inbox_unavailable))

  if (.Platform$OS.type == "unix") {
    unsafe <- file.path(root, "linked-inbox")
    stopifnot(file.symlink(inbox, unsafe))
    result <- package_ns$relay_call("describe_data", NULL, unsafe, text)
    stopifnot(isTRUE(result$isError), identical(message_text(result), text$inbox_unavailable))

    target <- file.path(root, "valid.json")
    request$claim_by <- as.numeric(Sys.time()) + 45
    request$reply_by <- as.numeric(Sys.time()) + 55
    package_ns$write_inbox_json(target, request, package_ns$mcp_line_limit, text)
    folder <- put()
    stopifnot(file.symlink(target, file.path(folder, "call.json")), listen(newest),
              file.exists(target), identical(package_ns$request_ids(queue), 1L),
              identical(message_text(package_ns$read_json_file(file.path(folder, "answer.json"))),
                        text$inbox_unavailable))
    result <- package_ns$relay_call("describe_data", NULL, inbox, text, sleep = function(delay) {
      folders <- list.files(inbox, pattern = "^call-", full.names = TRUE)
      pending <- folders[file.exists(file.path(folders, "call.json"))]
      stopifnot(length(pending) == 1L, file.symlink(target, file.path(pending, "answer.json")))
    })
    stopifnot(isTRUE(result$isError), file.exists(target))
  }
  unlink(newest$marker)
  stopifnot(identical(message_text(package_ns$relay_call("describe_data", NULL, inbox, text)),
                      text$no_live_session))
}

check_relay()

check_saving <- function() {
  previous <- options(rstatmcp.language = "en")
  on.exit(options(previous))
  home <- tempfile("save-session-")
  stopifnot(dir.create(home))
  on.exit({
    package_ns$stop_listener()
    unlink(home, recursive = TRUE)
  }, add = TRUE)
  home <- package_ns$normalize_directory(home)
  inbox <- file.path(home, "exchange")
  queue <- file.path(home, "temporary", "queue")
  data_dir <- file.path(home, "persistent")
  for (folder in c("queue", "vault", "claude", "chatgpt/run")) {
    path <- file.path(data_dir, folder, "old")
    stopifnot(dir.create(dirname(path), recursive = TRUE))
    writeLines(folder, path)
  }
  script <- if (.Platform$OS.type == "windows") "run.cmd" else "run.sh"
  runner <- file.path(data_dir, "chatgpt", "run")
  writeLines("old script", file.path(runner, script))
  writeLines("old launcher", file.path(runner, "launcher.R"))
  original <- file.path(home, "original.csv")
  write.csv(data.frame(score = rep(1:10, each = 20L)), original, row.names = FALSE)
  save <- FALSE
  add <- add_data
  environment(add) <- list2env(list(
    interactive = function() TRUE,
    queue_directory = function() queue,
    add_data_file = function(queue, text) package_ns$add_data_file(queue, text,
      choose_file = function() if (save) original,
      ask = function(prompt) "test password",
      select = function(profiles, id, text) package_ns$prepare_dataset(profiles, id)),
    complete_data_session = function(queue, text) {
      package_ns$complete_data_session(queue, text, data_dir, inbox, home)
    }
  ), parent = package_ns)
  stopifnot(!exists(".onAttach", envir = package_ns, inherits = FALSE),
            length(utils::capture.output(add())) == 0L,
            is.null(package_ns$.live_state$session), !dir.exists(inbox),
            dir.exists(file.path(data_dir, "queue")), file.exists(file.path(data_dir, "vault", "old")),
            identical(readLines(file.path(runner, script)), "old script"))
  save <- TRUE
  messages <- utils::capture.output(add())
  stopifnot(!is.null(package_ns$.live_state$session), file.exists(package_ns$vault_path(queue)),
            !any(file.exists(file.path(data_dir, c("queue", "vault")))),
            identical(readLines(file.path(data_dir, "claude", "old")), "claude"),
            identical(readLines(file.path(runner, "old")), "chatgpt/run"),
            !identical(readLines(file.path(runner, script), warn = FALSE), "old script"),
            !identical(readLines(file.path(runner, "launcher.R")), "old launcher"))
  if (isTRUE(l10n_info()[["UTF-8"]])) stopifnot(tail(messages, 1L) == text$session_ready)
  old <- package_ns$.live_state$session
  result <- package_ns$relay_call("describe_data", NULL, inbox, ai,
    sleep = function(delay) later::run_now(timeoutSecs = 1))
  stopifnot(!isTRUE(result$isError), grepl("score", result$content[[1L]]$text, fixed = TRUE))
  invisible(utils::capture.output(add()))
  stopifnot(identical(package_ns$.live_state$session$token, old$token))

  replacement <- package_ns$register_live_session(inbox, text)
  previous <- utils::capture.output(invisible(later::run_now(timeoutSecs = 1)))
  stopifnot(is.null(package_ns$.live_state$session), file.exists(replacement$marker),
            length(previous) == 1L)
  if (isTRUE(l10n_info()[["UTF-8"]])) stopifnot(identical(previous, text$session_replaced))
}

check_saving()

check_tcl_timer <- function() {
  # A timer that comes due while R code runs must wait.
  polled <- FALSE
  cancel <- package_ns$tcl_timer(function() polled <<- TRUE)()
  Sys.sleep(0.7)
  tcltk::tcl("update")
  cancel()
  stopifnot(!polled, length(strsplit(tcltk::tclvalue(tcltk::tcl("after", "info")), " ")[[1L]]) == 0L)
}
if (!identical(Sys.info()[["sysname"]], "Darwin") && capabilities("tcltk") &&
    suppressWarnings(requireNamespace("tcltk", quietly = TRUE))) check_tcl_timer()

check_sandbox_inbox <- function() {
  root <- tempfile("sandbox-inbox-")
  container <- file.path(root, "Packages", "OpenAI.Codex_test", "AC", "#!sandbox.{1}", "Temp")
  stopifnot(dir.create(container, recursive = TRUE))
  on.exit(unlink(root, recursive = TRUE))
  root <- package_ns$normalize_directory(root)
  inbox <- file.path(root, "rstatmcp-inbox")
  own <- file.path(package_ns$normalize_directory(container), "rstatmcp-inbox")
  ai <- package_ns$ai_text()
  stopifnot(identical(package_ns$session_inbox(ai, "C:\\Temp\\rstatmcp-inbox"), "C:/Temp/rstatmcp-inbox"),
            identical(package_ns$call_inbox(inbox, ai, file.path(root, "other")), inbox),
            length(package_ns$sandbox_inboxes(root)) == 0L)
  session <- package_ns$register_live_session(inbox, ai)
  outbox <- package_ns$call_inbox(inbox, ai, own)
  stopifnot(identical(outbox, own), identical(package_ns$sandbox_inboxes(root), own))
  result <- package_ns$relay_call("describe_data", NULL, inbox, ai, outbox = outbox, sleep = function(delay) {
    stopifnot(length(list.files(inbox, pattern = "^call-")) == 0L,
              package_ns$listen_once(session, file.path(root, "queue"), root, ai,
                                     sandboxes = package_ns$sandbox_inboxes(root)))
  })
  stopifnot(startsWith(result$content[[1L]]$text, ai$connected), length(list.files(own)) == 0L)
}
check_sandbox_inbox()
