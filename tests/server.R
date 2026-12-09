Sys.unsetenv("R_TESTS")
library(rstatmcp)

ns <- asNamespace("rstatmcp")
text <- ns$user_text("en")
ai <- ns$ai_text()
config <- ns$installer_config(text)
windows <- .Platform$OS.type == "windows"
quoted <- function(value) shQuote(value, type = if (windows) "cmd" else "sh")
utf8 <- isTRUE(l10n_info()[["UTF-8"]])
root <- tempfile(if (utf8) "\ud55c\uae00 MCP " else "MCP ")
stopifnot(dir.create(root), is.null(ns$.live_state$session))
root <- ns$normalize_directory(root)

request <- function(id, method, params = NULL) {
  value <- list(jsonrpc = "2.0", id = id, method = method)
  if (!is.null(params)) value$params <- params
  ns$encode_json(value)
}
call <- function(id, name, arguments = NULL) {
  request(id, "tools/call", list(name = name, arguments = arguments))
}
message_text <- function(reply) reply$result$content[[1L]]$text

run_server <- function(lines, data_dir, wait = TRUE) {
  input <- tempfile(tmpdir = root)
  output <- tempfile(tmpdir = root)
  errors <- tempfile(tmpdir = root)
  bytes <- if (is.raw(lines)) lines else charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), "\n")))
  writeBin(bytes, input)
  args <- quoted(unlist(ns$server_args(config, data_dir), use.names = FALSE))
  status <- system2(config$command, args, stdin = input, stdout = output, stderr = errors,
                    wait = wait, timeout = if (wait) 60L else 0L)
  collect <- function() {
    if (!wait && status == 0L) {
      await(function() {
        if (!file.exists(output)) return(FALSE)
        # Windows can refuse to read the file while the server is still writing it.
        bytes <- tryCatch(readBin(output, "raw", n = file.size(output)), error = function(error) raw())
        length(bytes) > 0L && tail(bytes, 1L) == as.raw(10L)
      }, errors)
    }
    if (status != 0L || file.size(errors) != 0) {
      stop(paste(c("MCP server failed.", readLines(errors, warn = FALSE)), collapse = "\n"), call. = FALSE)
    }
    replies <- readLines(output, encoding = "UTF-8")
    list(lines = replies, messages = lapply(replies, jsonlite::parse_json, simplifyVector = FALSE))
  }
  if (wait) collect() else collect
}

discovery <- run_server(c(
  request(1L, "initialize", list(protocolVersion = "2024-11-05")),
  '{"jsonrpc":"2.0","method":"notifications/initialized"}',
  request(2L, "tools/list"),
  request("\ud55c\uae00 \U0001f9ea", "ping"),
  '{"jsonrpc":"2.0","id":9007199254740992,"method":"ping"}',
  '{"jsonrpc":"2.0","id":9007199254740993,"method":"ping"}',
  call(3L, "describe_data"),
  '{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"other"}}',
  "{broken",
  strrep("x", 256L * 1024L + 1L),
  request(5L, "ping")
), root)
replies <- discovery$messages
hello <- replies[[1L]]$result
stopifnot(length(replies) == 10L,
          identical(hello$protocolVersion, "2024-11-05"),
          identical(hello$serverInfo, list(name = "rstatmcp", version = "0.6.0")),
          identical(hello$capabilities$tools, ns$empty_object()),
          grepl(ai$language_rule, hello$instructions, fixed = TRUE),
          identical(replies[[2L]]$result$tools, ai$tools),
          identical(replies[[3L]]$id, "\ud55c\uae00 \U0001f9ea"),
          grepl('"id":9007199254740992,', discovery$lines[[4L]], fixed = TRUE),
          grepl('"id":9007199254740993,', discovery$lines[[5L]], fixed = TRUE),
          isTRUE(replies[[6L]]$result$isError), identical(message_text(replies[[6L]]), ai$no_live_session),
          replies[[7L]]$error$code == -32602L,
          replies[[8L]]$error$code == -32700L,
          identical(replies[[9L]]$error$message, ai$rpc_line_limit),
          identical(replies[[10L]]$result, ns$empty_object()))

rscript <- file.path(R.home("bin"), if (windows) "Rscript.exe" else "Rscript")
lib <- dirname(getNamespaceInfo(ns, "path"))
value <- ns$r_path_literal
plots <- capabilities("png") && (capabilities("cairo") || windows || config$platform == "darwin")

await <- function(ready, errors, timeout = 15) {
  deadline <- Sys.time() + timeout
  while (!ready()) {
    if (Sys.time() >= deadline) {
      stop(paste(c("The test R session did not respond.", readLines(errors, warn = FALSE)), collapse = "\n"),
           call. = FALSE)
    }
    Sys.sleep(0.05)
  }
}

start_test_session <- function(directory) {
  stopifnot(dir.create(directory))
  script <- file.path(directory, "session.R")
  stdout <- file.path(directory, "session.stdout")
  stderr <- file.path(directory, "session.stderr")
  record <- ns$session_record(directory)
  writeLines(c(
    paste0("invisible(Sys.setlocale('LC_CTYPE', ", value(Sys.getlocale("LC_CTYPE")), "))"),
    paste0(".libPaths(c(", value(lib), ", .libPaths()))"),
    "library(rstatmcp)",
    'ns <- asNamespace("rstatmcp")',
    'options(rstatmcp.language = "en")',
    'stopifnot(is.null(ns$.live_state$session))',
    'text <- ns$user_text("en")',
    paste0("home <- ", value(directory)),
    'path <- ns$session_record(home)',
    'queue <- ns$queue_directory()',
    'columns <- list(score = list(type = "number", digits = 0L, knots = as.list(1:9), missing = .02))',
    'columns[["\\ud55c\\uae00"]] <- columns$score',
    'grDevices::pdf(file.path(home, "device.pdf"))',
    'grDevices::dev.control(displaylist = "enable")',
    'if (capabilities("cairo")) options(bitmapType = "cairo")',
    'save <- FALSE',
    'add <- add_data',
    'environment(add) <- list2env(list(interactive = function() TRUE,',
    '  add_data_file = function(queue, text) {',
    '    if (!save) return(NULL)',
    '    ns$write_dataset(list(id = "socket-test", columns = columns, rows = 200L), queue, text)',
    '    TRUE',
    '  }, complete_data_session = function(queue, text) {',
    '    ns$complete_data_session(queue, text, data_dir = home, home = home)',
    '  }), parent = ns)',
    'add()',
    'stopifnot(is.null(ns$.live_state$session), !file.exists(path))',
    'save <- TRUE',
    'add()',
    'stopifnot(!is.null(ns$.live_state$session), file.exists(path))',
    # Windows locks a redirected stdout until the session ends, so keep a readable copy.
    'log <- file(file.path(home, "session.log"), "wt")',
    'sink(log, split = TRUE)',
    'stopifnot(file.create(file.path(home, "ready")))',
    'deadline <- Sys.time() + 85',
    'while (!file.exists(file.path(home, "stop")) && Sys.time() < deadline) {',
    '  if (file.exists(file.path(home, "busy"))) {',
    '    resume <- ns$pause_listener()',
    '    file.remove(file.path(home, "busy"))',
    '    later::run_now(timeoutSecs = 5, loop = later::global_loop())',
    '    resume()',
    '  } else later::run_now(timeoutSecs = 0.1, loop = later::global_loop())',
    '  flush(log)',
    '}',
    'sink()',
    'close(log)',
    'invisible(grDevices::dev.off())'
  ), script, useBytes = TRUE)
  stopifnot(system2(rscript, c("--vanilla", quoted(script)), stdout = stdout, stderr = stderr, wait = FALSE) == 0L)
  await(function() file.exists(file.path(directory, "ready")), stderr)
  list(directory = directory, record = record, log = file.path(directory, "session.log"), stderr = stderr)
}

test_live_session <- function() {
  live <- start_test_session(file.path(root, "live"))
  on.exit(invisible(file.create(file.path(live$directory, "stop"))))
  session <- ns$read_session_record(live$record)
  stopifnot(setequal(names(session), c("port", "token", "pid")))
  if (!windows) stopifnot(file.mode(live$record) == as.octmode("0600"))
  title <- if (utf8) "\ubd84\uc11d" else "Scores"
  code <- if (plots) "nrow(data)\r\nplot(1:3)" else "nrow(data)\r\ninvisible(data)"
  responses <- run_server(c(call(1L, "describe_data"), call(2L, "try_code", list(title = title, code = code)),
                            call(3L, "describe_data")), live$directory)$messages
  stopifnot(length(responses) == 3L, all(!vapply(responses, function(item) isTRUE(item$result$isError), logical(1L))),
            grepl("\ud55c\uae00", message_text(responses[[1L]]), fixed = TRUE),
            identical(message_text(responses[[1L]]), message_text(responses[[3L]])),
            grepl("[1] 200", message_text(responses[[2L]]), fixed = TRUE))
  practice <- file.path(live$directory, "rstatmcp-results", "practice")
  folder <- file.path(practice, paste0("01_", title))
  stopifnot(identical(ns$read_json_text(file.path(folder, "practice.R")), gsub("\r\n", "\n", code, fixed = TRUE)))
  if (plots) {
    image <- responses[[2L]]$result$content[[2L]]
    stopifnot(identical(image$mimeType, "image/png"),
              identical(head(jsonlite::base64_dec(image$data), 8L), as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))))
  }

  # A connected peer with a different token cannot get a tool onto R's main thread.
  wrong <- file.path(root, "wrong-token")
  stopifnot(dir.create(wrong))
  rejected <- session
  rejected$token <- if (session$token == strrep("0", 32L)) strrep("1", 32L) else strrep("0", 32L)
  ns$write_queue_json(ns$session_record(wrong), ns$encode_json(rejected), text)
  probe <- call(4L, "try_code", list(title = "Should not run", code = "stop('unexpected call')"))
  refusal <- run_server(probe, wrong)$messages[[1L]]
  stopifnot(isTRUE(refusal$result$isError), identical(message_text(refusal), ai$session_busy),
            identical(list.files(practice), basename(folder)))

  busy_file <- file.path(live$directory, "busy")
  stopifnot(file.create(busy_file))
  await(function() !file.exists(busy_file), live$stderr)
  busy <- run_server(probe, live$directory)$messages[[1L]]
  stopifnot(isTRUE(busy$result$isError), identical(message_text(busy), ai$session_busy),
            identical(list.files(practice), basename(folder)))

  # Launch a second server while the first call is running in R.
  slow <- list(title = "Concurrent call",
               code = "invisible(file.create('started')); Sys.sleep(2); nrow(data)")
  first <- run_server(call(7L, "try_code", slow), live$directory, wait = FALSE)
  await(function() file.exists(file.path(practice, "02_Concurrent call", "started")), live$stderr)
  second <- run_server(call(8L, "describe_data"), live$directory)$messages[[1L]]
  earlier <- first()$messages[[1L]]
  stopifnot(!isTRUE(earlier$result$isError), grepl("[1] 200", message_text(earlier), fixed = TRUE),
            !isTRUE(second$result$isError), identical(message_text(second), message_text(responses[[1L]])))

  # Exercise a clean shutdown with a call still in progress.
  closer <- "get('stop_listener', envir = asNamespace('rstatmcp'))()"
  gone <- run_server(call(5L, "try_code", list(title = "Close session", code = closer)), live$directory)$messages[[1L]]
  stopifnot(isTRUE(gone$result$isError), identical(message_text(gone), ai$session_busy))
  await(function() !file.exists(live$record), live$stderr)
  missing <- run_server(call(6L, "describe_data"), live$directory)$messages[[1L]]
  stopifnot(identical(message_text(missing), ai$no_live_session))
}

test_replacement <- function() {
  live <- start_test_session(file.path(root, "replace"))
  on.exit({
    ns$stop_listener()
    invisible(file.create(file.path(live$directory, "stop")))
  })
  old <- ns$read_session_record(live$record)
  queue <- file.path(root, "replacement-queue")
  stopifnot(ns$start_listener(live$record, queue, root, text))
  current <- ns$read_session_record(live$record)
  stopifnot(current$pid == Sys.getpid(), !identical(current$token, old$token))
  await(function() text$session_replaced %in% readLines(live$log, warn = FALSE), live$stderr)
  stopifnot(identical(ns$read_session_record(live$record), current))
  if (identical(Sys.info()[["sysname"]], "Linux")) {
    child <- parallel::mcparallel({
      ns$stop_listener()
      !ns$start_listener(live$record, queue, root, text)
    })
    stopifnot(isTRUE(parallel::mccollect(child)[[1L]]), identical(ns$read_session_record(live$record), current))
  }
  ns$stop_listener()
  stopifnot(!file.exists(live$record))
}

test_exit_cleanup <- function() {
  live <- start_test_session(file.path(root, "exit"))
  stopifnot(file.exists(live$record), file.create(file.path(live$directory, "stop")))
  await(function() !file.exists(live$record), live$stderr)
}

test_live_session()
test_replacement()
test_exit_cleanup()
