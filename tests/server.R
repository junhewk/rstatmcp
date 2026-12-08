library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$ai_text()
config <- package_ns$installer_config(package_ns$user_text("en"))

request <- function(id, method, params) {
  message <- list(jsonrpc = "2.0", method = method)
  if (!missing(id)) {
    message <- c(message, list(id = id))
  }
  if (!missing(params)) {
    message <- c(message, list(params = params))
  }
  package_ns$encode_json(message)
}

initialize <- function(id, version) {
  request(id, "initialize", list(protocolVersion = version, capabilities = package_ns$empty_object(),
                                 clientInfo = list(name = "install-test", version = "1.0.0")))
}

check_stream <- function(root, command, args) {
  input <- file.path(root, "stdin.fifo")
  output <- file.path(root, "live.stdout")
  errors <- file.path(root, "live.stderr")
  stopifnot(system2("mkfifo", shQuote(input)) == 0L)
  deadline <- Sys.time() + 3
  stopifnot(system2(command, args, stdin = input, stdout = output, stderr = errors,
                    wait = FALSE) == 0L)

  writer <- NULL
  while (is.null(writer) && Sys.time() < deadline) {
    writer <- suppressWarnings(tryCatch(fifo(input, open = "wb", blocking = FALSE),
                                        error = function(error) NULL))
    if (is.null(writer)) {
      Sys.sleep(0.02)
    }
  }
  stopifnot(!is.null(writer))
  on.exit(close(writer))
  writeBin(charToRaw(paste0(initialize(1L, "2024-11-05"), "\n")), writer)
  flush(writer)

  repeat {
    if (file.exists(output)) {
      bytes <- readBin(output, "raw", n = file.size(output))
      if (as.raw(10L) %in% bytes) {
        break
      }
    }
    if (Sys.time() >= deadline) {
      stop("The server did not answer while stdin was open.")
    }
    Sys.sleep(0.02)
  }
  live <- jsonlite::parse_json(rawToChar(bytes), simplifyVector = FALSE)
  stopifnot(live$id == 1L, identical(live$result$protocolVersion, "2024-11-05"))
}

check_server <- function() {
  quote <- if (.Platform$OS.type == "windows") "'quote'" else "'single' \"double\""
  directory_name <- if (isTRUE(l10n_info()[["UTF-8"]])) "\ud55c\uae00" else "stdio"
  root <- tempfile(paste0(directory_name, " ", quote, " "))
  package_lib <- file.path(root, "R package library")
  jsonlite_lib <- file.path(root, "JSON library")
  stopifnot(dir.create(package_lib, recursive = TRUE), dir.create(jsonlite_lib))
  stopifnot(file.copy(getNamespaceInfo(package_ns, "path"), package_lib, recursive = TRUE),
            file.copy(getNamespaceInfo(asNamespace("jsonlite"), "path"), jsonlite_lib,
                      recursive = TRUE))

  env_names <- c("LANG", "LC_ALL", "LC_CTYPE")
  original <- Sys.getenv(env_names, unset = NA_character_)
  on.exit({
    present <- !is.na(original)
    if (any(present)) {
      do.call(Sys.setenv, as.list(original[present]))
    }
    Sys.unsetenv(env_names[!present])
  })
  Sys.unsetenv(env_names)

  locale <- if (config$platform == "win32") "" else config$env$LANG
  script <- file.path(root, "launcher.R")
  launcher <- package_ns$launcher_source(config$name, package_lib, jsonlite_lib, locale)
  stopifnot(endsWith(launcher, "server()\n"))
  launcher <- paste0(substr(launcher, 1L, nchar(launcher) - nchar("server()\n")),
                     'stopifnot(!any(c("openssl", "later") %in% loadedNamespaces()))', "\n",
                     "server(inbox = NULL)\n",
                     'stopifnot(!any(c("openssl", "later") %in% loadedNamespaces()))', "\n")
  stopifnot(all(as.integer(charToRaw(launcher)) < 128L))
  env_check <- 'stopifnot(all(is.na(Sys.getenv(c("LANG", "LC_ALL"), unset = NA_character_))))\n'
  writeBin(charToRaw(paste0(env_check, launcher)), script)
  args <- c("--vanilla", shQuote(script))

  # The desktop apps pipeline discovery immediately after initialize.
  short <- c(
    initialize(1L, "2024-11-05"),
    request(method = "notifications/initialized"),
    request(2L, "tools/list"),
    request(3L, "prompts/list"),
    request(4L, "resources/list"),
    request(5L, "tools/call", list(name = "describe_data", arguments = package_ns$empty_object()))
  )
  bad <- c("", " \t\r", "{broken", "[]", paste0("[", request(1L, "ping"), "]"), "true", "null",
           request(NULL, "ping"), request(method = "ping"), request(1.5, "ping"),
           request(6L, "tools/call", list(name = "other")),
           request(7L, "tools/call", 7L),
           request(strrep("x", 257L * 1024L), "ping"))
  versions <- c("2025-03-26", "2025-06-18", "2025-11-25", "1900-01-01")
  later <- vapply(seq_along(versions), function(index) {
    initialize(index + 7L, versions[[index]])
  }, character(1L))
  null_arguments <- paste0('{"jsonrpc":"2.0","id":"null-arguments","method":"tools/call",',
                           '"params":{"name":"describe_data","arguments":null}}')
  large_ids <- c("2147483648", "9007199254740991", "9007199254740992", "-9007199254740992")
  methods <- c("ping", "ping", "ping", "unknown")
  large_requests <- paste0('{"jsonrpc":"2.0","method":"', methods, '","id":', large_ids, "}")
  no_data_tools <- c("try_code", "request_packages", "request_run", "get_status")
  no_data <- vapply(no_data_tools, function(name) {
    request(name, "tools/call", list(name = name))
  }, character(1L))
  unicode_id <- "\ud55c\uae00 \U0001f9ea"
  last <- paste0('{"jsonrpc":"2.0","method":"ping","id":"', unicode_id, '"}')
  stopifnot(any(as.integer(charToRaw(last)) >= 128L))
  long_id <- strrep("x", 70L * 1024L)
  followups <- c(later, null_arguments, large_requests, no_data, request(long_id, "ping"), last)
  bytes <- c(charToRaw(paste0(paste(c(short, bad), collapse = "\n"), "\n")),
             as.raw(c(0xff, 0x0a, 0x00, 0x0a)),
             charToRaw(enc2utf8(paste(followups, collapse = "\r\n"))))
  input <- file.path(root, "stdin")
  output <- file.path(root, "stdout")
  errors <- file.path(root, "stderr")
  writeBin(bytes, input)
  status <- system2(config$command, args, stdin = input, stdout = output, stderr = errors,
                    timeout = 20L)
  if (status != 0L) {
    stop(paste(readLines(errors, warn = FALSE), collapse = "\n"))
  }
  wire <- readBin(output, "raw", n = file.size(output))
  stopifnot(length(wire) > 0L, all(as.integer(wire) < 128L), tail(wire, 1L) == as.raw(10L),
            file.size(errors) == 0L)
  lines <- readLines(output)
  stopifnot(any(grepl("\\ud83e\\uddea", lines, fixed = TRUE)))
  replies <- lapply(lines, jsonlite::parse_json, simplifyVector = FALSE)

  codes <- c(-32700L, rep(-32600L, 6L), -32602L, -32602L, rep(-32700L, 3L))
  stopifnot(length(replies) == 5L + length(codes) + length(followups),
            all(vapply(replies, function(reply) identical(reply$jsonrpc, "2.0"), logical(1))))
  first <- replies[1:5]
  stopifnot(all(vapply(first, function(reply) is.numeric(reply$id), logical(1))),
            identical(vapply(first, function(reply) as.integer(reply$id), integer(1)), 1:5))
  hello <- first[[1L]]$result
  stopifnot(identical(hello$protocolVersion, "2024-11-05"),
            identical(hello$capabilities$tools, package_ns$empty_object()),
            identical(hello$serverInfo$name, config$name),
            identical(hello$instructions,
                      paste(text$instructions, text$language_rule, text$practice_rule, text$pick_rule)),
            first[[3L]]$error$code == -32601L, first[[4L]]$error$code == -32601L)
  listed <- first[[2L]]$result$tools
  names(listed) <- vapply(listed, "[[", character(1L), "name")
  run <- listed$request_run
  schema_sizes <- vapply(listed, function(tool) {
    nchar(enc2utf8(package_ns$encode_json(tool$inputSchema)), type = "bytes")
  }, integer(1L))
  stopifnot(identical(names(listed), c("describe_data", "try_code",
                                     "request_packages", "request_run", "get_status")),
            isTRUE(listed$describe_data$annotations$readOnlyHint),
            identical(listed$describe_data$inputSchema$properties, package_ns$empty_object()),
            identical(run$annotations$readOnlyHint, FALSE),
            identical(run$annotations$destructiveHint, FALSE),
            all(vapply(listed, function(tool) identical(tool$annotations$openWorldHint, FALSE), logical(1L))),
            identical(run$inputSchema$required, list("code", "summary", "packages")),
            run$inputSchema$properties$summary$maxLength == 500L,
            run$inputSchema$properties$code$maxLength == 30000L,
            identical(run$inputSchema$properties$packages$type, "array"),
            all(schema_sizes < 4800L))
  content <- first[[5L]]$result$content
  stopifnot(isTRUE(first[[5L]]$result$isError),
            identical(content, list(list(type = "text", text = text$no_live_session))))

  invalid <- replies[5L + seq_along(codes)]
  stopifnot(identical(vapply(invalid, function(reply) as.integer(reply$error$code), integer(1)), codes),
            all(vapply(invalid[c(1:7, 10:12)], function(reply) {
              "id" %in% names(reply) && is.null(reply$id)
            }, logical(1))))
  newer <- replies[5L + length(codes) + seq_along(versions)]
  stopifnot(identical(vapply(newer, function(reply) reply$result$protocolVersion, character(1)),
                      c(versions[1:3], "2025-11-25")))
  null_index <- 5L + length(codes) + length(versions) + 1L
  null_reply <- replies[[null_index]]
  stopifnot(identical(null_reply$id, "null-arguments"), identical(null_reply$result$content, content))
  large_indices <- null_index + seq_along(large_ids)
  stopifnot(all(vapply(seq_along(large_ids), function(index) {
    grepl(paste0('"id":', large_ids[[index]], "[,}]"), lines[[large_indices[[index]]]])
  }, logical(1L))), replies[[tail(large_indices, 1L)]]$error$code == -32601L)
  for (index in seq_along(no_data_tools)) {
    reply <- replies[[null_index + length(large_ids) + index]]
    stopifnot(identical(reply$id, no_data_tools[[index]]),
              isTRUE(reply$result$isError), identical(reply$result$content, content))
  }
  pong <- replies[[length(replies)]]
  stopifnot(identical(replies[[length(replies) - 1L]]$id, long_id),
            identical(pong$id, unicode_id), identical(pong$result, package_ns$empty_object()))

  # Unix FIFOs let the test hold the child's stdin open until it receives a reply.
  if (.Platform$OS.type != "windows" && nzchar(Sys.which("mkfifo"))) {
    check_stream(root, config$command, args)
  }

  missing <- file.path(root, "missing library")
  broken_script <- file.path(root, "broken.R")
  writeBin(charToRaw(package_ns$launcher_source(config$name, missing, missing, locale)), broken_script)
  status <- system2(config$command, c("--vanilla", shQuote(broken_script)),
                    stdin = input, stdout = output, stderr = errors, timeout = 20L)
  stopifnot(status != 0L, file.size(output) == 0L, length(readLines(errors)) == 1L)
}

check_handler_output <- function() {
  handle <- package_ns$handle_mcp_line
  environment(handle) <- list2env(list(dispatch_mcp = function(request, text, server_info, inbox) {
    cat("Printed by the handler\n")
    list(jsonrpc = "2.0", id = request$id, result = package_ns$empty_object())
  }), parent = package_ns)
  printed <- utils::capture.output(reply <- handle(charToRaw(request(1L, "ping")), text, list()))
  stopifnot(length(printed) == 0L, reply$id == 1L)
}

check_handler_output()
check_server()

local({
  script <- tempfile(fileext = ".R")
  output <- tempfile()
  errors <- tempfile()
  package_lib <- dirname(getNamespaceInfo(package_ns, "path"))
  writeLines(c(paste0(".libPaths(c(", package_ns$r_path_literal(package_lib), ", .libPaths()))"),
               "library(rstatmcp)",
               'stopifnot(!any(c("openssl", "later") %in% loadedNamespaces()))',
               'stopifnot(is.null(asNamespace("rstatmcp")$.live_state$session))'), script, useBytes = TRUE)
  stopifnot(system2(config$command, c("--vanilla", shQuote(script)), stdout = output, stderr = errors,
                    timeout = 15L) == 0L, file.size(output) == 0L, file.size(errors) == 0L)
})
