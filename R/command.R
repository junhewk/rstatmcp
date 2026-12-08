command_usage <- function(launcher) {
  paste(launcher, c(
    "describe_data",
    'try_code "title" code.R ["title" code.R ...]',
    'request_run "summary" code.R [package ...]',
    "request_packages package ...",
    "get_status 1"
  ))
}

read_command_code <- function(path, text) {
  code <- tryCatch(suppressWarnings({
    path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    info <- file.info(path, extra_cols = FALSE)
    limit <- 4L * 30000L + 3L # UTF-8 code plus an optional BOM.
    if (!isFALSE(info$isdir) || is.na(info$size) || info$size < 1L || info$size > limit) {
      stop(simpleError(text$command_read_failed))
    }
    bytes <- readBin(path, "raw", n = limit + 1L)
    if (length(bytes) > limit) stop(simpleError(text$command_read_failed))
    if (length(bytes) >= 3L && identical(bytes[1:3], as.raw(c(239L, 187L, 191L)))) {
      bytes <- bytes[-(1:3)]
    }
    utf8_text(bytes)
  }), error = function(error) NULL)
  if (is.null(code)) stop(simpleError(text$command_read_failed))
  code
}

command_arguments <- function(name, values, text) {
  switch(name,
    describe_data = empty_object(),
    try_code = list(title = values[[1L]], code = read_command_code(values[[2L]], text)),
    request_run = list(summary = values[[1L]], code = read_command_code(values[[2L]], text),
                       packages = as.list(values[-(1:2)])),
    request_packages = list(packages = as.list(values)),
    get_status = {
      value <- values[[1L]]
      id <- suppressWarnings(as.double(value))
      if (!grepl("^[0-9]+\\z", value, perl = TRUE) || !is_json_number(id) ||
          id < 1 || id > .Machine$integer.max) argument_error("id", text)
      list(id = id)
    }
  )
}

print_command_result <- function(result, name, text) {
  number <- result[["_meta"]][["practiceNumber"]]
  figure <- 0L
  for (item in result$content) {
    if (identical(item$type, "text")) {
      writeLines(enc2utf8(sub("\r?\n\\z", "", item$text, perl = TRUE)), stdout(), useBytes = TRUE)
    } else if (identical(item$type, "image") && identical(item$mimeType, "image/png")) {
      if (!is_json_number(number) || number != trunc(number) || number < 1 || number > .Machine$integer.max) {
        stop(simpleError(text$command_figure_failed))
      }
      figure <- figure + 1L
      filename <- sprintf("practice-%02d-%d.png", as.integer(number), figure)
      if (file.exists(filename) || isTRUE(nzchar(Sys.readlink(filename), keepNA = TRUE))) {
        stop(simpleError(sprintf(text$command_figure_exists, filename)))
      }
      write_atomic(filename, jsonlite::base64_dec(item$data), text)
      writeLines(filename)
    }
  }
  if (name == "describe_data" && !isTRUE(result$isError)) {
    writeLines(enc2utf8(text$command_hint), stdout(), useBytes = TRUE)
  }
  isTRUE(result$isError)
}

run_command <- function(arguments, inbox = request_inbox(text)) {
  text <- install_text()
  name <- arguments[[1L]]
  values <- arguments[-1L]
  count <- length(values)
  valid <- switch(name,
    describe_data = count == 0L,
    try_code = count >= 2L && count %% 2L == 0L,
    request_run = count >= 2L,
    request_packages = count >= 1L,
    get_status = count == 1L,
    FALSE
  )
  if (!valid) {
    launcher <- if (.Platform$OS.type == "windows") "run.cmd" else "sh run.sh"
    writeLines(enc2utf8(c(text$command_invalid, command_usage(launcher))), stdout(), useBytes = TRUE)
    return(1L)
  }
  calls <- if (name == "try_code") {
    lapply(seq.int(1L, count, by = 2L), function(index) values[c(index, index + 1L)])
  } else list(values)
  failed <- FALSE
  for (values in calls) {
    problem <- tryCatch({
      arguments <- command_arguments(name, values, text)
      print_command_result(relay_call(name, arguments, inbox, text), name, text)
    }, error = function(error) {
      writeLines(enc2utf8(conditionMessage(error)), stdout(), useBytes = TRUE)
      TRUE
    })
    if (problem) failed <- TRUE
  }
  as.integer(failed)
}
