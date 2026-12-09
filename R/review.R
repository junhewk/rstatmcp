clean_console <- function(value, multiline = FALSE) {
  if (multiline) {
    lines <- strsplit(enc2utf8(value), "\n", fixed = TRUE)[[1L]]
    return(paste(clean_console(lines), collapse = "\n"))
  }
  gsub("[\\p{Cc}\\p{Cf}\\p{Zl}\\p{Zp}]", " ", enc2utf8(value), perl = TRUE)
}

confirm_review <- function(prompt, text) {
  utils::menu(c(text$no, text$yes), title = prompt) == 2L
}

missing_packages <- function(packages) {
  installed <- function(package) length(find.package(package, lib.loc = .libPaths(), quiet = TRUE)) > 0L
  packages[!vapply(packages, installed, logical(1L))]
}

prepare_packages <- function(packages, text, confirm) {
  missing <- missing_packages(packages)
  if (!length(missing)) return(TRUE)
  cat(text$missing_packages, paste(missing, collapse = ", "), "\n")
  if (!isTRUE(confirm(text$install_packages, text))) return(FALSE)
  utils::install.packages(missing, repos = "https://cloud.r-project.org")
  if (length(missing_packages(missing))) {
    stop(simpleError(text$packages_install_failed))
  }
  TRUE
}

clear_review_session <- function(session) {
  rm(list = ls(session, all.names = TRUE), envir = session)
  invisible(gc())
}

analysis_script <- function(code, columns, text, confirmation = FALSE, person_key = person_column(columns)) {
  functions <- c(
    function_source("read_file_bytes", read_file_bytes),
    function_source("read_csv_bytes", read_csv_bytes),
    function_source("read_data_csv", read_data_csv),
    function_source("read_dates", read_dates),
    function_source("read_numbers", read_numbers),
    function_source("person_column", person_column),
    function_source("person_keys", person_keys),
    function_source("person_numbers", person_numbers),
    function_source("exploration_rows", exploration_rows),
    function_source("clean_console", clean_console),
    function_source("restore_dataset", restore_dataset),
    function_source("select_confirmation", select_confirmation),
    function_source("reload_data", reload_data)
  )
  labels <- text[c("csv_unreadable", "csv_too_small", "column_prefix", "other_category", "missing_columns")]
  columns <- lapply(columns, function(column) column[intersect(names(column), c("type", "categories"))])
  paste(c("data <- local({", functions, paste0("text <- ", r_value(labels)),
          paste0("reload_data(file.choose(), ", r_value(columns), ", text, ",
                 r_value(confirmation), ", ", r_value(if (confirmation) person_key), ")"),
          "})", "", code, ""),
        collapse = "\n")
}

results_directory <- function(home) file.path(home, "rstatmcp-results")

create_result_folder <- function(home, text, date = Sys.Date()) {
  root <- results_directory(home)
  ensure_directory(root, text)
  prefix <- paste0(date, "_")
  # Include the unpadded and retry names written by earlier versions.
  entries <- list.files(root, pattern = paste0("^", prefix, "[0-9]+($|-retry-)"))
  used <- suppressWarnings(as.integer(sub("-retry-.*$", "", substring(entries, nchar(prefix) + 1L))))
  number <- 1L
  repeat {
    if (!number %in% used) {
      path <- file.path(root, sprintf("%s%02d", prefix, number))
      if (dir.create(path, showWarnings = FALSE, mode = "0700")) {
        return(list(number = number, output = path))
      }
      if (!file.exists(path) && !isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) break
    }
    if (number == .Machine$integer.max) break
    number <- number + 1L
  }
  stop(simpleError(text$result_folder_failed))
}

review_run_failure <- function(result, text) {
  result <- tryCatch(result,
                     error = function(error) list(message = conditionMessage(error)),
                     interrupt = function(error) list(message = text$run_interrupted))
  if (!isTRUE(result$ok)) {
    list(state = "failed", message = result$message)
  }
}

run_review_item <- function(item, queue, home, platform, text, ask, confirm, session, confirmation) {
  packages <- check_packages(item$packages, text)
  if (item$type == "packages") {
    if (!prepare_packages(packages, text, confirm)) return(list(state = "later"))
    return(list(state = "done"))
  }

  dataset <- read_dataset(queue, text)
  if (!identical(dataset$id, item$dataset_id)) {
    stop(simpleError(text$dataset_changed))
  }
  check_summary(item$summary, text)
  packages <- unique(c(packages, check_code(item$code, text)))
  if (!prepare_packages(packages, text, confirm)) return(list(state = "later"))

  data <- review_vault_data(queue, dataset, session, text, ask)
  if (is.null(data)) return(list(state = "later"))
  if (confirmation) data <- select_confirmation(data, session$confirmation, person_column(dataset$columns))
  scope <- if (confirmation) text$confirmation_rows else text$all_rows
  time <- Sys.time()
  folder <- create_result_folder(home, text, as.Date(time, tz = ""))
  folder$time <- time
  output <- folder$output
  failure <- review_run_failure(run_worker(item$code, data, output, text, platform, home,
                                          allow_unsandboxed = TRUE, scope = scope), text)
  if (!is.null(failure)) return(c(failure, folder))
  failure <- review_run_failure({
    script <- analysis_script(item$code, dataset$columns, dataset_text(dataset, text), confirmation,
                              dataset$person_key)
    write_atomic(file.path(output, "analysis.R"), charToRaw(enc2utf8(script)), text)
    list(ok = TRUE)
  }, text)
  if (!is.null(failure)) return(c(failure, folder))
  c(list(state = "done"), folder)
}

audit_row <- function(values) {
  values <- clean_console(values)
  formula <- grepl("^[[:space:]]*[-=+@]", values)
  values[formula] <- paste0("'", values[formula])
  paste0(paste0('"', gsub('"', '""', values, fixed = TRUE), '"', collapse = ","), "\r\n")
}

log_review <- function(home, item, decision, outcome, text, number = item$id, time = Sys.time()) {
  root <- results_directory(home)
  ensure_directory(root, text)
  log <- file.path(root, "log.csv")
  decisions <- c(run = text$run, all = text$run_all, confirmation = text$run_confirmation_log,
                 decline = text$decline, later = text$later)
  outcomes <- unlist(text$log_outcomes)
  bom <- as.raw(c(239, 187, 191))
  header <- c(bom, charToRaw(enc2utf8(audit_row(unlist(text$log_headings)))))
  old_header <- c(bom, charToRaw(audit_row(c("time", "number", "summary", "decision", "outcome"))))
  mode <- private_file_mode()
  if (!file.exists(log)) {
    staged <- tempfile(tmpdir = root)
    on.exit(unlink(staged, expand = FALSE))
    write_atomic(staged, header, text, mode = mode)
    # Publish one header even if two sessions start a new log together.
    if (!suppressWarnings(file.link(staged, log)) && !file.exists(log)) {
      write_atomic(log, header, text, mode = mode)
    }
  }
  start <- readBin(log, "raw", n = length(old_header))
  if (identical(start, old_header)) {
    bytes <- read_file_bytes(log)
    history <- utils::read.csv(text = utf8_text(bytes[-(1:3)]), encoding = "UTF-8",
                               check.names = FALSE, colClasses = "character", na.strings = NULL)
    history$decision <- unname(c(decisions, view = text$view_code)[history$decision])
    history$outcome <- unname(outcomes[history$outcome])
    bytes <- c(header, charToRaw(enc2utf8(paste0(apply(history, 1L, audit_row), collapse = ""))))
    write_atomic(log, bytes, text, mode = mode)
  }
  summary <- if (item$type == "run") item$summary else text$packages_summary
  if (item$type == "run" && decision == "run") decision <- "all"
  row <- audit_row(c(format(time, "%Y-%m-%d %H:%M:%S %z"), number, summary,
                     decisions[[decision]], outcomes[[outcome]]))
  stream <- file(log, "ab")
  # Windows cannot delete the staged link while the log is open.
  on.exit(close(stream), add = TRUE, after = FALSE)
  writeBin(c(if (!length(start)) header, charToRaw(enc2utf8(row))), stream)
}

review_item <- function(item, decision, queue, home, platform, text, ask = openssl::askpass,
                        confirm = confirm_review, session = NULL) {
  if (is.null(session)) {
    session <- new.env(parent = emptyenv())
    on.exit(clear_review_session(session))
  }
  path <- result_path(queue, item$id)
  if (file.exists(path)) return(invisible(NULL))
  result <- if (decision == "decline") {
    list(state = "declined")
  } else {
    tryCatch(run_review_item(item, queue, home, platform, text, ask, confirm, session,
                            confirmation = decision == "confirmation"),
             error = function(error) list(state = "failed", message = conditionMessage(error)),
             interrupt = function(error) list(state = "failed", message = text$run_interrupted))
  }
  status <- list(state = result$state)
  if (result$state == "failed") {
    cat(text$real_failed, "\n", clean_console(result$message, multiline = TRUE), "\n", sep = "")
  }
  if (result$state != "later") {
    write_queue_json(path, encode_json(status), text)
  }
  number <- if (is.null(result$number)) item$id else result$number
  time <- if (is.null(result$time)) Sys.time() else result$time
  log_review(home, item, decision, result$state, text, number, time)
  invisible(result)
}

open_results_folder <- function(path, platform, text) {
  opened <- tryCatch({
    if (platform == "win32") {
      launch <- get("shell.exec", envir = baseenv(), inherits = FALSE)
      launch(desktop_path(path, platform))
      TRUE
    } else {
      command <- if (platform == "darwin") "open" else "xdg-open"
      system2(command, shQuote(path), stdout = FALSE, stderr = FALSE) == 0L
    }
  }, error = function(error) FALSE, warning = function(warning) FALSE)
  if (!opened) cat(paste(text$open_results_failed, path), "\n", sep = "")
}

show_real_results <- function(directory, text, viewer = getOption("viewer")) {
  log <- file.path(directory, "output.txt")
  if (worker_file(log)) {
    input <- file(log, "rt", encoding = "UTF-8")
    tryCatch({
      repeat {
        lines <- readLines(input, n = 1000L, warn = FALSE)
        if (!length(lines)) break
        cat(lines, sep = "\n")
      }
    }, finally = close(input))
  }

  files <- practice_files(directory)
  images <- lapply(files[grepl("\\.png$", files, ignore.case = TRUE)], function(name) {
    tryCatch(suppressWarnings(read_practice_png(file.path(directory, name), Inf)),
             error = function(error) NULL)
  })
  images <- Filter(Negate(is.null), images)
  if (!length(images)) return(invisible(NULL))
  pictures <- vapply(images, function(image) {
    paste0('<img alt="" src="data:image/png;base64,', image$data, '">')
  }, character(1L))
  html <- paste0(
    '<!doctype html><html lang="', attr(text, "language"), '"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    '<meta http-equiv="Content-Security-Policy" content="default-src \'none\'; img-src data:; style-src \'unsafe-inline\'">',
    '<title>', text$real_figures, '</title>',
    '<style>:root{color-scheme:light dark}img{display:block;max-width:100%;height:auto;margin:0 auto 1rem}</style>',
    '</head><body>', paste0(pictures, collapse = "\n"), '</body></html>'
  )
  path <- tempfile("rstatmcp-results-", fileext = ".html")
  mode <- if (.Platform$OS.type == "windows") NULL else "0600"
  write_atomic(path, charToRaw(enc2utf8(html)), text, mode = mode)
  if (is.function(viewer)) viewer(path) else utils::browseURL(path)
  invisible(NULL)
}

review_decision <- function(item, dataset, text, menu = utils::menu) {
  analysis <- item$type == "run"
  related <- analysis && !is.null(dataset$confirmation_people)
  actions <- c(if (related) c("confirmation", "all") else "run",
               if (analysis) "view_code", "decline", "later")
  choices <- c(if (related) c(sprintf(text$run_confirmation, dataset$confirmation_people), text$run_all) else text$run,
               if (analysis) text$view_code, text$decline, text$later)
  if (related) cat(text$review_halves, "\n", sep = "")
  repeat {
    choice <- menu(choices)
    decision <- if (choice == 0L) "later" else actions[[choice]]
    if (decision != "view_code") return(decision)
    cat(clean_console(item$code, multiline = TRUE), "\n", sep = "")
  }
}

#' Review the AI's requests
#'
#' Shows the AI's summary, R code, and requested packages, and runs the
#' requests you approve. The AI sends a request after you choose which
#' practice analyses to apply to the real data. The session checks each
#' analysis on practice data in a clean R process before queuing it.
#' Approved analyses run on the selected real data in a separate R process.
#'
#' @details
#' Practice runs happen in the open R session. Code and output appear in the
#' console and figures appear in the Plots pane. The \file{practice} folder
#' under \file{~/rstatmcp-results} holds numbered runs with their scripts,
#' output, and PNG figures. Replies to the AI include up to four PNG figures.
#'
#' To approve an analysis, enter the password set in [add_data()] to open the
#' encrypted copy. The selected real data stays in memory only while this
#' call reviews requests.
#'
#' Choose the confirmation half to check a finding from practice. Choose all
#' data for an analysis planned before practice. When either half has fewer
#' than 100 people, approved analyses use all data. The output and
#' \file{log.csv} record the choice of rows. The saved \file{analysis.R}
#' selects the same rows from the original CSV file.
#'
#' The real run saves its output, plots, and a script that reruns it under
#' \file{rstatmcp-results} in the home folder. A dated result folder takes
#' the next free number for that day, and \file{log.csv} records it. The log
#' header uses the language in effect when the log is created; new entries
#' use the current session's language. Request numbers start at 1 in each R
#' session. The console shows the output, and the RStudio Viewer or a browser
#' shows the PNG figures. The AI receives only the request status. On macOS
#' the real run uses a sandbox. Windows and Linux show a notice before
#' approval that the run has no sandbox.
#'
#' @return Invisibly, `NULL`.
#' @seealso [add_data()], [practice_data()].
#' @export
#' @examples
#' if (interactive()) {
#'   review()
#' }
review <- function() {
  text <- user_text()
  if (!interactive()) stop(simpleError(text$review_interactive))
  resume <- pause_listener()
  on.exit(resume())
  platform <- desktop_platform(text)
  home <- os_home(list(platform = platform, text = text))
  queue <- queue_directory()
  session <- new.env(parent = emptyenv())
  on.exit(clear_review_session(session), add = TRUE, after = FALSE)
  dataset <- read_dataset(queue, text)
  items <- waiting_requests(queue, dataset, text)
  if (!length(items)) cat(text$no_waiting_requests, "\n", sep = "")

  for (index in seq_along(items)) {
    if (index > 1L) cat("----------------------------------------\n")
    item <- items[[index]]
    cat(sprintf(text$review_number, item$id), "\n", sep = "")
    summary <- if (item$type == "packages") text$packages_summary else clean_console(item$summary)
    cat(text$ai_summary, summary, "\n")
    packages <- check_packages(item$packages, text)
    cat(text$review_packages, if (length(packages)) paste(packages, collapse = ", ") else text$no_packages, "\n")
    if (item$type == "run" && platform != "darwin") cat(text$no_sandbox, "\n", sep = "")
    decision <- review_decision(item, dataset, text)
    if (decision == "later") {
      log_review(home, item, "later", "waiting", text)
      next
    }
    result <- review_item(item, decision, queue, home, platform, text, session = session)
    if (!is.null(result$output)) {
      if (identical(result$state, "done")) open_results_folder(result$output, platform, text)
      tryCatch(show_real_results(result$output, text),
               error = function(error) cat(text$show_results_failed, "\n", sep = ""))
      cat(text$results_notice, "\n", sep = "")
    }
  }
  invisible(NULL)
}
