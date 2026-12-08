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

analysis_script <- function(code, columns, text) {
  functions <- c(
    function_source("read_file_bytes", read_file_bytes),
    function_source("read_csv_bytes", read_csv_bytes),
    function_source("read_data_csv", read_data_csv),
    function_source("date_years", date_years),
    function_source("read_numbers", read_numbers),
    function_source("selected_frame", selected_frame),
    function_source("clean_console", clean_console),
    function_source("restore_dataset", restore_dataset),
    function_source("reload_data", reload_data)
  )
  labels <- text[c("csv_unreadable", "csv_too_small", "column_prefix", "other_category", "missing_columns")]
  paste(c("data <- local({", functions, paste0("text <- ", r_value(labels)),
          paste0("reload_data(file.choose(), ", r_value(columns), ", text)"), "})", "", code, ""),
        collapse = "\n")
}

results_directory <- function(home) file.path(home, "rstatmcp-results")

review_run_failure <- function(result, text) {
  result <- tryCatch(result,
                     error = function(error) list(message = conditionMessage(error)),
                     interrupt = function(error) list(message = text$run_interrupted))
  if (!isTRUE(result$ok)) {
    list(state = "failed", message = result$message)
  }
}

run_review_item <- function(item, queue, home, platform, text, ask, confirm, session, retry = FALSE) {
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

  if (!identical(read_dataset(queue, text)$id, dataset$id)) {
    stop(simpleError(text$dataset_changed))
  }
  data <- review_vault_data(queue, dataset, session, text, ask)
  if (is.null(data)) return(list(state = "later"))
  if (!identical(read_dataset(queue, text)$id, dataset$id)) {
    stop(simpleError(text$dataset_changed))
  }

  root <- results_directory(home)
  ensure_directory(root, text)
  output <- file.path(root, paste0(as.character(Sys.Date()), "_", item$id))
  if (retry && file.exists(output)) {
    output <- tempfile(paste0(basename(output), "-retry-"), tmpdir = root)
  }
  if (!dir.create(output, showWarnings = FALSE, mode = "0700")) {
    stop(simpleError(text$result_folder_failed))
  }
  failure <- review_run_failure(run_worker(item$code, data, output, text, platform, home,
                                          allow_unsandboxed = TRUE), text)
  if (!is.null(failure)) return(c(failure, list(output = output)))
  failure <- review_run_failure({
    script <- analysis_script(item$code, dataset$columns, text)
    write_atomic(file.path(output, "analysis.R"), charToRaw(enc2utf8(script)), text)
    list(ok = TRUE)
  }, text)
  if (!is.null(failure)) return(c(failure, list(output = output)))
  list(state = "done", output = output)
}

audit_row <- function(values) {
  values <- clean_console(values)
  formula <- grepl("^[[:space:]]*[-=+@]", values)
  values[formula] <- paste0("'", values[formula])
  paste0(paste0('"', gsub('"', '""', values, fixed = TRUE), '"', collapse = ","), "\r\n")
}

log_review <- function(queue, home, item, decision, outcome, text) {
  directory <- file.path(queue, "requests")
  owner <- acquire_writer(directory, text)
  on.exit(if (dir.exists(owner)) retire_writer(directory, basename(owner)))
  root <- results_directory(home)
  ensure_directory(root, text)
  log <- file.path(root, text$log_filename)
  bytes <- if (file.exists(log)) read_file_bytes(log) else raw()
  decisions <- c(run = text$run, decline = text$decline, later = text$later)
  outcomes <- unlist(text$log_outcomes)
  bom <- as.raw(c(239, 187, 191))
  header <- c(bom, charToRaw(enc2utf8(audit_row(unlist(text$log_headings)))))
  old_header <- c(bom, charToRaw(audit_row(c("time", "number", "summary", "decision", "outcome"))))
  if (length(bytes) >= length(old_header) && identical(bytes[seq_along(old_header)], old_header)) {
    history <- utils::read.csv(text = utf8_text(bytes[-(1:3)]), encoding = "UTF-8",
                               check.names = FALSE, colClasses = "character", na.strings = NULL)
    history$decision <- unname(c(decisions, view = text$view_code)[history$decision])
    history$outcome <- unname(outcomes[history$outcome])
    bytes <- c(header, charToRaw(enc2utf8(paste0(apply(history, 1L, audit_row), collapse = ""))))
  }
  if (!length(bytes)) bytes <- header
  summary <- if (item$type == "run") item$summary else text$packages_summary
  row <- audit_row(c(format(Sys.time(), "%Y-%m-%d %H:%M:%S %z"), item$id, summary,
                     decisions[[decision]], outcomes[[outcome]]))
  mode <- if (.Platform$OS.type == "windows") NULL else "0600"
  write_atomic(log, c(bytes, charToRaw(enc2utf8(row))), text, mode = mode)
}

review_owner <- function(claim) {
  if (!dir.exists(claim)) return(NULL)
  entries <- list.files(claim, pattern = "^[1-9][0-9]*$")
  if (length(entries) == 1L) suppressWarnings(as.integer(entries)) else NA_integer_
}

review_active <- function(pid) {
  if (is.null(pid) || is.na(pid)) return(FALSE)
  if (pid == Sys.getpid()) return(TRUE)
  if (.Platform$OS.type == "windows") {
    tasklist <- file.path(Sys.getenv("SystemRoot", "C:/Windows"), "System32", "tasklist.exe")
    args <- c("/FI", shQuote(paste("PID eq", pid), type = "cmd"), "/FO", "CSV", "/NH")
    processes <- tryCatch(suppressWarnings(system2(tasklist, args, stdout = TRUE, stderr = FALSE, timeout = 3L)),
                          error = function(error) character())
    return(any(grepl(paste0('^"[^"]*","', pid, '",'), processes, useBytes = TRUE)))
  }
  isTRUE(suppressWarnings(tools::pskill(pid, signal = 0L)))
}

claim_review <- function(path, claim, previous, queue, text) {
  directory <- file.path(queue, "requests")
  owner <- acquire_writer(directory, text)
  on.exit(if (dir.exists(owner)) retire_writer(directory, basename(owner)))
  if (file.exists(path) || !identical(review_owner(claim), previous)) return(NULL)
  if (!is.null(previous)) unlink(claim, recursive = TRUE, expand = FALSE)
  if (!dir.create(claim, mode = "0700", showWarnings = FALSE)) return(NULL)
  marker <- file.path(claim, as.character(Sys.getpid()))
  if (!dir.create(marker, mode = "0700", showWarnings = FALSE)) {
    unlink(claim, recursive = TRUE, expand = FALSE)
    stop(simpleError(text$queue_write_failed))
  }
  marker
}

review_item <- function(item, decision, queue, home, platform, text, ask = openssl::askpass,
                        confirm = confirm_review, session = NULL) {
  if (is.null(session)) {
    session <- new.env(parent = emptyenv())
    on.exit(clear_review_session(session))
  }
  path <- result_path(queue, item$id)
  if (file.exists(path)) return(invisible(NULL))
  claim <- file.path(dirname(path), ".reviewing")
  previous <- review_owner(claim)
  retry <- !is.null(previous)
  if (review_active(previous)) {
    cat(text$review_in_progress, "\n", sep = "")
    return(invisible(NULL))
  }
  if (retry && decision == "run" && !isTRUE(confirm(text$review_again, text))) {
    log_review(queue, home, item, "later", "waiting", text)
    return(invisible(list(state = "later")))
  }
  marker <- claim_review(path, claim, previous, queue, text)
  if (is.null(marker)) return(invisible(NULL))
  on.exit(if (dir.exists(marker)) unlink(claim, recursive = TRUE, expand = FALSE), add = TRUE)

  result <- if (decision == "decline") {
    list(state = "declined")
  } else {
    tryCatch(run_review_item(item, queue, home, platform, text, ask, confirm, session, retry),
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
  log_review(queue, home, item, decision, result$state, text)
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
    '<!doctype html><html lang="ko"><head><meta charset="utf-8">',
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

review <- function() {
  text <- install_text()
  if (!interactive()) stop(simpleError(text$review_interactive))
  resume <- pause_listener()
  on.exit(resume())
  platform <- desktop_platform(text)
  home <- os_home(list(platform = platform, text = text))
  queue <- queue_directory()
  session <- new.env(parent = emptyenv())
  on.exit(clear_review_session(session), add = TRUE, after = FALSE)
  ids <- request_ids(queue)
  ids <- ids[order(file.mtime(file.path(request_directory(queue, ids), "request.json")), ids)]
  items <- lapply(ids[!file.exists(result_path(queue, ids))], function(id) read_queue_request(queue, id, text))
  dataset <- read_dataset(queue, text)
  items <- Filter(function(item) {
    !is.null(item) && (item$type == "packages" ||
                     (item$type == "run" && identical(item$dataset_id, dataset$id)))
  }, items)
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
    actions <- c("run", if (item$type == "run") "view_code", "decline", "later")
    repeat {
      choice <- utils::menu(unlist(text[actions], use.names = FALSE))
      decision <- if (choice == 0L) "later" else actions[[choice]]
      if (decision != "view_code") break
      cat(clean_console(item$code, multiline = TRUE), "\n", sep = "")
    }
    if (decision == "later") {
      log_review(queue, home, item, "later", "waiting", text)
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
