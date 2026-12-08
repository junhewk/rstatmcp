library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()

check_profile <- function(root) {
  home <- file.path(root, 'user "home"')
  output <- file.path(home, "result folder")
  work <- file.path(root, "temporary")
  library_dir <- file.path(home, "Library", "R")
  executable <- file.path(root, "R")
  stopifnot(dir.create(output, recursive = TRUE), dir.create(work),
            dir.create(library_dir, recursive = TRUE), file.create(executable))
  profile <- package_ns$sandbox_profile(executable, library_dir, home, output, work)
  quoted <- function(path) package_ns$encode_json(normalizePath(path, mustWork = FALSE))
  subpath <- function(path) paste0("(subpath ", quoted(path), ")")
  lines <- strsplit(profile, "\n", fixed = TRUE)[[1L]]
  stopifnot(all(c("(version 1)", "(deny network*)", "(deny appleevent-send)",
                  "(deny process-exec*)", "(deny file-write*)", "(deny signal (target others))") %in% lines),
            startsWith(lines[[6L]], paste0("(allow process-exec* (literal ", quoted(executable), ")")),
            all(vapply(c("/bin/sh", "/bin/bash", "/usr/bin/uname"), function(path) {
              grepl(paste0("(literal ", quoted(path), ")"), lines[[6L]], fixed = TRUE)
            }, logical(1L))),
            all(vapply(c(home, "/Users", "/Volumes", "/private/tmp", "/private/var/folders"), function(path) {
              grepl(subpath(path), lines[[7L]], fixed = TRUE)
            }, logical(1L))),
            all(vapply(c(library_dir, file.path(home, "Library", "Fonts"), output, work), function(path) {
              grepl(subpath(path), lines[[8L]], fixed = TRUE)
            }, logical(1L))),
            identical(lines[[10L]], paste("(allow file-write*", subpath(output), subpath(work),
                                         '(literal "/dev/null"))')))
}

check_worker <- function(root) {
  output_name <- if (isTRUE(l10n_info()[["UTF-8"]])) "\ud55c\uae00 \uacb0\uacfc" else "result folder"
  output <- file.path(root, output_name)
  errors <- file.path(root, "errors")
  stopifnot(dir.create(output), dir.create(errors))
  png_supported <- capabilities("png") && capabilities("cairo")
  code <- paste(
    'stopifnot(identical(Sys.getenv("RSTATMCP_TEST_INHERITED"), ""))',
    'stopifnot(identical(names(data), "score"))',
    'global_probe <- TRUE',
    'stopifnot(exists("global_probe", envir = globalenv(), inherits = FALSE))',
    'staged <- list.files(commandArgs(TRUE)[[1L]], recursive = TRUE, all.files = TRUE)',
    'stopifnot(all(staged %in% c("runner.R", "ko.json", "code.R", "startup.log")))',
    'mean(data$score)',
    'message("recorded message")',
    'warning("recorded warning")',
    if (png_supported) 'options(bitmapType = "cairo"); plot(data$score); plot(data$score)',
    'grDevices::pdf("second.pdf"); plot(data$score)',
    'dir.create("nested"); writeLines("relative output", "nested/made.txt")',
    sep = "\n"
  )
  data <- data.frame(score = c(1, 3, 5))
  run <- function(code, directory) {
    package_ns$run_worker(code, data, directory, text, "linux", root, allow_unsandboxed = TRUE)
  }
  inherited <- Sys.getenv("RSTATMCP_TEST_INHERITED", unset = NA_character_)
  Sys.setenv(RSTATMCP_TEST_INHERITED = "parent only")
  on.exit(if (is.na(inherited)) Sys.unsetenv("RSTATMCP_TEST_INHERITED") else
    Sys.setenv(RSTATMCP_TEST_INHERITED = inherited))
  success <- run(code, output)
  stopifnot(isTRUE(success$ok))
  stopifnot(setequal(package_ns$practice_files(output),
                     c("output.txt", if (png_supported) c("plot01.png", "plot02.png"),
                       "second.pdf", "nested/made.txt")),
            identical(readLines(file.path(output, "nested", "made.txt")), "relative output"))
  log <- readLines(file.path(output, "output.txt"), encoding = "UTF-8")
  if (isTRUE(l10n_info()[["UTF-8"]])) {
    stopifnot(identical(log[[1L]], sprintf(text$real_run_header, "3", "1")))
  }
  stopifnot("[1] 3" %in% log, any(grepl("recorded message", log, fixed = TRUE)),
            any(grepl("recorded warning", log, fixed = TRUE)))
  if (png_supported) {
    for (plot in c("plot01.png", "plot02.png")) {
      header <- readBin(file.path(output, plot), "raw", n = 24L)
      stopifnot(identical(head(header, 8L), as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))),
                identical(readBin(header[17:24], "integer", n = 2L, size = 4L, endian = "big"),
                          c(1600L, 1200L)))
    }
  }
  pdf <- package_ns$read_file_bytes(file.path(output, "second.pdf"))
  stopifnot(rawToChar(head(pdf, 4L)) == "%PDF", grepl("%%EOF", rawToChar(tail(pdf, 10L)), fixed = TRUE))
  failure <- run('1\nstop("worker error")\n2', errors)
  failure_log <- readLines(file.path(errors, "output.txt"), encoding = "UTF-8")
  stopifnot(!failure$ok, failure$expression == 2L, identical(failure$message, "worker error"),
            length(failure_log) == 2L, identical(failure_log[[2L]], "[1] 1"))
  blocked <- tryCatch(package_ns$run_worker("1", data, errors, text, "linux", root), error = identity)
  stopifnot(inherits(blocked, "error"))

  columns <- list(score = list(type = "number", range = list(1, 5), digits = 1L))
  practice <- package_ns$run_practice(
    'stopifnot(nrow(data) == 200L, identical(names(data), "score"))',
    columns, text, "linux", root
  )
  stopifnot(practice$ok)

  stopifnot(file.symlink(file.path(errors, "output.txt"), file.path(output, "linked-file")),
            file.symlink(errors, file.path(output, "linked-folder")),
            !package_ns$worker_file(file.path(output, "linked-file")),
            "linked-folder" %in% package_ns$practice_files(output),
            !"linked-folder/output.txt" %in% package_ns$practice_files(output))
}

check_review <- function(root) {
  storage <- file.path(root, "storage")
  queue <- file.path(storage, "queue")
  inbox <- file.path(root, "inbox")
  home <- file.path(root, "review home")
  private_folder <- file.path(root, "PRIVATE_CSV_FOLDER")
  private_name <- "PRIVATE_CSV_FILENAME.csv"
  path <- file.path(private_folder, private_name)
  stopifnot(dir.create(home), dir.create(private_folder))
  size <- 120L
  marker <- "9876543212345"
  values <- as.character(rep(1:10, each = 12L))
  values[[size]] <- marker
  real <- data.frame(score = values, arm = c(rep("PRIVATE_RARE_CATEGORY", 3L), rep("A", 57L), rep("B", 60L)),
                     patient_name = paste0("PRIVATE_ROW_", seq_len(size)))
  write.csv(real, path, row.names = FALSE)
  password <- "synthetic test password"
  invisible(utils::capture.output(package_ns$add_data_file(queue, text, choose_file = function() path,
    ask = function(prompt) password, select = function(profiles, id, text) package_ns$prepare_dataset(profiles, id))))
  dataset <- package_ns$read_dataset(queue, text)
  dataset_id <- dataset$id
  stopifnot(!exists(".data_session", envir = package_ns, inherits = FALSE))

  live <- package_ns$register_live_session(inbox, text)
  wire <- character()
  exchange_contents <- character()
  tool <- function(name, arguments = NULL, text_only = TRUE, error = FALSE) {
    console <- utils::capture.output(result <- package_ns$relay_call(name, arguments, inbox, text,
      sleep = function(delay) {
        stopifnot(package_ns$listen_once(live, queue, home, text))
        paths <- list.files(inbox, pattern = "\\.json$", full.names = TRUE, recursive = TRUE)
        exchange_contents <<- c(exchange_contents, vapply(paths, package_ns$read_json_text, character(1L)))
      }))
    wire <<- c(wire, package_ns$wire_json(list(result = result)))
    stopifnot(identical(isTRUE(result$isError), error))
    if (name == "request_run" && !error) {
      stopifnot(length(console) == 2L, identical(console[[2L]], text$review_requests))
    }
    if (text_only) result$content[[1L]]$text else result$content
  }
  request <- function(id, code) {
    reply <- tool("request_run", list(code = code, summary = "\ucd5c\ub313\uac12\uc744 \ucd9c\ub825\ud569\ub2c8\ub2e4.",
                                     packages = list()))
    stopifnot(identical(reply, sprintf(text$request_queued, id)))
  }
  status <- function(id) tool("get_status", list(id = id))
  invisible(tool("describe_data"))
  picks <- 0L
  ask <- function(prompt) {
    stopifnot(identical(prompt, text$vault_password))
    picks <<- picks + 1L
    password
  }
  session <- new.env(parent = emptyenv())
  on.exit(package_ns$clear_review_session(session))
  prompts <- character()
  confirm <- function(prompt, text) {
    prompts <<- c(prompts, prompt)
    FALSE
  }
  perform <- function(id, decision = "run", confirmation = confirm) {
    item <- package_ns$read_queue_request(queue, id, text)
    console <- utils::capture.output(result <- package_ns$review_item(
      item, decision, queue, home, "linux", text, ask, confirmation, session
    ))
    list(result = result, console = console)
  }

  real_png <- "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR4nGNgYGD4DwABBAEAX+XDSwAAAABJRU5ErkJggg=="
  code <- paste('cat(sprintf("%.0f", max(data$score, na.rm = TRUE)), "\\n")',
                sprintf('writeBin(jsonlite::base64_dec(paste0("%s", "%s")), "real.png")',
                        substr(real_png, 1L, 40L), substring(real_png, 41L)), sep = "\n")
  request(1L, code)
  stopifnot(identical(status(1L), sprintf(text$request_waiting, 1L)))
  claim <- file.path(dirname(package_ns$result_path(queue, 1L)), ".reviewing")
  running <- file.path(claim, as.character(Sys.getpid()))
  stopifnot(dir.create(running, recursive = TRUE))
  busy <- perform(1L)
  stopifnot(is.null(busy$result), identical(busy$console, text$review_in_progress), !length(prompts))
  unlink(running, recursive = TRUE)

  results <- file.path(home, "rstatmcp-results")
  old_result <- file.path(results, paste0(Sys.Date(), "_1"))
  stopifnot(dir.create(old_result, recursive = TRUE))
  writeLines("previous run", file.path(old_result, "output.txt"))
  log <- file.path(results, text$log_filename)
  history <- paste0(
    package_ns$audit_row(c("time", "number", "summary", "decision", "outcome")),
    package_ns$audit_row(c("2026-01-01 10:00:00 +0900", "99", text$packages_summary, "decline", "declined"))
  )
  writeBin(c(as.raw(c(239, 187, 191)), charToRaw(enc2utf8(history))), log)

  stopifnot(identical(perform(1L)$result$state, "later"), identical(prompts, text$review_again),
            dir.exists(claim), identical(status(1L), sprintf(text$request_waiting, 1L)), picks == 0L)
  approved <- perform(1L, confirmation = function(prompt, text) identical(prompt, text$review_again))$result
  prompts <- character()
  done <- tool("get_status", list(id = 1L), text_only = FALSE)
  stopifnot(identical(approved$state, "done"), picks == 1L,
            !dir.exists(claim), startsWith(approved$output, paste0(old_result, "-retry-")),
            identical(readLines(file.path(old_result, "output.txt")), "previous run"),
            identical(session$id, dataset_id),
            identical(names(session$data), names(dataset$columns)),
            identical(package_ns$read_dataset(queue, text)$id, dataset_id),
            identical(done, list(list(type = "text", text = sprintf(text$request_done, 1L)))),
            identical(package_ns$read_file_bytes(file.path(approved$output, "real.png")),
                      jsonlite::base64_dec(real_png)),
            !dir.exists(file.path(results, text$practice_folder)),
            any(grepl(marker, readLines(file.path(approved$output, "output.txt")), fixed = TRUE)))
  viewer_page <- NULL
  local_output <- utils::capture.output(package_ns$show_real_results(approved$output, text,
    viewer = function(path) viewer_page <<- path))
  stopifnot(marker %in% trimws(local_output), identical(dirname(viewer_page), tempdir()),
            grepl(paste0("data:image/png;base64,", real_png), package_ns$read_json_text(viewer_page), fixed = TRUE),
            !exists("data", envir = .GlobalEnv, inherits = FALSE),
            !exists("score", envir = .GlobalEnv, inherits = FALSE))
  script <- package_ns$read_json_text(file.path(approved$output, "analysis.R"))
  stopifnot(grepl("reload_data(file.choose(),", script, fixed = TRUE),
            endsWith(script, paste0(code, "\n")), length(parse(text = script)) == 3L,
            !grepl(marker, script, fixed = TRUE), !grepl(basename(path), script, fixed = TRUE))

  request(2L, 'score <- max(data$score, na.rm = TRUE)\nif (score > 1000) stop(sprintf("%.0f", score))')
  failed <- perform(2L)
  stopifnot(identical(failed$result$state, "failed"),
            marker %in% failed$console, !length(prompts), picks == 1L,
            identical(failed$console[[1L]], text$real_failed),
            identical(status(2L), sprintf(text$request_failed, 2L)),
            identical(package_ns$read_queue_result(queue, 2L, text), list(state = "failed")))

  # Old records may include a previously shared real error.
  package_ns$write_queue_json(package_ns$result_path(queue, 2L),
                              package_ns$encode_json(list(state = "failed", shared_error = marker)), text)
  stopifnot(identical(status(2L), sprintf(text$request_failed, 2L)))
  package_ns$write_queue_json(package_ns$result_path(queue, 2L), '{"state":"failed"}', text)

  assign("live_previous", 1L, envir = .GlobalEnv)
  on.exit(rm("live_previous", envir = .GlobalEnv), add = TRUE)
  preflight <- tool("request_run", list(code = "nrow(data) + live_previous",
                                       summary = text$practice_range, packages = list()), error = TRUE)
  stopifnot(grepl("live_previous", preflight, fixed = TRUE),
            identical(package_ns$request_ids(queue), 1:2), picks == 1L)
  missing <- "rstatmcp.NotInstalled.TestPackage"
  refused <- tool("request_run", list(code = "nrow(data)", summary = text$practice_range,
                                       packages = list(missing)), error = TRUE)
  stopifnot(grepl(missing, refused, fixed = TRUE), grepl("request_packages", refused, fixed = TRUE),
            identical(package_ns$request_ids(queue), 1:2))
  package_ns$clear_review_session(session)

  stopifnot(identical(tool("request_packages", list(packages = list("stats"))), sprintf(text$request_queued, 3L)),
            identical(perform(3L, "decline")$result$state, "declined"),
            identical(status(3L), sprintf(text$request_declined, 3L)),
            identical(tool("request_packages", list(packages = list("stats"))), sprintf(text$request_queued, 4L)),
            identical(perform(4L)$result$state, "done"),
            identical(status(4L), sprintf(text$packages_done, 4L)))

  bypass <- list(type = "run", dataset_id = dataset_id, code = "data <- iris", summary = text$practice_range,
                 packages = list())
  stopifnot(package_ns$enqueue_request(queue, bypass, text) == 5L)
  rechecked <- perform(5L)
  stopifnot(identical(rechecked$result$state, "failed"), picks == 1L,
            text$data_replaced %in% rechecked$console,
            identical(status(5L), sprintf(text$request_failed, 5L)))

  bytes <- package_ns$read_file_bytes(log)
  stopifnot(identical(head(bytes, 3L), as.raw(c(239, 187, 191))))
  rows <- read.csv(text = package_ns$utf8_text(bytes[-(1:3)]), encoding = "UTF-8", check.names = FALSE)
  outcomes <- text$log_outcomes
  stopifnot(identical(names(rows), unlist(text$log_headings)),
            identical(rows[[2L]], c(99L, 1L, 1:5)),
            identical(rows[[4L]], c(text$decline, text$later, rep(text$run, 2L), text$decline, rep(text$run, 2L))),
            identical(rows[[5L]], c(outcomes$declined, outcomes$waiting, outcomes$done, outcomes$failed,
                                     outcomes$declined, outcomes$done, outcomes$failed)),
            identical(package_ns$audit_row(c("=A1", " +A1", "-A1", "@A1")),
                      "\"'=A1\",\"' +A1\",\"'-A1\",\"'@A1\"\r\n"))
  stored <- list.files(c(storage, inbox), all.files = TRUE, recursive = TRUE, full.names = TRUE)
  results_files <- list.files(results, all.files = TRUE, recursive = TRUE, full.names = TRUE)
  for (secret in c(marker, "PRIVATE_ROW_", "PRIVATE_RARE_CATEGORY", password)) {
    stopifnot(!any(grepl(secret, c(wire, exchange_contents), fixed = TRUE, useBytes = TRUE)),
              !any(vapply(stored, function(file) {
                length(grepRaw(secret, package_ns$read_file_bytes(file), fixed = TRUE)) > 0L
              }, logical(1L))))
  }
  stopifnot(!any(grepl(real_png, c(wire, exchange_contents), fixed = TRUE)))
  for (secret in c(basename(private_folder), private_name)) {
    stopifnot(!any(grepl(secret, wire, fixed = TRUE, useBytes = TRUE)),
              !any(vapply(c(stored, results_files), function(file) {
                length(grepRaw(secret, package_ns$read_file_bytes(file), fixed = TRUE)) > 0L
              }, logical(1L))))
  }
  stopifnot(!length(ls(session)), !exists(".data_session", envir = package_ns, inherits = FALSE))
}

check_linux <- function() {
  original_locale <- Sys.getlocale("LC_CTYPE")
  on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", original_locale)))
  if (!isTRUE(l10n_info()[["UTF-8"]])) suppressWarnings(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
  root <- tempfile("runner-review-")
  stopifnot(dir.create(root))
  check_profile(root)
  check_worker(root)
  if (isTRUE(l10n_info()[["UTF-8"]])) check_review(root)
}

if (identical(Sys.info()[["sysname"]], "Linux")) check_linux()
