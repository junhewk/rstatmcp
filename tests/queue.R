library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()
config <- package_ns$installer_config(text)
root <- tempfile("parallel-queue-")
stopifnot(dir.create(root))
queue <- file.path(root, "queue")
directory <- file.path(queue, "requests")
lock <- file.path(directory, ".writer")
stale_token <- "owner-stale-test"
stale_owner <- file.path(lock, stale_token)
columns <- list(score = list(type = "number", range = list(10L, 50L), digits = 0L))
dataset <- list(id = "parallel-test", columns = columns)
package_ns$write_dataset(dataset, queue, text)

run_arguments <- function(value) {
  list(code = paste0("mean(data$score) + ", value),
       summary = text$practice_range, packages = list())
}

marks <- file.path(root, paste0("worker-", seq_len(8L)))
errors <- paste0(marks, ".stderr")
wait_for_files <- function(paths) {
  deadline <- Sys.time() + 20
  while (!all(file.exists(paths))) {
    if (Sys.time() >= deadline) {
      details <- unlist(lapply(errors[file.exists(errors)], readLines, warn = FALSE))
      stop(paste(c("Queue workers did not finish.", details), collapse = "\n"), call. = FALSE)
    }
    Sys.sleep(0.025)
  }
}

launcher <- config$launcher
stopifnot(endsWith(launcher, "server()\n"))
launcher <- paste0(
  substr(launcher, 1L, nchar(launcher) - nchar("server()\n")),
  "root <- ", package_ns$r_path_literal(root), "\n",
  'mark <- file.path(root, paste0("worker-", commandArgs(TRUE)[[1L]]))', "\n",
  'invisible(file.create(paste0(mark, ".ready")))', "\n",
  "deadline <- Sys.time() + 20\n",
  'while (!file.exists(file.path(root, "start"))) {', "\n",
  '  if (Sys.time() >= deadline) stop("Workers did not start")', "\n",
  "  Sys.sleep(0.01)\n}\n",
  'ns <- asNamespace("rstatmcp")', "\n",
  'queue <- file.path(root, "queue")', "\n",
  'text <- ns$install_text()', "\n",
  'request <- jsonlite::parse_json(readLines("stdin", n = 1L))', "\n",
  'item <- ns$validated_request("run", request$params$arguments, ns$read_dataset(queue, text), text)', "\n",
  'id <- ns$enqueue_request(queue, item, text)', "\n",
  'writeLines(ns$wire_json(list(result = ns$tool_content(sprintf(text$request_queued, id)))))', "\n",
  'invisible(file.create(paste0(mark, ".done")))', "\n"
)
script <- file.path(root, "worker.R")
writeBin(charToRaw(launcher), script)
for (index in seq_along(marks)) {
  input <- paste0(marks[[index]], ".stdin")
  output <- paste0(marks[[index]], ".stdout")
  request <- list(jsonrpc = "2.0", id = index, method = "tools/call",
                  params = list(name = "request_run", arguments = run_arguments(index)))
  writeBin(charToRaw(paste0(package_ns$encode_json(request), "\n")), input)
  stopifnot(system2(config$command, c("--vanilla", shQuote(script), as.character(index)),
                    stdin = input, stdout = output, stderr = errors[[index]], wait = FALSE) == 0L)
}
wait_for_files(paste0(marks, ".ready"))
stopifnot(dir.create(directory, mode = "0700"), dir.create(lock, mode = "0700"),
          dir.create(stale_owner, mode = "0700"),
          Sys.setFileTime(lock, Sys.time() - 30))
stopifnot(file.create(file.path(root, "start")))
wait_for_files(paste0(marks, ".done"))

responses <- lapply(paste0(marks, ".stdout"), package_ns$read_json_file)
stopifnot(all(vapply(responses, function(response) {
  is.null(response$error) && !isTRUE(response$result$isError)
}, logical(1L))))
messages <- vapply(responses, function(response) response$result$content[[1L]]$text, character(1L))
stopifnot(setequal(messages, sprintf(text$request_queued, seq_along(marks))))
requests <- lapply(seq_along(marks), function(id) package_ns$read_queue_request(queue, id, text))
stopifnot(identical(vapply(requests, function(record) as.integer(record$id), integer(1L)), 1:8),
          setequal(vapply(requests, "[[", character(1L), "code"), paste0("mean(data$score) + ", 1:8)))
stopifnot(!dir.exists(lock),
          dir.exists(file.path(directory, ".writer-retired", stale_token, stale_token)))
active_owner <- package_ns$acquire_writer(directory, text)
stopifnot(!package_ns$retire_writer(directory, stale_token), dir.exists(active_owner))
blocked_path <- file.path(directory, "stale-probe.json")
stale_commit <- tryCatch(package_ns$write_queue_json(blocked_path, "{}", text, staging = stale_owner),
                         error = identity)
stopifnot(inherits(stale_commit, "error"), !file.exists(blocked_path),
          package_ns$retire_writer(directory, basename(active_owner)), !dir.exists(lock))
if (.Platform$OS.type != "windows") {
  stopifnot(all(file.mode(c(queue, directory, file.path(directory, 1:8))) == as.octmode("0700")))
}

enqueue <- function(value) {
  item <- c(list(type = "run", dataset_id = dataset$id), run_arguments(value))
  package_ns$enqueue_request(queue, item, text)
}
for (index in 9:20) {
  stopifnot(enqueue(index) == index)
}
stopifnot(enqueue(sub("mean(data$score) + ", "", requests[[1L]]$code, fixed = TRUE)) == 1L)
full <- tryCatch(enqueue(21L), error = identity)
stopifnot(inherits(full, "error"), !dir.exists(file.path(directory, ".writer")),
          length(list.files(directory)) == 20L)

dataset$id <- "replacement-test"
package_ns$write_dataset(dataset, queue, text)
stopifnot(dir.create(lock, mode = "0700"), Sys.setFileTime(lock, Sys.time() - 30))
precise <- "9007199254740991"
id <- enqueue(precise)
request <- package_ns$read_queue_request(queue, id, text)
stopifnot(id == 21L, identical(request$dataset_id, dataset$id),
          identical(request$code, run_arguments(precise)$code))
