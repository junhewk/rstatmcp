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
columns <- list(score = list(type = "number", range = list(10L, 50L)))
dataset <- list(id = "parallel-test", columns = columns, practice = rep(list(list(score = 20L)), 200L))
package_ns$write_dataset(dataset, queue, text)

make_spec <- function(value) {
  list(filter = list(list(column = "score", op = ">=", value = value)),
       analysis = list(type = "mean_sd", column = "score"))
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
  'server(file.path(root, "queue"))', "\n",
  'invisible(file.create(paste0(mark, ".done")))', "\n"
)
script <- file.path(root, "worker.R")
writeBin(charToRaw(launcher), script)
for (index in seq_along(marks)) {
  input <- paste0(marks[[index]], ".stdin")
  output <- paste0(marks[[index]], ".stdout")
  request <- list(jsonrpc = "2.0", id = index, method = "tools/call",
                  params = list(name = "request_analysis",
                                arguments = list(spec = make_spec(index), reason = "Parallel request")))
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
          setequal(vapply(requests, function(record) as.integer(record$spec$filter[[1L]]$value),
                          integer(1L)), 1:8))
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
  spec <- package_ns$validate_spec(make_spec(value), columns, text)$spec
  package_ns$enqueue_request(queue, dataset$id, spec, "Queue test", text)
}
for (index in 9:20) {
  stopifnot(enqueue(index) == index)
}
stopifnot(enqueue(requests[[1L]]$spec$filter[[1L]]$value) == 1L)
full <- tryCatch(enqueue(21L), error = identity)
stopifnot(inherits(full, "error"), !dir.exists(file.path(directory, ".writer")),
          length(list.files(directory)) == 20L)

dataset$id <- "replacement-test"
package_ns$write_dataset(dataset, queue, text)
stopifnot(dir.create(lock, mode = "0700"), Sys.setFileTime(lock, Sys.time() - 30))
precise <- 9007199254740991
id <- enqueue(precise)
request <- package_ns$read_queue_request(queue, id, text)
stopifnot(id == 21L, identical(request$dataset_id, dataset$id),
          as.numeric(request$spec$filter[[1L]]$value) == precise)
