library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()

check_inbox <- function() {
  root <- tempfile("inbox-test-")
  stopifnot(dir.create(root))
  queue <- file.path(root, "queue")
  inbox <- file.path(root, "rstatmcp-inbox")
  dataset <- list(id = "inbox-test", columns = list(score = list(type = "number", range = list(1L, 9L))))
  package_ns$write_dataset(dataset, queue, text)
  directory <- file.path(queue, "requests")
  # Block creation independently of the UID running R CMD check.
  stopifnot(file.create(directory))
  tool <- function(name, arguments) package_ns$call_queue_tool(name, arguments, queue, text, inbox)
  message <- function(result) result$content[[1L]]$text
  run <- list(code = "mean(data$score)", summary = text$practice_only, packages = list())
  packages <- list(packages = list("stats"))

  stopifnot(isTRUE(tool("request_run", list(code = "system('x')", summary = run$summary,
                                          packages = list()))$isError), !dir.exists(inbox))
  run_reply <- tool("request_run", run)
  run_id <- as.integer(sub("\\.json$", "", list.files(inbox)))
  packages_reply <- tool("request_packages", packages)
  package_id <- setdiff(as.integer(sub("\\.json$", "", list.files(inbox))), run_id)
  known <- c(run_id, package_id)
  stopifnot(length(run_id) == 1L, length(package_id) == 1L,
            all(known >= 100000L & known <= 999999L),
            identical(message(run_reply), sprintf(text$request_queued, run_id)),
            identical(message(packages_reply), sprintf(text$request_queued, package_id)),
            file.mode(inbox) == as.octmode("0700"),
            all(file.mode(list.files(inbox, full.names = TRUE)) == as.octmode("0600")))
  status <- function(id) message(tool("get_status", list(id = id)))
  stopifnot(all(vapply(known, function(id) {
    identical(status(id), sprintf(text$request_waiting, id))
  }, logical(1L))))
  unlink(directory)

  ids <- setdiff(100000L:100020L, known)[1:6]
  put <- function(id, value, folder = inbox) {
    path <- package_ns$inbox_request_path(folder, id)
    writeBin(charToRaw(enc2utf8(package_ns$encode_json(c(list(id = id), value)))), path)
    path
  }
  fixture <- list(type = "packages", packages = list("stats"))
  original_link_target <- put(ids[[1L]], fixture, root)
  stopifnot(file.symlink(original_link_target, package_ns$inbox_request_path(inbox, ids[[1L]])))
  writeBin(raw(package_ns$mcp_line_limit + 1L), package_ns$inbox_request_path(inbox, ids[[2L]]))
  invisible(put(ids[[3L]], list(type = "packages", packages = list("bad-package"))))
  invisible(put(ids[[4L]], c(list(type = "run", dataset_id = dataset$id),
                            list(code = "system('x'); data", summary = run$summary, packages = list()))))
  invisible(put(ids[[5L]], c(list(type = "run", dataset_id = "stale"), run)))
  clash <- file.path(directory, ids[[6L]])
  stopifnot(dir.create(clash, recursive = TRUE))
  existing <- c(list(id = ids[[6L]]), fixture)
  package_ns$write_queue_json(file.path(clash, "request.json"), package_ns$encode_json(existing), text)
  package_ns$write_queue_json(file.path(clash, "result.json"), '{"state":"done"}', text)
  invisible(put(ids[[6L]], list(type = "packages", packages = list("utils"))))

  marker <- file.path(inbox, paste0(".writing-", Sys.getpid(), "-test"))
  stopifnot(dir.create(marker))
  busy <- tool("request_run", list(code = "sum(data$score)", summary = run$summary, packages = list()))
  stopifnot(isTRUE(busy$isError))
  unlink(marker, recursive = TRUE)

  ordinary <- message(tool("request_run", list(code = "sum(data$score)", summary = run$summary, packages = list())))
  stopifnot(identical(ordinary, sprintf(text$request_queued, 1L)))
  for (number in 2:18) {
    item <- package_ns$validated_request("run", list(code = paste0("nrow(data) + ", number),
                                                      summary = run$summary, packages = list()), dataset, text)
    stopifnot(package_ns$enqueue_request(queue, item, text) == number)
  }
  full <- tool("request_run", list(code = "max(data$score)", summary = run$summary, packages = list()))
  stopifnot(isTRUE(full$isError), length(list.files(inbox)) == 8L)

  output <- utils::capture.output(package_ns$import_inbox(queue, text, inbox))
  if (isTRUE(l10n_info()[["UTF-8"]])) stopifnot(identical(output, sprintf(text$inbox_dropped, 6L)))
  stopifnot(!length(list.files(inbox)), file.exists(original_link_target),
            identical(package_ns$read_queue_request(queue, ids[[6L]], text), existing),
            identical(package_ns$read_queue_result(queue, ids[[6L]], text)$state, "done"),
            all(vapply(known, function(id) identical(status(id), sprintf(text$request_waiting, id)), logical(1L))))
  package_ns$write_queue_json(package_ns$result_path(queue, 1L), '{"state":"declined"}', text)
  next_request <- tool("request_run", list(code = "max(data$score)", summary = run$summary, packages = list()))
  stopifnot(identical(message(next_request), sprintf(text$request_queued, 19L)))

  unsafe <- file.path(root, "unsafe-inbox")
  stopifnot(file.symlink(inbox, unsafe),
            inherits(tryCatch(package_ns$inbox_directory(unsafe, text, create = TRUE), error = identity), "error"))
  log <- file.path(root, "startup.log")
  writeLines("sandbox-exec: sandbox_apply: Operation not permitted", log)
  stopifnot(package_ns$sandbox_apply_failed(log))
  writeLines("other startup error", log)
  stopifnot(!package_ns$sandbox_apply_failed(log))
}

if (.Platform$OS.type == "unix") check_inbox()
