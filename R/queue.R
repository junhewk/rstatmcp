queue_directory <- function() {
  file.path(tools::R_user_dir(package_name(), "data"), "queue")
}

first_inbox_id <- 100000L
last_inbox_id <- 999999L
waiting_limit <- 20L

read_queue_json <- function(path, text) {
  if (!file.exists(path)) {
    return(NULL)
  }
  value <- tryCatch(suppressWarnings(read_json_file(path)), error = function(error) NULL)
  if (!is_json_object(value)) {
    stop(text$queue_unreadable, call. = FALSE)
  }
  value
}

read_dataset <- function(queue, text) {
  dataset <- read_queue_json(file.path(queue, "dataset.json"), text)
  if (!is.null(dataset) &&
      (!is_json_string(dataset[["id"]]) || !is_json_object(dataset[["columns"]]))) {
    stop(text$queue_unreadable, call. = FALSE)
  }
  dataset
}

write_queue_json <- function(path, json, text, staging = dirname(path)) {
  tryCatch(suppressWarnings({
    mode <- if (.Platform$OS.type == "windows") NULL else "0600"
    write_atomic(path, charToRaw(enc2utf8(paste0(json, "\n"))), text, mode = mode, staging = staging)
  }), error = function(error) stop(text$queue_write_failed, call. = FALSE))
}

write_dataset <- function(dataset, queue, text, staging = queue) {
  ensure_directory(queue, text)
  write_queue_json(file.path(queue, "dataset.json"), encode_json(dataset), text, staging)
}

read_queue_request <- function(queue, id, text) {
  request <- read_queue_json(file.path(queue, "requests", as.character(id), "request.json"), text)
  if (is.null(request)) {
    return(NULL)
  }
  if (!is_json_number(request[["id"]]) || request[["id"]] != id) {
    stop(text$queue_unreadable, call. = FALSE)
  }
  if (is.null(request[["type"]]) && is_json_object(request[["spec"]])) {
    return(list(id = id, type = "obsolete"))
  }
  type <- request[["type"]]
  if (!is_json_string(type) || !type %in% c("run", "packages") ||
      !is_json_array(request[["packages"]]) ||
      (type == "run" && (!is_json_string(request[["dataset_id"]]) ||
                         !is_json_string(request[["summary"]]) || !is_json_string(request[["code"]])))) {
    stop(text$queue_unreadable, call. = FALSE)
  }
  request
}

result_path <- function(queue, id) {
  file.path(queue, "requests", as.character(id), "result.json")
}

request_ids <- function(queue) {
  ids <- suppressWarnings(as.integer(list.files(file.path(queue, "requests"), pattern = "^[1-9][0-9]*$")))
  sort(ids[!is.na(ids)])
}

request_directory <- function(queue, id) {
  file.path(queue, "requests", as.character(id))
}

request_slot_exists <- function(queue, id) {
  path <- request_directory(queue, id)
  file.exists(path) || isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))
}

waiting_requests <- function(queue, dataset, text) {
  ids <- request_ids(queue)
  pending <- ids[!file.exists(result_path(queue, ids))]
  Filter(function(item) {
    !is.null(item) && (item$type == "packages" ||
                     (item$type == "run" && identical(item$dataset_id, dataset$id)))
  }, lapply(pending, function(id) read_queue_request(queue, id, text)))
}

check_request_capacity <- function(request, waiting, text) {
  for (item in waiting) {
    if (identical(item$type, request$type) && identical(item$code, request$code) &&
        setequal(unlist(item$packages), unlist(request$packages))) {
      return(as.integer(item$id))
    }
  }
  if (length(waiting) >= waiting_limit) stop(simpleError(text$queue_full))
  NULL
}

read_queue_result <- function(queue, id, text) {
  result <- read_queue_json(result_path(queue, id), text)
  if (!is.null(result) &&
      (!is_json_string(result[["state"]]) || !result$state %in% c("declined", "done", "failed"))) {
    stop(text$queue_unreadable, call. = FALSE)
  }
  result
}

retire_writer <- function(directory, token) {
  retired <- file.path(directory, ".writer-retired", token)
  if (suppressWarnings(file.rename(file.path(directory, ".writer"), retired))) {
    # Keep the owner directory so a delayed reaper cannot replace this destination.
    staged <- list.files(file.path(retired, token), all.files = TRUE, no.. = TRUE, full.names = TRUE)
    unlink(staged, recursive = TRUE, expand = FALSE)
    return(TRUE)
  }
  FALSE
}

queue_unwritable <- function(text) {
  stop(errorCondition(text$queue_write_failed, class = "rstatmcp_queue_unwritable"))
}

acquire_writer <- function(directory, text) {
  tryCatch({
    ensure_directory(directory, text)
    ensure_directory(file.path(directory, ".writer-retired"), text)
  }, error = function(error) queue_unwritable(text))
  lock <- file.path(directory, ".writer")
  candidate <- tempfile(".writer-", tmpdir = directory)
  token <- paste0("owner-", Sys.getpid(), "-", basename(candidate))
  on.exit(unlink(candidate, recursive = TRUE, expand = FALSE))
  if (!dir.create(candidate, showWarnings = FALSE, mode = "0700") ||
      !dir.create(file.path(candidate, token), showWarnings = FALSE, mode = "0700")) {
    queue_unwritable(text)
  }
  deadline <- Sys.time() + 3
  repeat {
    entries <- list.files(lock, all.files = TRUE, no.. = TRUE)
    modified <- as.numeric(file.mtime(lock))
    stale <- !is.na(modified) && as.numeric(Sys.time()) - modified > 10
    # Unix can atomically replace the empty lock used by earlier versions.
    replace_empty <- stale && !length(entries) && .Platform$OS.type != "windows"
    if (is.na(modified) || replace_empty) {
      suppressWarnings(Sys.setFileTime(candidate, Sys.time()))
      if (suppressWarnings(file.rename(candidate, lock))) {
        return(file.path(lock, token))
      }
    } else if (stale) {
      if (length(entries) == 1L && startsWith(entries, "owner-") &&
          dir.exists(file.path(lock, entries))) {
        retire_writer(directory, entries)
      } else if (identical(entries, list.files(lock, all.files = TRUE, no.. = TRUE)) &&
                 identical(modified, as.numeric(file.mtime(lock)))) {
        # Windows also rejects renaming a directory over an existing empty directory.
        retire_writer(directory, paste0("legacy-", sprintf("%.6f", modified)))
      }
    }
    if (Sys.time() >= deadline) {
      stop(text$queue_busy, call. = FALSE)
    }
    Sys.sleep(0.01)
  }
}

publish_request <- function(queue, id, request, owner, text) {
  claim <- request_directory(queue, id)
  if (!dir.create(claim, showWarnings = FALSE, mode = "0700")) {
    if (request_slot_exists(queue, id)) return(FALSE)
    queue_unwritable(text)
  }
  published <- FALSE
  on.exit(if (!published) unlink(claim, recursive = TRUE, expand = FALSE))
  json <- encode_json(c(list(id = id), request))
  # A reclaimed lease can no longer publish through its unique staging path.
  tryCatch(write_queue_json(file.path(claim, "request.json"), json, text, staging = owner),
           error = function(error) {
             if (!dir.exists(owner)) stop(simpleError(text$queue_busy))
             queue_unwritable(text)
           })
  published <- TRUE
  TRUE
}

enqueue_request <- function(queue, request, text, inbox = NULL) {
  directory <- file.path(queue, "requests")
  # The cap and deduplication share a short critical section across gateway processes.
  owner <- acquire_writer(directory, text)
  on.exit(if (dir.exists(owner)) retire_writer(directory, basename(owner)))
  inbox <- optional_inbox(inbox, text)
  if (inbox_writing(inbox)) stop(simpleError(text$queue_busy))

  dataset <- read_dataset(queue, text)
  if (request$type == "run" && !identical(dataset$id, request$dataset_id)) {
    stop(text$dataset_changed, call. = FALSE)
  }
  pending <- c(waiting_requests(queue, dataset, text), waiting_inbox_requests(inbox, queue, dataset, text))
  duplicate <- check_request_capacity(request, pending, text)
  if (!is.null(duplicate)) return(duplicate)

  ordinary <- request_ids(queue)
  id <- max(c(0L, ordinary[ordinary < first_inbox_id]))
  while (id < first_inbox_id - 1L) {
    id <- id + 1L
    if (publish_request(queue, id, request, owner, text)) return(id)
  }
  stop(simpleError(text$queue_write_failed))
}
