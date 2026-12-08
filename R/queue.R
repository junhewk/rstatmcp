queue_directory <- function() {
  file.path(tools::R_user_dir(package_name(), "data"), "queue")
}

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

write_dataset <- function(dataset, queue, text) {
  ensure_directory(queue, text)
  write_queue_json(file.path(queue, "dataset.json"), encode_json(dataset), text)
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

acquire_writer <- function(directory, text) {
  tryCatch({
    ensure_directory(directory, text)
    ensure_directory(file.path(directory, ".writer-retired"), text)
  }, error = function(error) stop(text$queue_write_failed, call. = FALSE))
  lock <- file.path(directory, ".writer")
  candidate <- tempfile(".writer-", tmpdir = directory)
  token <- paste0("owner-", Sys.getpid(), "-", basename(candidate))
  on.exit(unlink(candidate, recursive = TRUE, expand = FALSE))
  if (!dir.create(candidate, showWarnings = FALSE, mode = "0700") ||
      !dir.create(file.path(candidate, token), showWarnings = FALSE, mode = "0700")) {
    stop(text$queue_write_failed, call. = FALSE)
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

enqueue_request <- function(queue, request, text) {
  directory <- file.path(queue, "requests")
  # The cap and deduplication share a short critical section across gateway processes.
  owner <- acquire_writer(directory, text)
  on.exit(if (dir.exists(owner)) retire_writer(directory, basename(owner)))

  dataset <- read_dataset(queue, text)
  if (request$type == "run" && !identical(dataset$id, request$dataset_id)) {
    stop(text$dataset_changed, call. = FALSE)
  }
  ids <- request_ids(queue)
  pending <- ids[!file.exists(result_path(queue, ids))]
  waiting <- 0L
  for (id in pending) {
    previous <- read_queue_request(queue, id, text)
    if (is.null(previous) || previous$type == "obsolete" ||
        (previous$type == "run" && !identical(previous$dataset_id, dataset$id))) {
      next
    }
    if (identical(previous$type, request$type) && identical(previous$code, request$code) &&
        setequal(unlist(previous$packages), unlist(request$packages))) {
      return(id)
    }
    waiting <- waiting + 1L
  }
  if (waiting >= 20L) {
    stop(text$queue_full, call. = FALSE)
  }

  id <- max(c(0L, ids))
  repeat {
    if (id == .Machine$integer.max) {
      stop(text$queue_write_failed, call. = FALSE)
    }
    id <- id + 1L
    claim <- file.path(directory, as.character(id))
    if (dir.create(claim, showWarnings = FALSE, mode = "0700")) {
      break
    }
    if (!file.exists(claim)) {
      stop(text$queue_write_failed, call. = FALSE)
    }
  }
  published <- FALSE
  on.exit(if (!published) unlink(claim, recursive = TRUE, expand = FALSE), add = TRUE, after = FALSE)
  record <- c(list(id = id), request)
  # A reclaimed lease can no longer publish through its unique staging path.
  write_queue_json(file.path(claim, "request.json"), encode_json(record), text, staging = owner)
  published <- TRUE
  id
}
