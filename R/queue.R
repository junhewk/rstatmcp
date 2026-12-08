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
      (!is_json_string(dataset[["id"]]) || !is_json_object(dataset[["columns"]]) ||
       !is_json_array(dataset[["practice"]]) || length(dataset[["practice"]]) != 200L)) {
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
  if (!is.null(request) &&
      (!is_json_number(request[["id"]]) || request[["id"]] != id ||
       !is_json_string(request[["dataset_id"]]) || !is_json_object(request[["spec"]]) ||
       !is_json_string(request[["reason"]]))) {
    stop(text$queue_unreadable, call. = FALSE)
  }
  request
}

# Keep specification numbers round-trippable. Key order only matters for recode groups.
request_json <- function(value, sort_keys = FALSE) {
  if (is_json_number(value)) {
    return(sub(",", ".", sprintf("%.17g", as.double(value)), fixed = TRUE))
  }
  if (!is.list(value)) {
    return(encode_json(value))
  }
  if (is_json_object(value)) {
    keys <- names(value)
    if (sort_keys) {
      keys <- sort(keys, method = "radix")
    }
    recode <- identical(value[["type"]], "recode")
    entries <- vapply(keys, function(key) {
      sort_child <- sort_keys && !(recode && key == "groups")
      paste0(encode_json(key), ":", request_json(value[[key]], sort_keys = sort_child))
    }, character(1L))
    return(paste0("{", paste(entries, collapse = ","), "}"))
  }
  entries <- vapply(value, request_json, character(1L), sort_keys = sort_keys)
  paste0("[", paste(entries, collapse = ","), "]")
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

enqueue_request <- function(queue, dataset_id, spec, reason, text) {
  directory <- file.path(queue, "requests")
  # The cap and deduplication share a short critical section across gateway processes.
  owner <- acquire_writer(directory, text)
  on.exit(if (dir.exists(owner)) retire_writer(directory, basename(owner)))

  if (!identical(read_dataset(queue, text)$id, dataset_id)) {
    stop(text$dataset_changed, call. = FALSE)
  }
  ids <- suppressWarnings(as.integer(list.files(directory, pattern = "^[1-9][0-9]*$")))
  ids <- ids[!is.na(ids)]
  pending <- ids[!file.exists(file.path(directory, ids, "result.json"))]
  waiting <- 0L
  encoded_spec <- request_json(spec, sort_keys = TRUE)
  for (id in pending) {
    request <- read_queue_request(queue, id, text)
    if (is.null(request) || !identical(request$dataset_id, dataset_id)) {
      next
    }
    if (identical(request_json(request$spec, sort_keys = TRUE), encoded_spec)) {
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
  record <- list(id = id, dataset_id = dataset_id, spec = spec, reason = reason)
  # A reclaimed lease can no longer publish through its unique staging path.
  write_queue_json(file.path(claim, "request.json"), request_json(record), text, staging = owner)
  published <- TRUE
  id
}
