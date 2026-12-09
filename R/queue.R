queue_directory <- function() {
  file.path(tempdir(), package_name(), "queue")
}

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

write_queue_json <- function(path, json, text) {
  tryCatch(suppressWarnings({
    mode <- if (.Platform$OS.type == "windows") NULL else "0600"
    write_atomic(path, charToRaw(enc2utf8(paste0(json, "\n"))), text, mode = mode)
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

enqueue_request <- function(queue, request, text, on_added = NULL) {
  dataset <- read_dataset(queue, text)
  if (request$type == "run" && !identical(dataset$id, request$dataset_id)) {
    stop(simpleError(text$dataset_changed))
  }
  duplicate <- check_request_capacity(request, waiting_requests(queue, dataset, text), text)
  if (!is.null(duplicate)) return(duplicate)

  number <- max(c(0L, request_ids(queue)))
  if (number == .Machine$integer.max) stop(simpleError(text$queue_write_failed))
  id <- number + 1L
  directory <- request_directory(queue, id)
  ensure_directory(dirname(directory), text)
  created <- published <- FALSE
  on.exit(if (created && !published) unlink(directory, recursive = TRUE, expand = FALSE))
  suspendInterrupts({
    created <- dir.create(directory, mode = "0700", showWarnings = FALSE)
    if (!created) stop(simpleError(text$queue_write_failed))
    write_queue_json(file.path(directory, "request.json"), encode_json(c(list(id = id), request)), text)
    published <- TRUE
  })
  if (!is.null(on_added)) on_added(id)
  id
}
