request_inbox <- function(text, platform = desktop_platform(text)) {
  root <- if (platform == "darwin") {
    tryCatch(suppressWarnings(system2("/usr/bin/getconf", "DARWIN_USER_TEMP_DIR",
                                       stdout = TRUE, stderr = FALSE, timeout = 3L)),
             error = function(error) character())
  } else dirname(tempdir())
  if (length(root) != 1L || !is.null(attr(root, "status")) || !dir.exists(root)) return(NULL)
  file.path(normalize_directory(root), "rstatmcp-inbox")
}

inbox_directory <- function(path, text, create = FALSE) {
  if (is.null(path) || isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) {
    stop(simpleError(text$inbox_unavailable))
  }
  if (!file.exists(path)) {
    if (!create) return(NULL)
    dir.create(path, showWarnings = FALSE, mode = "0700")
  }
  if (!dir.exists(path) || isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) {
    stop(simpleError(text$inbox_unavailable))
  }
  if (.Platform$OS.type == "windows") {
    script <- paste0("$item = Get-Item -Force -LiteralPath (", powershell_path(path), "); ",
                     "$sid = [Security.Principal.WindowsIdentity]::GetCurrent().User; ",
                     "if (!$item.Attributes.HasFlag([IO.FileAttributes]::ReparsePoint) ",
                     "-and ($item.GetAccessControl().GetOwner([Security.Principal.SecurityIdentifier]) ",
                     "-eq $sid)) { 'owned' }")
    if (!identical(windows_powershell(script), "owned")) stop(simpleError(text$inbox_unavailable))
  } else {
    uid <- file.info(c(path, tempdir()))$uid
    if (length(uid) != 2L || anyNA(uid) || uid[[1L]] != uid[[2L]]) stop(simpleError(text$inbox_unavailable))
    if (!isTRUE(file.mode(path) == as.octmode("0700")) &&
        !(create && isTRUE(Sys.chmod(path, "0700", use_umask = FALSE)))) {
      stop(simpleError(text$inbox_unavailable))
    }
  }
  path
}

optional_inbox <- function(path, text) {
  tryCatch(inbox_directory(path, text), error = function(error) NULL)
}

read_inbox_bytes <- function(path) {
  if (!worker_file(path)) return(NULL)
  if (.Platform$OS.type == "unix") {
    # Pin the directory entry before opening it, even if its sender renames it.
    pinned <- tempfile(".rstatmcp-read-", tmpdir = dirname(dirname(path)))
    if (!dir.create(pinned, showWarnings = FALSE, mode = "0700")) return(NULL)
    on.exit(unlink(pinned, recursive = TRUE, expand = FALSE))
    snapshot <- file.path(pinned, "request.json")
    if (system2("/bin/ln", c("-P", shQuote(c(path, snapshot), type = "sh")),
                stdout = FALSE, stderr = FALSE) != 0L || !worker_file(snapshot)) return(NULL)
    path <- snapshot
  } else {
    script <- paste0("$item = Get-Item -Force -LiteralPath (", powershell_path(path), "); ",
                     "if (!$item.Attributes.HasFlag([IO.FileAttributes]::ReparsePoint)) { 'file' }")
    if (!identical(windows_powershell(script), "file")) return(NULL)
  }
  size <- file.size(path)
  if (is.na(size) || size < 1L || size > mcp_line_limit) return(NULL)
  input <- file(path, open = "rb", raw = TRUE, blocking = FALSE)
  on.exit(close(input), add = TRUE, after = FALSE)
  bytes <- readBin(input, "raw", n = mcp_line_limit + 1L)
  if (length(bytes) <= mcp_line_limit) bytes
}

read_inbox_request <- function(path, queue, dataset, text) {
  filename <- basename(path)
  if (!grepl("^[1-9][0-9]{5}\\.json\\z", filename, perl = TRUE)) return(NULL)
  id <- as.integer(substr(filename, 1L, 6L))
  if (request_slot_exists(queue, id)) return(NULL)
  tryCatch(suppressWarnings({
    bytes <- read_inbox_bytes(path)
    if (is.null(bytes)) return(NULL)
    value <- jsonlite::parse_json(utf8_text(bytes), simplifyVector = FALSE)
    type <- value[["type"]]
    number <- value[["id"]]
    if (!is_json_object(value) || !is_json_string(type) || !type %in% c("run", "packages") ||
        !is_json_number(number) || number != id) return(NULL)
    fields <- request_arguments(type)
    check_fields(value, c("id", "type", if (type == "run") "dataset_id", fields), text)
    if (type == "run" && !identical(value[["dataset_id"]], dataset$id)) return(NULL)
    c(list(id = id), validated_request(type, value[fields], dataset, text))
  }), error = function(error) NULL)
}

waiting_inbox_requests <- function(inbox, queue, dataset, text) {
  if (is.null(inbox)) return(list())
  paths <- list.files(inbox, pattern = "^[1-9][0-9]{5}\\.json$", full.names = TRUE)
  Filter(Negate(is.null), lapply(paths, read_inbox_request, queue = queue, dataset = dataset, text = text))
}

inbox_writing <- function(inbox, own = NULL) {
  if (is.null(inbox)) return(FALSE)
  markers <- list.files(inbox, pattern = "^\\.writing-[1-9][0-9]*-", all.files = TRUE)
  if (!is.null(own)) markers <- setdiff(markers, basename(own))
  pids <- suppressWarnings(as.integer(sub("^\\.writing-([0-9]+)-.*$", "\\1", markers)))
  any(vapply(pids, review_active, logical(1L)))
}

inbox_request_path <- function(inbox, id) file.path(inbox, paste0(id, ".json"))

enqueue_inbox <- function(queue, request, text, inbox) {
  inbox <- inbox_directory(inbox, text, create = TRUE)
  staging <- tempfile(paste0(".writing-", Sys.getpid(), "-"), tmpdir = inbox)
  if (!dir.create(staging, mode = "0700", showWarnings = FALSE)) stop(simpleError(text$inbox_unavailable))
  on.exit(unlink(staging, recursive = TRUE, expand = FALSE))
  # The queue writer and the inbox writer each check the other's marker under their own.
  if (inbox_writing(inbox, staging) || dir.exists(file.path(queue, "requests", ".writer"))) {
    stop(simpleError(text$queue_busy))
  }
  dataset <- read_dataset(queue, text)
  if (request$type == "run" && !identical(request$dataset_id, dataset$id)) stop(simpleError(text$dataset_changed))
  waiting <- c(waiting_requests(queue, dataset, text), waiting_inbox_requests(inbox, queue, dataset, text))
  duplicate <- check_request_capacity(request, waiting, text)
  if (!is.null(duplicate)) return(duplicate)
  for (attempt in seq_len(100L)) {
    id <- first_inbox_id - 1L + sample.int(last_inbox_id - first_inbox_id + 1L, 1L)
    path <- inbox_request_path(inbox, id)
    if (request_slot_exists(queue, id) || file.exists(path) || isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) next
    json <- encode_json(c(list(id = id), request))
    if (nchar(enc2utf8(json), type = "bytes") + 1L > mcp_line_limit) argument_error("arguments", text)
    temporary <- file.path(staging, "request.json")
    write_queue_json(temporary, json, text)
    # Publishing by link fails atomically if this filename is already occupied.
    if (suppressWarnings(file.link(temporary, path))) return(id)
    if (!file.exists(path) && !isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) break
  }
  stop(simpleError(text$inbox_unavailable))
}

submit_request <- function(queue, request, text, inbox) {
  tryCatch(enqueue_request(queue, request, text, inbox),
           rstatmcp_queue_unwritable = function(error) {
             if (is.null(inbox)) stop(error)
             enqueue_inbox(queue, request, text, inbox)
           })
}

import_inbox <- function(queue, text, inbox = request_inbox(text)) {
  inbox <- optional_inbox(inbox, text)
  if (is.null(inbox)) return(invisible(NULL))
  if (!length(list.files(inbox))) return(invisible(NULL))
  directory <- file.path(queue, "requests")
  owner <- acquire_writer(directory, text)
  on.exit(if (dir.exists(owner)) retire_writer(directory, basename(owner)))
  if (inbox_writing(inbox)) return(invisible(NULL))
  paths <- list.files(inbox, full.names = TRUE)
  dataset <- read_dataset(queue, text)
  waiting <- length(waiting_requests(queue, dataset, text))
  dropped <- 0L
  for (path in paths[order(file.mtime(paths), paths)]) {
    if (!dir.exists(owner)) stop(simpleError(text$queue_busy))
    suppressWarnings(Sys.setFileTime(dirname(owner), Sys.time()))
    item <- read_inbox_request(path, queue, dataset, text)
    if (is.null(item)) {
      unlink(path, expand = FALSE)
      dropped <- dropped + 1L
    } else if (waiting < waiting_limit) {
      id <- item$id
      item$id <- NULL
      if (publish_request(queue, id, item, owner, text)) {
        unlink(path, expand = FALSE)
        waiting <- waiting + 1L
      } else {
        unlink(path, expand = FALSE)
        dropped <- dropped + 1L
      }
    }
  }
  if (dropped) cat(sprintf(text$inbox_dropped, dropped), "\n", sep = "")
  invisible(NULL)
}
