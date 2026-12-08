object_schema <- function(properties = empty_object()) {
  schema <- list(type = "object", properties = properties, additionalProperties = FALSE)
  if (length(properties)) schema$required <- as.list(names(properties))
  schema
}

tool_names <- function(text, platform = desktop_platform(text)) {
  names <- names(text$tool_descriptions)
  if (platform == "darwin") names else setdiff(names, "try_code")
}

tool_definitions <- function(text, platform = desktop_platform(text)) {
  code <- list(type = "string", minLength = 1L, maxLength = 30000L)
  packages <- list(type = "array", items = list(type = "string", pattern = "^[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]$"))
  schemas <- list(
    describe_data = object_schema(),
    get_practice_data = object_schema(),
    try_code = object_schema(list(code = code)),
    request_packages = object_schema(list(packages = c(packages, list(minItems = 1L)))),
    request_run = object_schema(list(code = code, summary = list(type = "string", maxLength = 500L),
                                     packages = packages)),
    get_status = object_schema(list(id = list(type = "integer", minimum = 1L,
                                              maximum = .Machine$integer.max)))
  )
  lapply(tool_names(text, platform), function(name) {
    description <- text$tool_descriptions[[name]]
    if (name %in% c("try_code", "request_run")) description <- paste(description, text$code_rules)
    read_only <- name %in% c("describe_data", "get_practice_data", "get_status")
    list(name = name, description = description, inputSchema = schemas[[name]],
         annotations = list(readOnlyHint = read_only, openWorldHint = FALSE, destructiveHint = FALSE))
  })
}

tool_content <- function(message, error = FALSE) {
  result <- list(content = list(list(type = "text", text = message)))
  if (error) result$isError <- TRUE
  result
}

run_failure_heading <- function(practice, text) {
  if (isTRUE(practice)) text$practice_failed else if (identical(practice, FALSE)) text$real_failed
}

request_status <- function(queue, id, text) {
  item <- read_queue_request(queue, id, text)
  if (is.null(item)) {
    stop(simpleError(text$request_unknown))
  }
  result <- read_queue_result(queue, id, text)
  if (is.null(result)) {
    if (item$type == "obsolete" ||
        (item$type == "run" && !identical(item$dataset_id, read_dataset(queue, text)$id))) {
      return(sprintf(text$request_failed, id))
    }
    return(sprintf(text$request_waiting, id))
  }
  switch(result$state,
    declined = sprintf(text$request_declined, id),
    done = sprintf(if (item$type == "packages") text$packages_done else text$request_done, id),
    failed = {
      expression <- result[["expression"]]
      message <- if (is_json_number(expression) && expression >= 1L && expression <= .Machine$integer.max) {
        sprintf(text$expression_failed, as.integer(expression))
      } else {
        sprintf(text$request_failed, id)
      }
      shared <- result[["shared_error"]]
      detail <- if (is_json_string(shared)) shared else text$error_not_shared
      paste(c(run_failure_heading(result$practice, text), message, detail), collapse = "\n")
    }
  )
}

call_queue_tool <- function(name, arguments, queue, text) {
  tryCatch({
    if (is.null(arguments)) arguments <- empty_object()
    if (name %in% c("describe_data", "get_practice_data", "try_code", "request_run")) {
      dataset <- read_dataset(queue, text)
      if (is.null(dataset)) return(tool_content(text$connected))
    }
    required <- switch(name, try_code = "code", request_packages = "packages",
                       request_run = c("code", "summary", "packages"), get_status = "id", character())
    check_fields(arguments, required, text)
    message <- switch(name,
      describe_data = describe_snapshot(dataset, text),
      get_practice_data = practice_snippet(dataset$columns),
      try_code = {
        check_code(arguments$code, text, require_data = FALSE)
        result <- run_practice(arguments$code, dataset$columns, text)
        labels <- vapply(result$files, display_label, character(1L))
        files <- if (length(labels)) paste(text$practice_files, paste(labels, collapse = ", ")) else NULL
        details <- paste(c(text$practice_only, result$message, files, result$output), collapse = "\n")
        return(tool_content(substr(details, 1L, 20000L), error = !result$ok))
      },
      request_packages = {
        packages <- check_packages(arguments$packages, text)
        if (!length(packages)) argument_error("packages", text)
        item <- list(type = "packages", packages = as.list(packages))
        sprintf(text$request_queued, enqueue_request(queue, item, text))
      },
      request_run = {
        check_summary(arguments$summary, text)
        packages <- unique(c(check_packages(arguments$packages, text), check_code(arguments$code, text)))
        item <- list(type = "run", dataset_id = dataset$id, code = arguments$code,
                     summary = arguments$summary, packages = as.list(packages))
        sprintf(text$request_queued, enqueue_request(queue, item, text))
      },
      get_status = {
        id <- arguments$id
        if (!is_json_number(id) || id != trunc(id) || id < 1L || id > .Machine$integer.max) {
          argument_error("id", text)
        }
        request_status(queue, as.integer(id), text)
      }
    )
    tool_content(message)
  }, error = function(error) tool_content(conditionMessage(error), error = TRUE))
}
