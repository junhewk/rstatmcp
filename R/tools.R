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
    try_code = object_schema(list(title = list(type = "string", minLength = 1L, description = text$practice_title),
                                  code = code)),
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

request_status <- function(queue, id, text, inbox = request_inbox(text)) {
  item <- read_queue_request(queue, id, text)
  if (is.null(item) && id >= first_inbox_id && id <= last_inbox_id) {
    if (!request_slot_exists(queue, id)) {
      inbox <- optional_inbox(inbox, text)
      if (!is.null(inbox)) {
        path <- inbox_request_path(inbox, id)
        if (file.exists(path) && !is.null(read_inbox_request(path, queue, read_dataset(queue, text), text))) {
          return(sprintf(text$request_waiting, id))
        }
      }
    }
    # The reviewer can publish and remove the inbox file during this lookup.
    item <- read_queue_request(queue, id, text)
  }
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

call_queue_tool <- function(name, arguments, queue, text, inbox = request_inbox(text)) {
  tryCatch({
    if (is.null(arguments)) arguments <- empty_object()
    if (name %in% c("describe_data", "get_practice_data", "try_code", "request_run")) {
      dataset <- read_dataset(queue, text)
      if (is.null(dataset) && name != "describe_data") return(tool_content(text$connected))
    }
    if (!name %in% c("request_run", "request_packages")) {
      required <- switch(name, try_code = c("title", "code"), get_status = "id", character())
      check_fields(arguments, required, text)
    }
    message <- switch(name,
      describe_data = {
        description <- if (is.null(dataset)) text$connected else describe_snapshot(dataset, text)
        paste(description, text$pick_rule, sep = "\n\n")
      },
      get_practice_data = practice_snippet(dataset$columns),
      try_code = {
        title <- check_practice_title(arguments$title, text)
        check_code(arguments$code, text, require_data = FALSE)
        result <- run_practice(arguments$code, dataset$columns, text, title = title)
        if (isTRUE(result$nested_sandbox)) return(tool_content(result$message, error = TRUE))
        labels <- vapply(result$files, display_label, character(1L))
        files <- if (length(labels)) paste(text$practice_files, paste(labels, collapse = ", ")) else NULL
        saved <- if (result$ok) {
          if (is.null(result$saved)) text$practice_save_failed else
            sprintf(text$practice_saved, result$saved$number, result$saved$path)
        }
        omitted <- if (result$figures$omitted) sprintf(text$practice_figures_omitted, result$figures$omitted)
        details <- paste(c(text$practice_only, saved, omitted, result$message, files, result$output), collapse = "\n")
        response <- tool_content(substr(details, 1L, 20000L), error = !result$ok)
        response$content <- c(response$content, result$figures$items)
        return(response)
      },
      request_packages = {
        item <- validated_request("packages", arguments, NULL, text)
        sprintf(text$request_queued, submit_request(queue, item, text, inbox))
      },
      request_run = {
        item <- validated_request("run", arguments, dataset, text)
        sprintf(text$request_queued, submit_request(queue, item, text, inbox))
      },
      get_status = {
        id <- arguments$id
        if (!is_json_number(id) || id != trunc(id) || id < 1L || id > .Machine$integer.max) {
          argument_error("id", text)
        }
        request_status(queue, as.integer(id), text, inbox)
      }
    )
    tool_content(message)
  }, error = function(error) tool_content(conditionMessage(error), error = TRUE))
}
