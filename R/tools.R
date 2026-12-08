object_schema <- function(properties = empty_object()) {
  schema <- list(type = "object", properties = properties, additionalProperties = FALSE)
  if (length(properties)) schema$required <- as.list(names(properties))
  schema
}

tool_names <- function(text) names(text$tool_descriptions)

tool_definitions <- function(text) {
  code <- list(type = "string", minLength = 1L, maxLength = 30000L)
  packages <- list(type = "array", items = list(type = "string", pattern = "^[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]$"))
  schemas <- list(
    describe_data = object_schema(),
    try_code = object_schema(list(title = list(type = "string", minLength = 1L, description = text$practice_title),
                                  code = code)),
    request_packages = object_schema(list(packages = c(packages, list(minItems = 1L)))),
    request_run = object_schema(list(code = code, summary = list(type = "string", maxLength = 500L),
                                     packages = packages)),
    get_status = object_schema(list(id = list(type = "integer", minimum = 1L,
                                              maximum = .Machine$integer.max)))
  )
  lapply(tool_names(text), function(name) {
    description <- text$tool_descriptions[[name]]
    if (name %in% c("try_code", "request_run")) description <- paste(description, text$code_rules)
    read_only <- name %in% c("describe_data", "get_status")
    list(name = name, description = description, inputSchema = schemas[[name]],
         annotations = list(readOnlyHint = read_only, openWorldHint = FALSE, destructiveHint = FALSE))
  })
}

tool_content <- function(message, error = FALSE) {
  result <- list(content = list(list(type = "text", text = message)))
  if (error) result$isError <- TRUE
  result
}

request_status <- function(queue, id, text) {
  item <- read_queue_request(queue, id, text)
  if (is.null(item)) stop(simpleError(text$request_unknown))
  result <- read_queue_result(queue, id, text)
  if (is.null(result)) {
    if (item$type == "run" && !identical(item$dataset_id, read_dataset(queue, text)$id)) {
      return(sprintf(text$request_failed, id))
    }
    return(sprintf(text$request_waiting, id))
  }
  switch(result$state,
    declined = sprintf(text$request_declined, id),
    done = sprintf(if (item$type == "packages") text$packages_done else text$request_done, id),
    failed = sprintf(text$request_failed, id)
  )
}

request_run <- function(arguments, dataset, queue, home, text, user, deadline) {
  item <- validated_request("run", arguments, dataset, text)
  missing <- missing_packages(unlist(item$packages, use.names = FALSE))
  if (length(missing)) {
    return(tool_content(sprintf(text$request_missing_packages, paste(missing, collapse = ", ")), error = TRUE))
  }
  timeout <- floor(min(45, deadline - as.numeric(Sys.time()) - 1))
  if (timeout < 1L) return(tool_content(text$session_busy, error = TRUE))
  result <- run_practice(item$code, dataset$columns, text, home = home, timeout = as.integer(timeout),
                         language = attr(user, "language"))
  if (!isTRUE(result$ok)) {
    message <- paste(c(text$practice_failed, result$output, substr(result$message, 1L, 20000L)), collapse = "\n")
    output <- sub(sprintf(text$practice_run_header, "200"), sprintf(user$practice_run_header, "200"),
                  result$output, fixed = TRUE)
    if (endsWith(output, text$output_truncated)) {
      output <- paste0(substr(output, 1L, nchar(output) - nchar(text$output_truncated)), user$output_truncated)
    }
    problem <- if (is.null(result$message_key)) result$message else user[[result$message_key]]
    cat(paste(c(user$practice_failed, output, problem), collapse = "\n"), "\n", sep = "")
    return(tool_content(message, error = TRUE))
  }
  id <- enqueue_request(queue, item, text)
  cat(sprintf(user$review_request, id, clean_console(item$summary)), "\n",
      user$review_requests, "\n", sep = "")
  tool_content(sprintf(text$request_queued, id))
}

call_session_tool <- function(name, arguments, queue, home, text = ai_text(), deadline = Inf, user = user_text()) {
  tryCatch({
    if (is.null(arguments)) arguments <- empty_object()
    if (name %in% c("try_code", "request_run") && is_json_object(arguments) &&
        is_json_string(arguments[["code"]])) {
      arguments[["code"]] <- gsub("\r\n", "\n", arguments[["code"]], fixed = TRUE)
    }
    if (name %in% c("describe_data", "try_code", "request_run")) {
      dataset <- read_dataset(queue, text)
      if (is.null(dataset) && name != "describe_data") return(tool_content(text$connected))
    }
    if (!name %in% c("request_run", "request_packages")) {
      required <- switch(name, try_code = c("title", "code"), get_status = "id", character())
      check_fields(arguments, required, text)
    }
    switch(name,
      describe_data = {
        description <- if (is.null(dataset)) text$connected else describe_snapshot(dataset, text)
        tool_content(paste(description, text$practice_rule, text$pick_rule, text$language_rule, sep = "\n\n"))
      },
      try_code = {
        title <- check_practice_title(arguments$title, text)
        code <- arguments$code
        if (!is_json_string(code) || !nzchar(code) || nchar(code) > 30000L) argument_error("code", text)
        result <- run_live_practice(code, title, dataset, home, text, user, deadline)
        omitted <- if (result$figures$omitted) sprintf(text$practice_figures_omitted, result$figures$omitted)
        response <- tool_content(paste(c(result$output, omitted), collapse = "\n"), error = !result$ok)
        response$content <- c(response$content, result$figures$items)
        response[["_meta"]] <- list(practiceNumber = result$number)
        response
      },
      request_packages = {
        item <- validated_request("packages", arguments, NULL, text)
        tool_content(sprintf(text$request_queued, enqueue_request(queue, item, text)))
      },
      request_run = request_run(arguments, dataset, queue, home, text, user, deadline),
      get_status = {
        id <- arguments$id
        if (!is_json_number(id) || id != trunc(id) || id < 1L || id > .Machine$integer.max) {
          argument_error("id", text)
        }
        tool_content(request_status(queue, as.integer(id), text))
      }
    )
  }, error = function(error) tool_content(conditionMessage(error), error = TRUE),
  interrupt = function(error) tool_content(text$practice_interrupted, error = TRUE))
}
