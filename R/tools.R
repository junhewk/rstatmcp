object_schema <- function(properties = empty_object(), required = names(properties)) {
  schema <- list(type = "object", properties = properties, additionalProperties = FALSE)
  if (length(required)) {
    schema$required <- as.list(required)
  }
  schema
}

array_schema <- function(items, minimum = NULL, maximum = NULL, unique_items = FALSE) {
  schema <- list(type = "array", items = items)
  schema$minItems <- minimum
  schema$maxItems <- maximum
  if (unique_items) {
    schema$uniqueItems <- TRUE
  }
  schema
}

enum_schema <- function(...) {
  list(type = "string", enum = list(...))
}

analysis_spec_schema <- function() {
  name <- list(type = "string", minLength = 1L, maxLength = 60L)
  string <- list(type = "string")
  number <- list(type = "number")
  operand <- list(oneOf = list(name, number))
  derive <- list(oneOf = list(
    object_schema(list(name = name, type = enum_schema("cut"), column = name,
                       breaks = array_schema(number, 1L, 10L, unique_items = TRUE),
                       labels = array_schema(name, 2L, 11L, unique_items = TRUE))),
    object_schema(list(name = name, type = enum_schema("recode"), column = name,
                       groups = list(type = "object", propertyNames = name, minProperties = 1L,
                                     additionalProperties = array_schema(string, 1L, unique_items = TRUE)))),
    object_schema(list(name = name, type = enum_schema("arithmetic"),
                       op = enum_schema("+", "-", "*", "/"), left = operand, right = operand)),
    object_schema(list(name = name, type = enum_schema("log"), column = name))
  ))
  value <- list(oneOf = list(string, number))
  filter <- list(oneOf = list(
    object_schema(list(column = name, op = enum_schema("==", "!="), value = value)),
    object_schema(list(column = name, op = enum_schema("<", "<=", ">", ">="), value = number)),
    object_schema(list(column = name, op = enum_schema("in"), value = array_schema(value, 1L)))
  ))
  analysis <- list(oneOf = list(
    object_schema(list(type = enum_schema("frequency"),
                       columns = array_schema(name, 1L, 2L, unique_items = TRUE))),
    object_schema(list(type = enum_schema("mean_sd"), column = name, group = name),
                  required = c("type", "column")),
    object_schema(list(type = enum_schema("chisq"), row = name, column = name)),
    object_schema(list(type = enum_schema("t_test"), column = name, group = name)),
    object_schema(list(type = enum_schema("linear"), outcome = name,
                       predictors = array_schema(name, 1L, 10L, unique_items = TRUE))),
    object_schema(list(type = enum_schema("logistic"), outcome = name,
                       predictors = array_schema(name, 1L, 10L, unique_items = TRUE), event = string))
  ))
  object_schema(list(derive = array_schema(derive, maximum = 20L),
                     filter = array_schema(filter, maximum = 10L),
                     analysis = analysis), required = "analysis")
}

tool_definitions <- function(text) {
  spec <- list(oneOf = list(analysis_spec_schema(), list(type = "string")))
  schemas <- list(
    describe_data = object_schema(),
    preview_fake = object_schema(),
    try_analysis = object_schema(list(spec = spec)),
    request_analysis = object_schema(list(spec = spec, reason = list(type = "string", maxLength = 500L))),
    get_result = object_schema(list(id = list(type = "integer", minimum = 1L,
                                           maximum = .Machine$integer.max)))
  )
  lapply(names(schemas), function(name) {
    annotations <- list(readOnlyHint = name != "request_analysis", openWorldHint = FALSE)
    if (name == "request_analysis") {
      annotations$destructiveHint <- FALSE
    }
    list(name = name, description = text$tool_descriptions[[name]], inputSchema = schemas[[name]],
         annotations = annotations)
  })
}

tool_content <- function(message, error = FALSE) {
  result <- list(content = list(list(type = "text", text = message)))
  if (error) {
    result$isError <- TRUE
  }
  result
}

call_queue_tool <- function(name, arguments, queue, text) {
  tryCatch({
    dataset <- read_dataset(queue, text)
    if (is.null(dataset)) {
      return(tool_content(text$connected))
    }
    if (is.null(arguments)) {
      arguments <- empty_object()
    }
    required <- switch(name, try_analysis = "spec", request_analysis = c("spec", "reason"),
                       get_result = "id", character())
    check_fields(arguments, "arguments", text, required = required)
    message <- switch(name,
      describe_data = describe_snapshot(dataset, text),
      preview_fake = paste(text$practice_only, encode_json(dataset$practice[1:5], pretty = TRUE),
                           sep = "\n"),
      try_analysis = {
        practice <- practice_data(dataset$practice, dataset$columns)
        result <- run_analysis(practice, arguments$spec, dataset$columns, text)$result
        paste(text$practice_only, encode_json(result, pretty = TRUE), sep = "\n")
      },
      request_analysis = {
        if (!is_json_string(arguments$reason) || nchar(arguments$reason) > 500L) {
          spec_error("arguments.reason", text)
        }
        spec <- validate_spec(arguments$spec, dataset$columns, text)$spec
        id <- enqueue_request(queue, dataset$id, spec, arguments$reason, text)
        sprintf(text$request_queued, id)
      },
      get_result = {
        id <- arguments$id
        if (!is_json_number(id) || id != trunc(id) || id < 1L || id > .Machine$integer.max) {
          spec_error("arguments.id", text)
        }
        id <- as.integer(id)
        request <- read_queue_request(queue, id, text)
        if (is.null(request)) {
          stop(text$request_unknown, call. = FALSE)
        }
        if (identical(request$dataset_id, dataset$id)) {
          sprintf(text$request_waiting, id)
        } else {
          sprintf(text$request_obsolete, id)
        }
      }
    )
    tool_content(message)
  }, error = function(error) tool_content(conditionMessage(error), error = TRUE))
}
