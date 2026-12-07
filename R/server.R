rpc_error <- function(id, code, message) {
  list(jsonrpc = "2.0", id = id, error = list(code = code, message = message))
}

rpc_id <- function(request) {
  if (!is_json_object(request)) {
    return(NULL)
  }
  id <- request[["id"]]
  if (is_json_string(id) ||
      (is.numeric(id) && length(id) == 1L && is.finite(id) && id == trunc(id))) {
    return(id)
  }
  NULL
}

dispatch_mcp <- function(request, text, server_info) {
  id <- rpc_id(request)
  if (!is_json_object(request) || !identical(request[["jsonrpc"]], "2.0") ||
      !is_json_string(request[["method"]])) {
    return(rpc_error(id, -32600L, "Invalid Request"))
  }
  if (!("id" %in% names(request))) {
    return(NULL)
  }
  if (is.null(id)) {
    return(rpc_error(NULL, -32600L, "Invalid Request"))
  }

  params <- request[["params"]]
  result <- switch(request[["method"]],
    initialize = {
      if ("params" %in% names(request) && !is_json_object(params)) {
        return(rpc_error(id, -32602L, "Invalid params"))
      }
      versions <- c("2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05")
      version <- params[["protocolVersion"]]
      if (!is_json_string(version) || !(version %in% versions)) {
        version <- versions[[1L]]
      }
      list(protocolVersion = version, capabilities = list(tools = empty_object()),
           serverInfo = server_info, instructions = text$instructions)
    },
    ping = empty_object(),
    "tools/list" = list(tools = list(list(
      name = "describe_data",
      description = text$instructions,
      inputSchema = list(type = "object", properties = empty_object(),
                         additionalProperties = FALSE),
      annotations = list(readOnlyHint = TRUE)
    ))),
    "tools/call" = {
      if (!is_json_object(params) || !identical(params[["name"]], "describe_data")) {
        return(rpc_error(id, -32602L, "Unknown tool or invalid params"))
      }
      arguments <- params[["arguments"]]
      if (!is.null(arguments) && (!is_json_object(arguments) || length(arguments) > 0L)) {
        return(rpc_error(id, -32602L, "describe_data does not accept arguments"))
      }
      list(content = list(list(type = "text", text = text$example)))
    },
    return(rpc_error(id, -32601L, "Method not found"))
  )
  list(jsonrpc = "2.0", id = id, result = result)
}

handle_mcp_line <- function(bytes, text, server_info) {
  sink(stderr())
  on.exit(sink())

  request <- tryCatch({
    line <- utf8_text(bytes)
    if (grepl("^[ \t\r]*$", line, useBytes = TRUE)) {
      return(NULL)
    }
    jsonlite::parse_json(line, simplifyVector = FALSE)
  }, error = identity)
  if (inherits(request, "error")) {
    return(rpc_error(NULL, -32700L, "Parse error"))
  }
  tryCatch(dispatch_mcp(request, text, server_info), error = function(error) {
    rpc_error(rpc_id(request), -32603L, "Internal error")
  })
}

serve_stdio <- function() {
  name <- package_name()
  text <- install_text()
  server_info <- list(name = name, version = as.character(getNamespaceVersion(name)))
  input <- file("stdin", open = "rb")
  on.exit(close(input))

  newline <- as.raw(10L)
  buffer <- raw(64L * 1024L)
  used <- 0L
  oversized <- FALSE
  repeat {
    # A larger blocking read can wait for more bytes after the first newline.
    byte <- readBin(input, "raw", n = 1L)
    eof <- length(byte) == 0L
    if (eof || identical(byte, newline)) {
      reply <- if (oversized) {
        rpc_error(NULL, -32700L, "Message exceeds the line size limit")
      } else if (used > 0L) {
        handle_mcp_line(buffer[seq_len(used)], text, server_info)
      }
      if (!is.null(reply)) {
        writeLines(wire_json(reply), stdout(), useBytes = TRUE)
        flush(stdout())
      }
      if (eof) {
        break
      }
      used <- 0L
      oversized <- FALSE
    } else if (used == length(buffer)) {
      oversized <- TRUE
    } else {
      used <- used + 1L
      buffer[used] <- byte
    }
  }
  invisible(NULL)
}
