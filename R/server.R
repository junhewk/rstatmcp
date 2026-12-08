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

mcp_line_limit <- 256L * 1024L

dispatch_mcp <- function(request, text, server_info, queue = queue_directory(), inbox = request_inbox(text)) {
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
      practice <- if (desktop_platform(text) == "darwin") text$practice_mac else text$practice_external
      list(protocolVersion = version, capabilities = list(tools = empty_object()),
           serverInfo = server_info, instructions = paste(text$instructions, practice))
    },
    ping = empty_object(),
    "tools/list" = list(tools = tool_definitions(text)),
    "tools/call" = {
      if (!is_json_object(params) || !is_json_string(params[["name"]]) ||
          !(params[["name"]] %in% tool_names(text))) {
        return(rpc_error(id, -32602L, "Unknown tool or invalid params"))
      }
      call_queue_tool(params[["name"]], params[["arguments"]], queue, text, inbox)
    },
    return(rpc_error(id, -32601L, "Method not found"))
  )
  list(jsonrpc = "2.0", id = id, result = result)
}

handle_mcp_line <- function(bytes, text, server_info, queue = queue_directory(), inbox = request_inbox(text)) {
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
  tryCatch(dispatch_mcp(request, text, server_info, queue, inbox), error = function(error) {
    rpc_error(rpc_id(request), -32603L, "Internal error")
  })
}

serve_stdio <- function(queue = queue_directory(), inbox = request_inbox(text)) {
  name <- package_name()
  text <- install_text()
  server_info <- list(name = name, version = as.character(getNamespaceVersion(name)))
  input <- file("stdin", open = "rb")
  on.exit(close(input))

  newline <- as.raw(10L)
  buffer <- raw(mcp_line_limit)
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
        handle_mcp_line(buffer[seq_len(used)], text, server_info, queue, inbox)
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
