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

dispatch_mcp <- function(request, text, server_info, inbox) {
  id <- rpc_id(request)
  if (!is_json_object(request) || !identical(request[["jsonrpc"]], "2.0") ||
      !is_json_string(request[["method"]])) {
    return(rpc_error(id, -32600L, text$rpc_invalid_request))
  }
  if (!("id" %in% names(request))) {
    return(NULL)
  }
  if (is.null(id)) {
    return(rpc_error(NULL, -32600L, text$rpc_invalid_request))
  }

  params <- request[["params"]]
  result <- switch(request[["method"]],
    initialize = {
      if ("params" %in% names(request) && !is_json_object(params)) {
        return(rpc_error(id, -32602L, text$rpc_invalid_params))
      }
      versions <- c("2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05")
      version <- params[["protocolVersion"]]
      if (!is_json_string(version) || !(version %in% versions)) {
        version <- versions[[1L]]
      }
      list(protocolVersion = version, capabilities = list(tools = empty_object()),
           serverInfo = server_info,
           instructions = paste(text$instructions, text$language_rule, text$practice_rule, text$pick_rule))
    },
    ping = empty_object(),
    "tools/list" = list(tools = tool_definitions(text)),
    "tools/call" = {
      if (!is_json_object(params) || !is_json_string(params[["name"]]) ||
          !(params[["name"]] %in% tool_names(text))) {
        return(rpc_error(id, -32602L, text$rpc_unknown_tool))
      }
      relay_call(params[["name"]], params[["arguments"]], inbox, text)
    },
    return(rpc_error(id, -32601L, text$rpc_method_not_found))
  )
  list(jsonrpc = "2.0", id = id, result = result)
}

handle_mcp_line <- function(bytes, text, server_info, inbox = NULL) {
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
    return(rpc_error(NULL, -32700L, text$rpc_parse_error))
  }
  tryCatch(dispatch_mcp(request, text, server_info, inbox), error = function(error) {
    rpc_error(rpc_id(request), -32603L, text$rpc_internal_error)
  })
}

serve_stdio <- function(inbox) {
  name <- package_name()
  text <- ai_text()
  if (missing(inbox)) inbox <- session_inbox(text)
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
        rpc_error(NULL, -32700L, text$rpc_line_limit)
      } else if (used > 0L) {
        handle_mcp_line(buffer[seq_len(used)], text, server_info, inbox)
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
