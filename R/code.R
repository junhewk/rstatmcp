denied_calls <- c(
  "system", "system2", "shell", "shell.exec", "pipe", "url", "download.file",
  "socketConnection", "file.choose", "install.packages", "source", "sys.source", "setwd",
  "unlink", "file.remove", "dyn.load", ".Internal", "quit", "q", "browseURL"
)

denied_packages <- c("curl", "httr", "httr2", "RCurl", "processx", "callr", "reticulate")

argument_error <- function(field, text) {
  stop(simpleError(sprintf(text$invalid_argument, field)))
}

check_fields <- function(value, required, text) {
  keys <- names(value)
  if (!is_json_object(value) || anyDuplicated(keys) || any(!keys %in% required)) {
    argument_error("arguments", text)
  }
  missing <- setdiff(required, keys)
  if (length(missing)) {
    argument_error(paste0("arguments.", missing[[1L]]), text)
  }
}

check_packages <- function(packages, text) {
  if (!is_json_array(packages) || !all(vapply(packages, is_json_string, logical(1L)))) {
    argument_error("packages", text)
  }
  packages <- if (length(packages)) unlist(packages, use.names = FALSE) else character()
  if (any(!grepl("^[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]\\z", packages, perl = TRUE))) {
    argument_error("packages", text)
  }
  forbidden <- packages[tolower(packages) %in% tolower(denied_packages)]
  if (length(forbidden)) {
    stop(simpleError(sprintf(text$forbidden_package, forbidden[[1L]])))
  }
  unique(packages)
}

check_summary <- function(summary, text) {
  if (!is_json_string(summary) || nchar(summary) > 500L ||
      !grepl(text$hangul, summary, perl = TRUE)) {
    argument_error("summary", text)
  }
}

request_arguments <- function(type) {
  if (type == "run") c("code", "summary", "packages") else "packages"
}

validated_request <- function(type, arguments, dataset, text) {
  check_fields(arguments, request_arguments(type), text)
  packages <- check_packages(arguments$packages, text)
  if (type == "packages") {
    if (!length(packages)) argument_error("packages", text)
    return(list(type = "packages", packages = as.list(packages)))
  }
  if (is.null(dataset)) stop(simpleError(text$dataset_changed))
  check_summary(arguments$summary, text)
  packages <- unique(c(packages, check_code(arguments$code, text)))
  list(type = "run", dataset_id = dataset$id, code = arguments$code,
       summary = arguments$summary, packages = as.list(packages))
}

check_code <- function(code, text = install_text(), require_data = TRUE) {
  if (!is_json_string(code) || nchar(code) > 30000L) {
    argument_error("code", text)
  }
  expressions <- parse(text = code, keep.source = FALSE, encoding = "UTF-8")
  if (grepl(practice_marker, code, fixed = TRUE)) {
    stop(simpleError(text$practice_snippet_in_code))
  }
  if (!length(expressions)) {
    argument_error("code", text)
  }

  packages <- character()
  missing_argument <- unname(alist(value = ))
  collect <- function(package) {
    packages <<- unique(c(packages, check_packages(list(package), text)))
  }
  name_of <- function(value) {
    if (is.symbol(value)) as.character(value) else if (is_json_string(value)) value else ""
  }
  argument_index <- function(arguments, name) {
    keys <- names(arguments)
    index <- match(name, keys)
    if (!is.na(index)) return(index)
    positional <- if (is.null(keys)) seq_along(arguments) else which(!nzchar(keys))
    positional[1L]
  }

  walk <- function(node) {
    if (is.symbol(node)) return(identical(node, quote(data)))
    if (is.character(node) && any(grepl(
      "^(?:~[/\\\\]|[A-Za-z]:[/\\\\]|\\\\\\\\|file:|/[^/]+/)", node, perl = TRUE
    ))) {
      stop(simpleError(text$absolute_path))
    }

    if (!(is.call(node) || is.pairlist(node) || is.expression(node))) return(FALSE)
    children <- as.list(node)
    if (is.call(node)) {
      head <- node[[1L]]
      arguments <- children[-1L]
      name <- name_of(head)
      if (is.call(head) && name_of(head[[1L]]) %in% c("::", ":::")) {
        name <- name_of(head[[3L]])
      }
      if (name %in% denied_calls) {
        stop(simpleError(sprintf(text$forbidden_call, name)))
      }
      if (name %in% c("::", ":::")) {
        collect(name_of(node[[2L]]))
        target <- name_of(node[[3L]])
        if (target %in% denied_calls) {
          stop(simpleError(sprintf(text$forbidden_call, target)))
        }
      } else if (name %in% c("library", "require", "requireNamespace")) {
        index <- argument_index(arguments, "package")
        if (!is.na(index) && !identical(unname(arguments[index]), missing_argument)) {
          value <- arguments[[index]]
          if (is_json_string(value) || (is.symbol(value) && name != "requireNamespace" &&
                                       !isTRUE(arguments[["character.only"]]))) {
            collect(name_of(value))
          }
        }
      }
    }

    uses_data <- vapply(seq_along(children), function(index) {
      !identical(unname(children[index]), missing_argument) && walk(children[[index]])
    }, logical(1L))
    if (!is.call(node)) return(any(uses_data))

    # The parser converts rightward assignments to leftward assignments.
    if (name %in% c("<-", "=", "<<-") && length(arguments) == 2L) {
      if (identical(arguments[[1L]], quote(data)) && !uses_data[[3L]]) {
        stop(simpleError(text$data_replaced))
      }
    } else if (name %in% c("assign", "get", "get0")) {
      target <- argument_index(arguments, "x")
      if (!is.na(target) && identical(unname(arguments[target]), list("data"))) {
        if (name != "assign") return(TRUE)
        replacement <- argument_index(arguments[-target], "value")
        values <- uses_data[-c(1L, target + 1L)]
        if (is.na(replacement) || !values[[replacement]]) stop(simpleError(text$data_replaced))
      }
    }
    if (name %in% c("$", "@")) return(length(uses_data) > 1L && uses_data[[2L]])
    if (name %in% c("::", ":::", "quote", "expression", "alist")) return(FALSE)
    any(uses_data[-1L]) || (is.call(head) && uses_data[[1L]])
  }
  uses_data <- walk(expressions)
  if (require_data && !uses_data) {
    stop(simpleError(text$data_required))
  }
  packages
}

# Emit literals separately from code, including names that are not R identifiers.
r_value <- function(value) {
  if (is.list(value)) {
    entries <- vapply(value, r_value, character(1L))
    result <- paste0("list(", paste(entries, collapse = ", "), ")")
    if (!is.null(names(value))) {
      keys <- vapply(names(value), r_value, character(1L))
      names_code <- if (length(keys)) paste0("c(", paste(keys, collapse = ", "), ")") else "character()"
      result <- paste0("structure(", result, ", names = ", names_code, ")")
    }
    return(result)
  }
  if (is_json_string(value)) {
    if (all(utf8ToInt(enc2utf8(value)) %in% 32:126)) {
      return(encodeString(value, quote = '"'))
    }
    return(r_path_literal(value))
  }
  if (is_json_number(value)) {
    return(sub(",", ".", sprintf("%.17g", as.double(value)), fixed = TRUE))
  }
  if (identical(value, TRUE)) "TRUE" else if (identical(value, FALSE)) "FALSE" else "NULL"
}

function_source <- function(name, definition) {
  paste0(name, " <- ", paste(deparse(definition, width.cutoff = 95L), collapse = "\n"))
}
