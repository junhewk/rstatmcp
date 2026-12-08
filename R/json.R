package_name <- function() {
  unname(getNamespaceName(environment(package_name)))
}

empty_object <- function() {
  structure(list(), names = character())
}

is_json_object <- function(value) {
  is.list(value) && !is.null(names(value))
}

is_json_string <- function(value) {
  is.character(value) && length(value) == 1L && !is.na(value)
}

is_json_array <- function(value) {
  is.list(value) && is.null(names(value))
}

is_json_number <- function(value) {
  is.numeric(value) && !is.complex(value) && length(value) == 1L && is.finite(value)
}

encode_json <- function(value, pretty = FALSE) {
  as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null",
                               na = "null", digits = NA, pretty = pretty))
}

utf8_text <- function(bytes) {
  if (as.raw(0L) %in% bytes) {
    stop("NUL byte in JSON input", call. = FALSE)
  }
  value <- rawToChar(bytes)
  Encoding(value) <- "UTF-8"
  if (!validUTF8(value)) {
    stop("Invalid UTF-8 in JSON input", call. = FALSE)
  }
  value
}

read_file_bytes <- function(path) {
  input <- file(path, open = "rb")
  on.exit(close(input))
  # Size and contents must come from the same open file during atomic replacement.
  seek(input, where = 0L, origin = "end")
  size <- seek(input, where = 0L, origin = "start")
  readBin(input, "raw", n = size)
}

read_json_text <- function(path) {
  utf8_text(read_file_bytes(path))
}

read_json_file <- function(path) {
  jsonlite::parse_json(read_json_text(path), simplifyVector = FALSE)
}

session_language <- function(option = getOption("rstatmcp.language"),
                             languages = Sys.getenv(c("LANGUAGE", "LC_ALL", "LC_MESSAGES", "LANG")),
                             ctype = if (.Platform$OS.type == "windows") Sys.getlocale("LC_CTYPE") else "") {
  if (is_json_string(option) && option %in% c("en", "ko")) return(unname(option))
  candidates <- trimws(unlist(strsplit(c(languages, ctype), ":", fixed = TRUE), use.names = FALSE))
  candidates <- candidates[nzchar(candidates)]
  if (length(candidates) && grepl("^(ko|korean)([_.@-]|$)", candidates[[1L]], ignore.case = TRUE)) {
    "ko"
  } else "en"
}

package_text <- function(name) {
  read_json_file(system.file(paste0(name, ".json"), package = package_name(), mustWork = TRUE))
}

user_text <- function(language = session_language()) {
  structure(package_text(language), language = language)
}

ai_text <- function() package_text("ai")
