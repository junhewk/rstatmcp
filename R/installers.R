normalize_directory <- function(path) {
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

desktop_path <- function(path, platform) {
  if (platform == "win32") chartr("/", "\\", path) else path
}

os_home <- function(config) {
  variable <- if (config$platform == "win32") "USERPROFILE" else "HOME"
  home <- Sys.getenv(variable)
  if (!nzchar(home) || !dir.exists(home)) {
    stop(config$text$missing_home, call. = FALSE)
  }
  normalize_directory(home)
}

r_path_literal <- function(path) {
  points <- utf8ToInt(enc2utf8(path))
  # Escape quotes and backslashes too. R uses one \U escape for a non-BMP point.
  escaped <- sprintf("\\u%04x", points)
  supplementary <- points > 65535L
  escaped[supplementary] <- sprintf("\\U%08x", points[supplementary])
  paste0('"', paste0(escaped, collapse = ""), '"')
}

launcher_source <- function(name, package_library, jsonlite_library, locale, text = ai_text()) {
  template <- system.file("launcher.R.in", package = name, mustWork = TRUE)
  paste0(paste(c(
    sprintf('package_name <- "%s"', name),
    paste("package_library <-", r_path_literal(package_library)),
    paste("jsonlite_library <-", r_path_literal(jsonlite_library)),
    sprintf('utf8_locale <- "%s"', locale),
    paste("launcher_error <-", encodeString(sprintf(text$launcher_failed, name), quote = '"')),
    "",
    readLines(template)
  ), collapse = "\n"), "\n")
}

desktop_platform <- function(text) {
  switch(Sys.info()[["sysname"]], Windows = "win32", Darwin = "darwin", Linux = "linux",
         stop(text$unsupported_platform, call. = FALSE))
}

installer_config <- function(text) {
  platform <- desktop_platform(text)
  locale <- switch(platform, win32 = "", darwin = "en_US.UTF-8", linux = "C.UTF-8")
  env <- if (nzchar(locale)) list(LANG = locale, LC_ALL = locale) else empty_object()
  executable <- if (platform == "win32") "Rscript.exe" else "Rscript"
  command <- file.path(R.home("bin"), executable)
  if (!file.exists(command)) {
    stop(text$missing_rscript, call. = FALSE)
  }

  name <- package_name()
  ai <- ai_text()
  package_library <- dirname(getNamespaceInfo(asNamespace(name), "path"))
  jsonlite_library <- dirname(getNamespaceInfo(asNamespace("jsonlite"), "path"))
  launcher <- launcher_source(name, normalize_directory(package_library),
                              normalize_directory(jsonlite_library), locale, ai)
  list(name = name, author = list(name = "junhewk"), platform = platform,
       text = text, ai = ai, launcher = launcher,
       command = normalizePath(command, winslash = "/", mustWork = TRUE), env = env)
}

ensure_directory <- function(path, text) {
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE, mode = "0700")
    if (!dir.exists(path)) {
      stop(text$create_directory, " ", path, call. = FALSE)
    }
  }
  invisible(path)
}

write_atomic <- function(path, bytes, text, mode = NULL) {
  temporary <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(temporary, expand = FALSE))
  output <- file(temporary, open = "wb")
  tryCatch({
    if (!is.null(mode) && !isTRUE(Sys.chmod(temporary, "0600", use_umask = FALSE))) {
      stop(text$replace_file, " ", path, call. = FALSE)
    }
    writeBin(bytes, output)
  }, finally = close(output))
  if (!is.null(mode) && !isTRUE(Sys.chmod(temporary, mode, use_umask = FALSE))) {
    stop(text$replace_file, " ", path, call. = FALSE)
  }
  attempts <- if (.Platform$OS.type == "windows") 6L else 1L
  for (attempt in seq_len(attempts)) {
    if (suppressWarnings(file.rename(temporary, path))) {
      return(invisible(path))
    }
    if (attempt < attempts) {
      Sys.sleep(0.05)
    }
  }
  stop(text$replace_file, " ", path, call. = FALSE)
}

write_json_file <- function(path, value, text) {
  json <- paste0(encode_json(value, pretty = TRUE), "\n")
  write_atomic(path, charToRaw(enc2utf8(json)), text)
}

installer_version <- function(directory, text) {
  # The apps compare installer versions. Allow for same-second runs and clock changes.
  state <- file.path(directory, ".installer-version")
  previous <- 0
  if (file.exists(state)) {
    previous <- suppressWarnings(as.numeric(readLines(state, n = 1L, warn = FALSE)))
  }
  seconds <- floor(as.numeric(Sys.time()))
  if (length(previous) == 1L && is.finite(previous) && previous >= seconds) {
    seconds <- floor(previous) + 1
  }
  write_atomic(state, charToRaw(sprintf("%.0f\n", seconds)), text)
  sprintf("1.%.0f.%.0f", seconds %/% 86400, seconds %% 86400)
}

prepare_claude <- function(config, data_dir) {
  text <- config$text
  directory <- file.path(data_dir, "claude")
  ensure_directory(directory, text)
  entry <- "server/launcher.R"
  manifest <- list(
    manifest_version = "0.3",
    name = config$name,
    display_name = config$name,
    version = installer_version(directory, text),
    description = config$ai$description,
    author = config$author,
    license = "MIT",
    server = list(type = "binary", entry_point = entry, mcp_config = list(
      command = config$command, args = c("--vanilla", paste0("${__dirname}/", entry)),
      env = config$env
    )),
    compatibility = list(platforms = list(config$platform))
  )
  entries <- list(manifest.json = charToRaw(enc2utf8(paste0(encode_json(manifest, TRUE), "\n"))))
  entries[[entry]] <- charToRaw(config$launcher)
  path <- file.path(directory, paste0(config$name, ".mcpb"))
  write_atomic(path, stored_zip(entries), text)
  desktop_path(normalizePath(path, winslash = "/", mustWork = TRUE), config$platform)
}

resolve_directory <- function(path) {
  # Resolve any existing ancestors before creating folders under a candidate path.
  if (dir.exists(path)) {
    return(normalize_directory(path))
  }
  parent <- dirname(path)
  if (identical(parent, path)) {
    return(path)
  }
  file.path(resolve_directory(parent), basename(path))
}

home_relative <- function(path, home, platform) {
  prefix <- paste0(sub("/+$", "", home), "/")
  inside <- if (platform == "win32") {
    startsWith(tolower(path), tolower(prefix))
  } else {
    startsWith(path, prefix)
  }
  if (!inside) {
    return(NULL)
  }
  relative <- substring(path, nchar(prefix) + 1L)
  segments <- strsplit(relative, "/", fixed = TRUE)[[1L]]
  if (!length(segments) || any(segments %in% c("", ".", ".."))) {
    return(NULL)
  }
  paste0("./", relative)
}

read_catalog <- function(path, text) {
  contents <- tryCatch({
    json <- if (file.exists(path)) read_json_text(path) else '{"name":"personal","plugins":[]}\n'
    list(json = json, parsed = jsonlite::parse_json(json, simplifyVector = FALSE))
  }, error = function(error) NULL, warning = function(warning) NULL)
  catalog <- contents$parsed
  if (!is_json_object(catalog) || !is_json_string(catalog[["name"]]) ||
      !is.list(catalog[["plugins"]]) || !is.null(names(catalog[["plugins"]]))) {
    stop(text$invalid_catalog, " ", path, call. = FALSE)
  }
  contents
}

append_catalog_plugin <- function(catalog, entry) {
  # Locate the top-level plugins array without re-encoding any existing values.
  positions <- gregexpr('"[^"\\\\]*+(?:\\\\.[^"\\\\]*+)*+"|[{}\\[\\]:]',
                       catalog$json, perl = TRUE)
  tokens <- regmatches(catalog$json, positions)[[1L]]
  depth <- cumsum((tokens %in% c("{", "[")) - (tokens %in% c("}", "]")))
  keys <- which(depth == 1L & tokens == ":") - 1L
  key_names <- vapply(tokens[keys], jsonlite::parse_json, character(1L), simplifyVector = FALSE)
  opening <- keys[[match("plugins", key_names)]] + 2L
  closing <- which(seq_along(tokens) > opening & depth == 1L & tokens == "]")[[1L]]
  prefix <- substr(catalog$json, 1L, positions[[1L]][[closing]] - 1L)
  prefix <- trimws(prefix, which = "right")
  separator <- if (length(catalog$parsed$plugins)) ", " else ""
  paste0(prefix, separator, encode_json(entry), substring(catalog$json, nchar(prefix) + 1L))
}

catalog_has_plugin <- function(catalog, name, relative, path, text) {
  matches <- Filter(function(entry) {
    is_json_object(entry) && identical(entry[["name"]], name)
  }, catalog$parsed$plugins)
  for (entry in matches) {
    source <- entry[["source"]]
    existing_path <- if (is_json_object(source)) source[["path"]] else source
    if (!identical(existing_path, relative)) {
      stop(text$catalog_collision, " ", path, call. = FALSE)
    }
  }
  length(matches) > 0L
}

chatgpt_runner <- function(config, run_dir) {
  text <- config$ai
  rscript <- enc2utf8(config$command)
  if (config$platform == "win32") {
    filename <- "run.cmd"
    command <- "cmd.exe"
    args <- list("/d", "/c", desktop_path(file.path(run_dir, filename), config$platform))
    # Replace ASCII bytes without translating the UTF-8 path to the current locale.
    rscript <- gsub("/", "\\", rscript, fixed = TRUE, useBytes = TRUE)
    rscript <- gsub("%", "%%", rscript, fixed = TRUE, useBytes = TRUE)
    Encoding(rscript) <- "UTF-8"
    usage <- command_usage('"path\\to\\run.cmd"', text)
    # ChatGPT sets LC_ALL=C.UTF-8, which R for Windows rejects. Its own default is UTF-8.
    cleared <- c("LC_ALL", "LC_COLLATE", "LC_CTYPE", "LC_MONETARY", "LC_NUMERIC", "LC_TIME", "LANG")
    inbox <- request_inbox(config$text, config$platform)
    if (!is.null(inbox)) {
      inbox <- paste0('set "RSTATMCP_INBOX=', gsub("%", "%%", enc2utf8(inbox), fixed = TRUE), '"')
    }
    script <- paste(c("@echo off", paste("rem", text$stdio_usage),
                      paste("rem", usage), "setlocal DisableDelayedExpansion", 'set "ERRORLEVEL="',
                      "chcp 65001 <nul >nul", paste0('set "', cleared, '="'), inbox,
                      paste0('"', rscript, '" --vanilla "%~dp0launcher.R" %*'),
                      "exit /b %errorlevel%", ""), collapse = "\r\n")
  } else {
    filename <- "run.sh"
    command <- "/bin/sh"
    args <- list(file.path(run_dir, filename))
    usage <- command_usage('sh "path/to/run.sh"', text)
    script <- paste(c(paste("#", text$stdio_usage), paste("#", usage),
                      'case "$0" in', '  */*) launcher=${0%/*}/launcher.R ;;',
                      "  *) launcher=./launcher.R ;;", "esac",
                      paste0("exec ", shQuote(rscript, type = "sh"), ' --vanilla "$launcher" "$@"'), ""),
                    collapse = "\n")
  }
  list(filename = filename, command = command, args = args,
       bytes = charToRaw(enc2utf8(script)), usage = usage)
}

chatgpt_paths <- function(data_dir, home, name, platform, text) {
  data_dir <- resolve_directory(data_dir)
  chatgpt_dir <- file.path(data_dir, "chatgpt")
  folder <- resolve_directory(file.path(chatgpt_dir, name))
  run_dir <- file.path(chatgpt_dir, "run")
  relative <- home_relative(folder, home, platform)
  if (is.null(home_relative(data_dir, home, platform)) || is.null(relative)) {
    folder <- resolve_directory(file.path(home, paste0(".", name)))
    run_dir <- file.path(home, paste0(".", name, "-run"))
    relative <- home_relative(folder, home, platform)
  }
  run_dir <- resolve_directory(run_dir)
  if (is.null(relative) || is.null(home_relative(run_dir, home, platform)) ||
      identical(run_dir, folder) || !is.null(home_relative(run_dir, folder, platform))) {
    stop(text$outside_home, call. = FALSE)
  }
  list(plugin = folder, run = run_dir, relative = relative)
}

write_chatgpt_runner <- function(config, run_dir) {
  runner <- chatgpt_runner(config, run_dir)
  files <- list("launcher.R" = charToRaw(config$launcher))
  files[[runner$filename]] <- runner$bytes
  for (name in names(files)) {
    path <- file.path(run_dir, name)
    if (!file.exists(path) || !identical(read_file_bytes(path), files[[name]])) {
      write_atomic(path, files[[name]], config$text)
    }
  }
  runner
}

refresh_chatgpt_runner <- function(data_dir, home, text) {
  paths <- chatgpt_paths(data_dir, home, package_name(), desktop_platform(text), text)
  if (dir.exists(paths$run)) write_chatgpt_runner(installer_config(text), paths$run)
  invisible(NULL)
}

prepare_chatgpt <- function(config, data_dir, home) {
  text <- config$text
  ai <- config$ai
  name <- config$name
  platform <- config$platform
  catalog_path <- file.path(home, ".agents", "plugins", "marketplace.json")
  catalog <- read_catalog(catalog_path, text)
  paths <- chatgpt_paths(data_dir, home, name, platform, text)
  folder <- paths$plugin
  run_dir <- paths$run
  relative <- paths$relative
  catalog_has_plugin(catalog, name, relative, catalog_path, text)

  # The cached plugin points to the runner here across R upgrades.
  ensure_directory(run_dir, text)
  run_dir <- normalize_directory(run_dir)
  runner <- write_chatgpt_runner(config, run_dir)

  metadata <- file.path(folder, ".codex-plugin")
  skill_dir <- file.path(folder, "skills", name)
  ensure_directory(metadata, text)
  ensure_directory(skill_dir, text)
  version <- installer_version(run_dir, text)
  server <- list(type = "stdio", command = runner$command, args = runner$args,
                 env = config$env, startup_timeout_sec = 10L)
  plugin <- list(name = name, version = version, description = ai$description,
                 author = config$author, license = "MIT",
                 mcpServers = "./.mcp.json", skills = "./skills/",
                 interface = list(displayName = name, shortDescription = ai$description,
                                  developerName = config$author$name, category = "Productivity",
                                  defaultPrompt = list(ai$default_prompt)))
  skill <- paste(c("---", paste("name:", name),
                   paste("description:", ai$skill_description),
                   "---", "", ai$skill_instructions, ai$language_rule, "", ai$command_hint,
                   "", "```", runner$usage, "```", ""), collapse = "\n")
  write_json_file(file.path(folder, ".mcp.json"),
                  list(mcpServers = structure(list(server), names = name)), text)
  write_atomic(file.path(skill_dir, "SKILL.md"), charToRaw(enc2utf8(skill)), text)
  write_json_file(file.path(metadata, "plugin.json"), plugin, text)

  # Another installer may have added an entry while the plugin files were written.
  catalog <- read_catalog(catalog_path, text)
  if (!catalog_has_plugin(catalog, name, relative, catalog_path, text)) {
    entry <- list(name = name, source = list(source = "local", path = relative),
                  policy = list(installation = "AVAILABLE", authentication = "ON_INSTALL"),
                  category = plugin$interface$category)
    expected <- catalog$parsed
    expected$plugins <- c(expected$plugins, list(entry))
    json <- tryCatch({
      candidate <- append_catalog_plugin(catalog, entry)
      parsed <- jsonlite::parse_json(candidate, simplifyVector = FALSE)
      if (identical(parsed, expected)) candidate else NULL
    }, error = function(error) NULL, warning = function(warning) NULL)
    if (is.null(json)) {
      stop(text$invalid_catalog, " ", catalog_path, call. = FALSE)
    }
    ensure_directory(dirname(catalog_path), text)
    mode <- NULL
    if (platform != "win32") {
      mode <- if (file.exists(catalog_path)) file.mode(catalog_path) else "0600"
    }
    write_atomic(catalog_path, charToRaw(enc2utf8(json)), text, mode = mode)
  }

  marketplace_path <- desktop_path(catalog_path, platform)
  paste0("codex://plugins/", name, "?marketplacePath=",
         utils::URLencode(enc2utf8(marketplace_path), reserved = TRUE, repeated = TRUE))
}
