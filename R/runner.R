sandbox_profile <- function(r, libraries, home, output, work) {
  locations <- function(paths, kind) {
    paths <- normalizePath(paths, winslash = "/", mustWork = FALSE)
    paste0(" (", kind, " ", vapply(paths, encode_json, character(1L)), ")", collapse = "")
  }
  users <- normalizePath("/Users", winslash = "/", mustWork = FALSE)
  home <- normalizePath(home, winslash = "/", mustWork = TRUE)
  private <- if (identical(home, users) || startsWith(home, paste0(users, "/"))) users else c(users, home)
  readable <- c(libraries, file.path(home, "Library", "Fonts"), output, work)
  paste(
    "(version 1)", "(allow default)", "(deny network*)", "(deny appleevent-send)",
    "(deny process-exec*)",
    paste0("(allow process-exec*", locations(c(r, "/bin/sh", "/bin/bash", "/usr/bin/uname"), "literal"), ")"),
    paste0("(deny file-read-data",
           locations(c(private, "/Volumes", "/private/tmp", "/private/var/folders"), "subpath"), ")"),
    paste0("(allow file-read-data", locations(readable, "subpath"), ")"),
    "(deny file-write*)",
    paste0("(allow file-write*", locations(c(output, work), "subpath"), ' (literal "/dev/null"))'),
    "(deny signal (target others))",
    sep = "\n"
  )
}

runner_workspace <- function(platform, text) {
  roots <- normalize_directory(tempdir())
  # The child uses this workspace as TMPDIR, which cannot contain spaces.
  if (platform == "win32") {
    if (grepl("[[:space:]]", roots)) {
      short_name <- get("shortPathName", envir = asNamespace("utils"))
      roots <- c(roots, suppressWarnings(short_name(roots)))
    }
  } else {
    roots <- c(roots, normalize_directory("/tmp"))
  }
  for (root in unique(roots)) {
    if (!is.na(root) && nzchar(root) && !grepl("[[:space:]]", root)) {
      directory <- tempfile("rstatmcp-run-", tmpdir = root)
      if (dir.create(directory, showWarnings = FALSE, mode = "0700")) return(directory)
    }
  }
  stop(simpleError(text$runner_temp))
}

runner_environment <- function(output, work, platform) {
  env <- c(R_HOME = R.home(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
           R_SHARE_DIR = Sys.getenv("R_SHARE_DIR", R.home("share")),
           R_INCLUDE_DIR = Sys.getenv("R_INCLUDE_DIR", R.home("include")),
           R_DOC_DIR = Sys.getenv("R_DOC_DIR", R.home("doc")), TMPDIR = work, HOME = output)
  arch <- Sys.getenv("R_ARCH")
  if (nzchar(arch)) env <- c(env, R_ARCH = arch)
  if (platform == "win32") {
    system_root <- Sys.getenv("SystemRoot", "C:/Windows")
    return(c(env, SystemRoot = system_root, WINDIR = system_root,
             COMSPEC = file.path(system_root, "System32", "cmd.exe"),
             R_USER = output, USERPROFILE = output, TEMP = work, TMP = work,
             PATH = paste(file.path(system_root, "System32"), system_root, sep = ";")))
  }
  locale <- if (platform == "darwin") "en_US.UTF-8" else "C.UTF-8"
  env <- c(env, LANG = locale, LC_ALL = locale, PATH = "/usr/bin:/bin")
  fallback <- Sys.getenv("DYLD_FALLBACK_LIBRARY_PATH")
  if (platform == "darwin" && nzchar(fallback)) env <- c(env, DYLD_FALLBACK_LIBRARY_PATH = fallback)
  env
}

worker_command <- function(work, output, platform, home, text, practice, korean_font,
                           scope = text$all_rows) {
  asset <- system.file("runner.R", package = package_name(), mustWork = TRUE)
  if (!file.copy(asset, work)) {
    stop(simpleError(text$runner_start_failed))
  }
  script <- file.path(work, "runner.R")
  settings <- c(text[if (practice) "practice_run_header" else "real_run_header"],
                list(korean_font = korean_font))
  if (!practice) settings$scope <- scope
  write_json_file(file.path(work, "settings.json"), settings, text)
  language <- if (identical(attr(text, "language"), "ko")) "ko" else "en"
  env <- c(runner_environment(output, work, platform), LANGUAGE = language)
  mode <- if (practice) "practice" else "real"
  if (platform == "win32") {
    batch_escape <- function(value) gsub("%", "%%", enc2utf8(value), fixed = TRUE)
    r <- file.path(R.home("bin"), "Rscript.exe")
    paths <- batch_escape(desktop_path(c(r, script, work, output), platform))
    commands <- c("@echo off", "setlocal DisableDelayedExpansion", 'set "ERRORLEVEL="',
                  "chcp 65001 <nul >nul",
                  paste0('set "', names(env), "=", batch_escape(env), '"'),
                  paste0('cd /d "', paths[[4L]], '" || exit /b 1'),
                  sprintf('"%s" --vanilla "%s" "%s" %s', paths[[1L]], paths[[2L]], paths[[3L]], mode),
                  "exit /b %errorlevel%", "")
    writeBin(charToRaw(enc2utf8(paste(commands, collapse = "\r\n"))), file.path(work, "run.cmd"))
    return(list(command = "cmd.exe", args = c("/d", "/c", "run.cmd"),
                pipe = "cmd.exe /d /c run.cmd > startup.log 2>&1"))
  }

  if (platform == "darwin") {
    sandbox <- "/usr/bin/sandbox-exec"
    r <- file.path(R.home("bin"), "exec", "R")
    if (!file.exists(sandbox) || !file.exists(r)) {
      stop(simpleError(text$sandbox_unavailable))
    }
    r <- normalize_directory(r)
    profile <- file.path(work, "profile.sb")
    writeBin(charToRaw(enc2utf8(sandbox_profile(r, .libPaths(), home, output, work))), profile)
    program <- c(sandbox, "-f", profile, r, "--no-echo", "--no-restore", "--no-save",
                 "--no-init-file", "--no-site-file", "--no-environ", paste0("--file=", script),
                 "--args", work, mode)
  } else {
    program <- c(file.path(R.home("bin"), "Rscript"), "--vanilla", script, work, mode)
  }
  command <- paste("cd", shQuote(output, type = "sh"), "&& exec", "/usr/bin/env -i",
                   paste(shQuote(c(paste0(names(env), "=", env), program), type = "sh"), collapse = " "))
  list(command = "/bin/sh", args = c("-c", shQuote(command, type = "sh")),
       pipe = paste(command, ">", shQuote(file.path(work, "startup.log"), type = "sh"), "2>&1"))
}

run_worker <- function(code, data, output, text, platform = desktop_platform(text),
                       home = os_home(list(platform = platform, text = text)),
                       practice = FALSE, allow_unsandboxed = FALSE, timeout = 45L,
                       language = attr(text, "language"), scope = text$all_rows) {
  if (platform != "darwin" && !allow_unsandboxed) {
    stop(simpleError(text$sandbox_unavailable))
  }
  output <- normalize_directory(output)
  work <- runner_workspace(platform, text)
  on.exit(unlink(work, recursive = TRUE, expand = FALSE))
  on.exit(unlink(file.path(output, ".cache"), recursive = TRUE, expand = FALSE), add = TRUE)
  writeBin(charToRaw(enc2utf8(code)), file.path(work, "code.R"))
  korean_font <- needs_korean_font(code, data, language, platform)
  command <- worker_command(work, output, platform, home, text, practice, korean_font, scope)
  if (platform == "win32") {
    previous <- setwd(work)
    on.exit(setwd(previous), add = TRUE, after = FALSE)
  }

  if (practice) {
    input <- file.path(work, "practice.rds")
    saveRDS(data, input, compress = FALSE)
    log <- file.path(work, "startup.log")
    status <- suppressWarnings(system2(command$command, command$args, stdin = input,
                                       stdout = log, stderr = log, timeout = timeout))
    if (status == 124L) {
      return(list(ok = FALSE, expression = 0L, message = text$runner_timeout,
                  message_key = "runner_timeout"))
    }
  } else {
    tryCatch(suppressWarnings({
      input <- pipe(command$pipe, "wb")
      tryCatch(serialize(data, input), finally = close(input))
    }), error = function(error) invisible(NULL))
  }
  path <- file.path(work, "status.json")
  status <- if (worker_file(path)) {
    tryCatch(read_json_file(path), error = function(error) NULL, warning = function(warning) NULL)
  }
  if (!is_json_object(status)) status <- NULL
  if (isTRUE(status[["ok"]])) {
    return(list(ok = TRUE))
  }
  expression <- status[["expression"]]
  if (!is_json_number(expression) || expression < 0 || expression > .Machine$integer.max) {
    expression <- 0L
  }
  message <- status[["message"]]
  if (!is_json_string(message)) {
    return(list(ok = FALSE, expression = as.integer(expression), message = text$runner_start_failed,
                message_key = "runner_start_failed"))
  }
  list(ok = FALSE, expression = as.integer(expression), message = message)
}

worker_file <- function(path) {
  # Do not follow a link created by the child when reading its results in the parent.
  links <- Sys.readlink(c(dirname(path), path))
  if (!all(is.na(links) | !nzchar(links))) return(FALSE)
  if (.Platform$OS.type == "unix") {
    # Unlike utils::file_test(), Unix test -f excludes FIFOs and other special files.
    return(system2("/bin/test", c("-f", shQuote(path, type = "sh")), stdout = FALSE, stderr = FALSE) == 0L)
  }
  utils::file_test("-f", path)
}

practice_files <- function(directory, prefix = "") {
  link <- Sys.readlink(directory)
  if (!is.na(link) && nzchar(link)) return(character())
  entries <- list.files(directory, all.files = TRUE, no.. = TRUE)
  paths <- file.path(directory, entries)
  links <- Sys.readlink(paths)
  folders <- dir.exists(paths) & (is.na(links) | !nzchar(links))
  c(paste0(prefix, entries[!folders], recycle0 = TRUE), unlist(lapply(entries[folders], function(name) {
    practice_files(file.path(directory, name), paste0(prefix, name, "/"))
  }), use.names = FALSE))
}

read_worker_output <- function(directory, text) {
  log <- file.path(directory, "output.txt")
  if (!worker_file(log)) return("")
  input <- file(log, "rb")
  on.exit(close(input))
  bytes <- readBin(input, "raw", n = 80001L)
  output <- iconv(rawToChar(bytes[bytes != as.raw(0L)]), from = "UTF-8", to = "UTF-8", sub = "?")
  output <- gsub("\r\n", "\n", output, fixed = TRUE)
  if (length(bytes) > 80000L || nchar(output) > 20000L) {
    paste0(substr(output, 1L, 20000L), "\n", text$output_truncated)
  } else output
}

run_practice <- function(code, dataset, text, platform = desktop_platform(text),
                         home = os_home(list(platform = platform, text = text)), timeout = 45L,
                         language = session_language()) {
  output <- tempfile("rstatmcp-practice-")
  ensure_directory(output, text)
  output <- normalize_directory(output)
  on.exit(unlink(output, recursive = TRUE, expand = FALSE))
  result <- run_worker(code, make_practice_data(dataset), output, text, platform, home,
                       practice = TRUE, allow_unsandboxed = TRUE, timeout = timeout, language = language)
  if (!result$ok) result$output <- read_worker_output(output, text)
  result
}
