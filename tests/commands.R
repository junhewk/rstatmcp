Sys.unsetenv("R_TESTS")
library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()

check_commands <- function() {
  original_locale <- Sys.getlocale("LC_CTYPE")
  on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", original_locale)))
  if (!isTRUE(l10n_info()[["UTF-8"]]) && .Platform$OS.type == "unix") {
    candidate <- if (identical(Sys.info()[["sysname"]], "Darwin")) "en_US.UTF-8" else "C.UTF-8"
    suppressWarnings(Sys.setlocale("LC_CTYPE", candidate))
  }
  locale <- Sys.getlocale("LC_CTYPE")
  utf8 <- isTRUE(l10n_info()[["UTF-8"]])
  config <- package_ns$installer_config(text)
  windows <- config$platform == "win32"
  quoted <- function(value) shQuote(value, type = if (windows) "cmd" else "sh")
  root <- tempfile(if (utf8) "\ud55c\uae00 test " else "command test ")
  stopifnot(dir.create(root))
  root <- package_ns$normalize_directory(root)
  inbox <- file.path(root, "exchange")
  run_dir <- file.path(root, "launcher directory")
  caller <- file.path(root, if (utf8) "\ucf54\ub4dc folder" else "caller directory")
  stopifnot(dir.create(run_dir), dir.create(caller))
  stop_file <- file.path(root, "stop-listener")
  ready <- file.path(root, "ready")
  on.exit(invisible(file.create(stop_file)), add = TRUE, after = FALSE)

  # Use the real launcher and an isolated exchange folder, even beside a live user's session.
  launcher <- strsplit(config$launcher, "\n", fixed = TRUE)[[1L]]
  line <- which(grepl("status = run(arguments)", launcher, fixed = TRUE))
  stopifnot(length(line) == 1L, tail(launcher, 1L) == "server()")
  path <- package_ns$r_path_literal(inbox)
  launcher[[line]] <- paste0('  quit(save = "no", status = run(arguments, inbox = ', path, '), runLast = FALSE)')
  launcher[[length(launcher)]] <- paste0("server(inbox = ", path, ")")
  config$launcher <- paste0(paste(launcher, collapse = "\n"), "\n")
  runner <- package_ns$write_chatgpt_runner(config, run_dir)
  command_path <- file.path(run_dir, runner$filename)

  plots <- capabilities("png") && (capabilities("cairo") || windows || config$platform == "darwin")
  listener <- file.path(root, "listener.R")
  listener_out <- file.path(root, "listener.out")
  listener_err <- file.path(root, "listener.err")
  lib <- dirname(getNamespaceInfo(package_ns, "path"))
  value <- package_ns$r_path_literal
  writeLines(c(
    paste0("invisible(Sys.setlocale('LC_CTYPE', ", value(locale), "))"),
    paste0(".libPaths(c(", value(lib), ", .libPaths()))"),
    'ns <- loadNamespace("rstatmcp")',
    "text <- ns$install_text()",
    'if (!isTRUE(l10n_info()[["UTF-8"]])) text$practice_folder <- "practice"',
    paste0("home <- ", value(root)),
    paste0("stop_file <- ", value(stop_file)),
    "queue <- ns$queue_directory()",
    'ns$write_dataset(list(id = "command-test", columns = list(score = list(type = "number",',
    '    range = list(1L, 12L), digits = 0L))), queue, text)',
    'grDevices::pdf(file.path(home, "device.pdf"))',
    'grDevices::dev.control(displaylist = "enable")',
    'graphics::par(family = "Helvetica")',
    'if (capabilities("cairo")) options(bitmapType = "cairo")',
    paste0("stopifnot(ns$start_listener(", path, ", queue, home, text))"),
    paste0("stopifnot(file.create(", value(ready), "))"),
    "deadline <- Sys.time() + 75",
    "while (!file.exists(stop_file) && Sys.time() < deadline) later::run_now(timeoutSecs = 0.2)",
    "ns$stop_listener()",
    "invisible(grDevices::dev.off())"
  ), listener, useBytes = TRUE)
  stopifnot(system2(config$command, c("--vanilla", quoted(listener)), stdout = listener_out,
                    stderr = listener_err, wait = FALSE) == 0L)
  deadline <- Sys.time() + 15
  while (!file.exists(ready)) {
    if (Sys.time() >= deadline) {
      stop(paste(c("Listener did not start.", readLines(listener_err, warn = FALSE)), collapse = "\n"))
    }
    Sys.sleep(0.05)
  }

  out <- file.path(root, "caller.out")
  err <- file.path(root, "caller.err")
  previous <- setwd(caller)
  on.exit(setwd(previous), add = TRUE)
  spawn <- function(arguments = character(), input = "") {
    pieces <- quoted(c(command_path, arguments))
    args <- if (windows) c("/d", "/s", "/c", paste0('"', paste(pieces, collapse = " "), '"')) else pieces
    status <- suppressWarnings(system2(runner$command, args, stdin = input,
                                       stdout = out, stderr = err, timeout = 30L))
    list(status = as.integer(status), output = package_ns$read_json_text(out))
  }
  passed <- function(result) {
    if (result$status != 0L) {
      stop(paste(c(result$output, readLines(err, warn = FALSE)), collapse = "\n"), call. = FALSE)
    }
    result$output
  }
  description <- passed(spawn("describe_data"))
  stopifnot(grepl("score", description, fixed = TRUE),
            endsWith(sub("[\r\n]+$", "", description), text$command_hint))

  first <- if (utf8) "\ubd84\uc11d one.R" else "analysis one.R"
  title <- if (utf8) "\uc5f0\uc2b5 one" else "practice one"
  writeLines(c('cli_saved <- 72L', 'cat(paste0("CLI first", " ran\\n"))', if (plots) "plot(1:3)"), first)
  writeLines('stop(paste0("CLI ", "middle failed"))', "error two.R")
  writeLines('stopifnot(cli_saved == 72L); cat(paste0("CLI final", " ran\\n"))', "analysis three.R")
  batch <- spawn(c("try_code", title, first, "Error two", "error two.R", "Third", "analysis three.R"))
  markers <- vapply(c("CLI first ran", "CLI middle failed", "CLI final ran"),
                    function(marker) regexpr(marker, batch$output, fixed = TRUE)[[1L]], integer(1L))
  stopifnot(batch$status == 1L, all(markers > 0L), all(diff(markers) > 0L),
            grepl(title, batch$output, fixed = TRUE))
  if (plots) {
    figure <- "practice-01-1.png"
    stopifnot(grepl(figure, batch$output, fixed = TRUE), file.exists(figure),
              !file.exists(file.path(run_dir, figure)),
              identical(readBin(figure, "raw", n = 8L), as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))))
  }
  missing <- spawn(c("try_code", "Missing", "absent.R"))
  stopifnot(missing$status == 1L, grepl(text$command_read_failed, missing$output, fixed = TRUE))

  packages <- passed(spawn(c("request_packages", "stats", "utils")))
  stopifnot(grepl(sprintf(text$request_queued, 1L), packages, fixed = TRUE))
  if (utf8) {
    writeLines("mean(data$score, na.rm = TRUE)", "real code.R")
    real <- passed(spawn(c("request_run", "\uc2e4\uc81c \ud3c9\uade0", "real code.R", "stats")))
    stopifnot(grepl(sprintf(text$request_queued, 2L), real, fixed = TRUE))
  }
  status <- passed(spawn(c("get_status", "1")))
  stopifnot(grepl(sprintf(text$request_waiting, 1L), status, fixed = TRUE),
            spawn(c("get_status", "abc"))$status == 1L)

  input <- file.path(root, "mcp.input")
  writeLines('{"jsonrpc":"2.0","method":"initialize","id":1}', input, useBytes = TRUE)
  hello <- jsonlite::parse_json(passed(spawn(input = input)))
  stopifnot(hello$id == 1L, identical(hello$result$serverInfo$version, "0.2.1"))
}
check_commands()
