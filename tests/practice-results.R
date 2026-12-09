library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$user_text("en")
ai <- package_ns$ai_text()

tools <- ai$tools
names(tools) <- vapply(tools, "[[", character(1L), "name")
for (tool in tools) {
  stopifnot(nchar(enc2utf8(package_ns$encode_json(tool$inputSchema)), type = "bytes") < 5000L)
}
stopifnot(identical(tools$try_code$inputSchema$required, list("title", "code")),
          identical(tools$try_code$inputSchema$properties$title$type, "string"))

check_title <- package_ns$check_practice_title
stopifnot(identical(check_title("  Scores  ", text), "Scores"),
          identical(check_title(paste0(" ", strrep("x", 60L), " "), text), strrep("x", 60L)))
for (bad_title in list(NULL, NA_character_, TRUE, 17L, list("title"), "", "  ", "Title\t", "\nTitle",
                       paste0("Title", intToUtf8(0x7fL)), strrep("x", 61L))) {
  problem <- tryCatch(check_title(bad_title, text), error = identity)
  stopifnot(inherits(problem, "error"))
}
stopifnot(identical(package_ns$practice_folder_name(1L, '.a/b\\c:d*e?f"g<h>i|j.'),
                    "01__a_b_c_d_e_f_g_h_i_j_"))
long_folder <- package_ns$practice_folder_name(100L, strrep("\uc5f0\uc2b5", 60L))
stopifnot(validUTF8(long_folder), nchar(long_folder, type = "bytes") <= 255L, startsWith(long_folder, "100_"))

png_base64 <- "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR4nGNgYGD4DwABBAEAX+XDSwAAAABJRU5ErkJggg=="
png <- jsonlite::base64_dec(png_base64)

check_figures <- function() {
  output <- tempfile("practice-png-")
  stopifnot(dir.create(output))
  sizes <- c(525000L, NA_integer_, 400000L, 130000L, 0L, 0L, 0L, 0L)
  files <- sprintf("%02d.png", seq_along(sizes))
  for (index in seq_along(files)) {
    path <- file.path(output, files[[index]])
    size <- sizes[[index]]
    writeBin(if (is.na(size)) charToRaw("not a PNG") else c(png, raw(size)), path)
  }
  if (.Platform$OS.type == "unix" && nzchar(Sys.which("mkfifo"))) {
    fifo <- file.path(output, "fifo.png")
    stopifnot(system2("mkfifo", shQuote(fifo)) == 0L, !package_ns$worker_file(fifo))
    files <- c(files, "fifo.png")
  }
  figures <- package_ns$practice_figures(output, files)
  stopifnot(length(figures$items) == 4L, figures$omitted == 3L,
            all(vapply(figures$items, function(item) {
              identical(item$type, "image") && identical(item$mimeType, "image/png") &&
                !grepl("[\r\n]", item$data)
            }, logical(1L))),
            sum(vapply(figures$items, function(item) nchar(item$data), integer(1L))) <= 700000L,
            identical(jsonlite::base64_dec(figures$items[[1L]]$data), c(png, raw(400000L))),
            all(vapply(figures$items[-1L], function(item) identical(jsonlite::base64_dec(item$data), png),
                       logical(1L))))
}

check_first_device <- function() {
  stopifnot(grDevices::dev.cur() == 1L)
  directory <- tempfile("practice-first-plot-")
  stopifnot(dir.create(directory))
  old_options <- options(device = function(...) {
    grDevices::pdf(file.path(directory, "device.pdf"))
    grDevices::dev.control(displaylist = "enable")
  })
  on.exit({
    if (grDevices::dev.cur() != 1L) grDevices::dev.off()
    options(old_options)
    unlink(directory, recursive = TRUE)
  })
  # Use a PDF in place of the interactive device for the headless test.
  with_plots <- package_ns$with_practice_plots
  environment(with_plots) <- list2env(list(
    normal_plot_device = function(id) identical(names(id), "pdf"),
    copy_plot_png = function(plot, path, ...) file.create(path)
  ), parent = package_ns)
  result <- with_plots(directory, text, FALSE, {
    graphics::par(mfrow = c(1, 2))
    plot(1:3)
    list(ok = TRUE)
  })
  stopifnot(result$ok, length(result$plots) == 1L, identical(graphics::par("mfrow"), c(1L, 1L)))

  graphics::par(mfrow = c(2, 1))
  with_plots(directory, text, FALSE, {
    graphics::par(mfrow = c(1, 2))
    list(ok = TRUE)
  })
  stopifnot(identical(graphics::par("mfrow"), c(2L, 1L)))
}

check_korean_font_on_pdf <- function() {
  stopifnot(grDevices::dev.cur() == 1L)
  directory <- tempfile("practice-korean-pdf-")
  stopifnot(dir.create(directory))
  old_options <- options(device = function(...) {
    grDevices::pdf(file.path(directory, "device.pdf"))
    grDevices::dev.control(displaylist = "enable")
  })
  on.exit({
    if (grDevices::dev.cur() != 1L) grDevices::dev.off()
    options(old_options)
    unlink(directory, recursive = TRUE)
  })
  # A Korean session on macOS asks for AppleGothic, which a PDF device does not know,
  # as in R without RStudio.
  with_plots <- package_ns$with_practice_plots
  environment(with_plots) <- list2env(list(
    normal_plot_device = function(id) identical(names(id), "pdf"),
    copy_plot_png = function(plot, path, ...) file.create(path)
  ), parent = package_ns)
  result <- with_plots(directory, text, TRUE, {
    plot(1:3)
    list(ok = TRUE)
  })
  stopifnot(result$ok, length(result$plots) == 1L, identical(graphics::par("family"), ""))
}

check_practice <- function() {
  root <- tempfile("live-practice-")
  stopifnot(dir.create(root))
  home <- package_ns$normalize_directory(root)
  queue <- package_ns$queue_directory()
  utf8 <- isTRUE(l10n_info()[["UTF-8"]])

  original_directory <- getwd()
  original_depth <- sink.number()
  original_messages <- sink.number(type = "message")
  original_hook <- getHook("before.plot.new")
  original_options <- options()
  original_devices <- grDevices::dev.list()
  old_data <- mget(intersect("data", ls(.GlobalEnv, all.names = TRUE)), envir = .GlobalEnv)
  state <- package_ns$.live_state
  original_dataset <- state$dataset_id
  message_log <- NULL
  on.exit({
    package_ns$restore_practice_sinks(original_depth, original_messages)
    for (id in setdiff(grDevices::dev.list(), original_devices)) grDevices::dev.off(id)
    if (!is.null(message_log)) close(message_log)
    setHook("before.plot.new", original_hook, action = "replace")
    options(original_options)
    rm(list = intersect(c("data", "rstatmcp_live_kept"), ls(.GlobalEnv)), envir = .GlobalEnv)
    list2env(old_data, envir = .GlobalEnv)
    state$dataset_id <- original_dataset
    setwd(original_directory)
    unlink(home, recursive = TRUE)
  })

  columns <- list(score = list(type = "number", knots = as.list(seq(10, 20, length.out = 9L)),
                               digits = 0L, missing = .02))
  dataset <- list(id = "live-practice", columns = columns, rows = 200L)
  package_ns$write_dataset(dataset, queue, text)
  folders <- file.path(home, "rstatmcp-results", "practice")
  bootstrap <- "> data <- rstatmcp::practice_data()"
  stopifnot(identical(practice_data(), package_ns$make_practice_data(dataset)))

  grDevices::pdf(file.path(home, "session-device.pdf"))
  grDevices::dev.control(displaylist = "enable")
  device <- grDevices::dev.cur()
  graphics::par(family = "Helvetica")
  plot(1:3)
  old_par <- graphics::par(c("mar", "family", "col", "mfrow", "lwd"))
  hook <- function() invisible(NULL)
  setHook("before.plot.new", hook, action = "replace")
  message_log <- file(file.path(home, "messages.txt"), open = "wt")

  check_restored <- function(messages) {
    stopifnot(identical(getwd(), original_directory), sink.number() == original_depth,
              sink.number(type = "message") == messages, identical(grDevices::dev.cur(), device),
              setequal(grDevices::dev.list(), c(original_devices, device)),
              identical(graphics::par(names(old_par)), old_par),
              identical(getHook("before.plot.new"), list(hook)),
              is.null(getOption("rstatmcp.live.test")))
  }
  run <- function(code, title = "Analysis", user = text) {
    sink(message_log, type = "message")
    messages <- sink.number(type = "message")
    attempt <- tryCatch({
      printed <- utils::capture.output(result <- package_ns$call_session_tool(
        "try_code", list(code = code, title = title), queue, home, ai, user = user
      ))
      check_restored(messages)
      list(result = result, console = printed, text = result$content[[1L]]$text)
    }, error = identity,
    finally = package_ns$restore_practice_sinks(original_depth, original_messages))
    if (inherits(attempt, "error")) stop(attempt)
    attempt
  }

  code <- paste(
    "rstatmcp_live_kept <- 417L",
    "invisible(979L)",
    "local({",
    "  cat(paste0('first', '-output'), '\\n', sep = '')",
    "  message(paste0('second', '-message'))",
    "  warning(paste0('third', '-warning'))",
    "  77L",
    "})",
    "writeLines(getwd(), 'working-directory')",
    "options(rstatmcp.live.test = TRUE)",
    "setHook('before.plot.new', function() stop('changed'), action = 'replace')",
    "graphics::par(col = 'red', mar = c(1, 1, 1, 1))",
    "grDevices::pdf('extra-device.pdf')",
    "sink(type = 'message')",
    "sink('diverted.txt')",
    "stop(paste0('last', '-error'))",
    "454545L", sep = "\n"
  )
  failed <- run(code, " .Test/one. ")
  first <- file.path(folders, "01__Test_one_")
  saved_output <- gsub("\r\n", "\n", package_ns$read_json_text(file.path(first, "output.txt")), fixed = TRUE)
  positions <- vapply(c("first-output", "second-message", "third-warning", "[1] 77", "last-error"), function(part) {
    regexpr(part, saved_output, fixed = TRUE)[[1L]]
  }, integer(1L))
  stopifnot(isTRUE(failed$result$isError), identical(failed$text, saved_output),
            grepl(bootstrap, failed$text, fixed = TRUE),
            all(positions > 0L), all(diff(positions) > 0L), !grepl("[1] 979", saved_output, fixed = TRUE),
            !grepl("454545L", saved_output, fixed = TRUE),
            grepl("\n+   cat(", saved_output, fixed = TRUE),
            identical(package_ns$read_json_text(file.path(first, "practice.R")), code),
            identical(readLines(file.path(first, "working-directory")), first),
            !length(list.files(first, pattern = "\\.png$")))
  if (utf8) stopifnot(grepl(tail(failed$console, 1L), failed$text, fixed = TRUE))

  second_code <- paste("stopifnot(rstatmcp_live_kept == 417L, nrow(data) == 200L)",
                       "data$kept <- TRUE", "nrow(data)", sep = "\n")
  second <- run(gsub("\n", "\r\n", second_code, fixed = TRUE))
  third <- run("stopifnot(all(data$kept), rstatmcp_live_kept == 417L)")
  stopifnot(!isTRUE(second$result$isError), grepl("[1] 200", second$text, fixed = TRUE),
            !grepl(bootstrap, second$text, fixed = TRUE),
            identical(package_ns$read_json_text(file.path(folders, "02_Analysis", "practice.R")), second_code),
            !isTRUE(third$result$isError))

  replacement <- list(id = "replacement", columns = list(other = columns$score), rows = 200L)
  package_ns$write_dataset(replacement, queue, text)
  result <- run("stopifnot(identical(names(data), 'other'), rstatmcp_live_kept == 417L)")
  stopifnot(!isTRUE(result$result$isError), grepl(bootstrap, result$text, fixed = TRUE))
  rm("data", envir = .GlobalEnv)
  recreated <- run("stopifnot(identical(names(data), 'other'))")
  stopifnot(!isTRUE(recreated$result$isError))

  interrupted <- run(paste(
    "options(rstatmcp.live.test = TRUE)",
    "graphics::par(col = 'blue')",
    "grDevices::pdf('interrupt-device.pdf')",
    "sink('interrupt-output.txt')",
    "signalCondition(structure(list(message = 'test interrupt'), class = c('interrupt', 'condition')))",
    "787878L", sep = "\n"))
  stopifnot(isTRUE(interrupted$result$isError), !grepl("787878L", interrupted$text, fixed = TRUE))
  stopifnot(grepl(ai$practice_interrupted, interrupted$text, fixed = TRUE))

  if (capabilities("png") && (capabilities("cairo") || .Platform$OS.type == "windows" ||
                              identical(Sys.info()[["sysname"]], "Darwin"))) {
    options(bitmapType = if (capabilities("cairo")) "cairo" else getOption("bitmapType"))
    plotted <- run(paste(
      "grDevices::pdf('fresh-device.pdf')",
      "grDevices::dev.control(displaylist = 'enable')",
      "graphics::layout(matrix(1L)); graphics::par(family = 'Helvetica')",
      "barplot(1:5); plot(5:1)",
      "grid::grid.newpage(); grid::grid.text('first grid page')",
      "grid::grid.newpage(); grid::grid.rect()", sep = "\n"
    ), "Plots")
    stopifnot(!isTRUE(plotted$result$isError), length(plotted$result$content) == 5L,
              !grepl(ai$plot_copy_failed, plotted$text, fixed = TRUE))
    files <- list.files(file.path(folders, "07_Plots"), pattern = "\\.png$", full.names = TRUE)
    stopifnot(identical(basename(files), sprintf("plot-%04d.png", 1:4)))
    for (index in seq_along(files)) {
      item <- plotted$result$content[[index + 1L]]
      stopifnot(identical(item$mimeType, "image/png"),
                identical(package_ns$read_file_bytes(files[[index]]), jsonlite::base64_dec(item$data)))
    }
    base <- run("plot(1:3); plot(1:3)", "Base plots")
    stopifnot(!isTRUE(base$result$isError), length(base$result$content) == 3L)
    empty <- run("graphics::par(lwd = 2)", "No plot")
    stopifnot(!isTRUE(empty$result$isError), length(empty$result$content) == 1L,
              !grepl(ai$plot_copy_failed, empty$text, fixed = TRUE),
              !length(list.files(file.path(folders, "09_No plot"), pattern = "\\.png$")))
    added <- run("graphics::lines(1:3, 3:1)", "Added lines")
    stopifnot(!isTRUE(added$result$isError), length(added$result$content) == 2L,
              file.exists(file.path(folders, "10_Added lines", "plot-0001.png")))
  }
  korean <- package_ns$user_text("ko")
  mixed <- run("warning('test warning'); stop('test error')", "Language", korean)
  folder <- list.files(folders, pattern = "_Language$", full.names = TRUE)
  output <- package_ns$read_worker_output(folder, korean)
  number <- as.integer(sub("_.*$", "", basename(folder)))
  stopifnot(isTRUE(mixed$result$isError),
            startsWith(mixed$text, sprintf(ai$practice_heading, number, "Language")),
            grepl(paste0(ai$warning_prefix, "test warning"), mixed$text, fixed = TRUE),
            grepl(paste0(ai$error_prefix, "test error"), mixed$text, fixed = TRUE),
            startsWith(output, sprintf(korean$practice_heading, number, "Language")),
            grepl(paste0(korean$warning_prefix, "test warning"), output, fixed = TRUE))
  if (identical(Sys.info()[["sysname"]], "Linux")) {
    concurrent <- parallel::mclapply(c("Left", "Right"), function(title) {
      package_ns$create_practice_folder(title, home, text)
    }, mc.cores = 2L)
    numbers <- vapply(concurrent, "[[", integer(1L), "number")
    stopifnot(diff(sort(numbers)) == 1L, all(dir.exists(vapply(concurrent, "[[", character(1L), "path"))))
  }
}

check_figures()
check_first_device()
check_korean_font_on_pdf()
check_practice()
