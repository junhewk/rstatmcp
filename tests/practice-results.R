library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()

tools <- package_ns$tool_definitions(text, "darwin")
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
long_folder <- package_ns$practice_folder_name(100L, strrep(text$practice_folder, 60L))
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
  if (nzchar(Sys.which("mkfifo"))) {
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

check_practice <- function() {
  previous_locale <- Sys.getlocale("LC_CTYPE")
  on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", previous_locale)))
  if (!isTRUE(l10n_info()[["UTF-8"]])) suppressWarnings(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
  if (!isTRUE(l10n_info()[["UTF-8"]])) return(invisible(NULL))

  root <- tempfile("practice-results-")
  home <- file.path(root, "PRIVATE_HOME")
  queue <- file.path(root, "queue")
  stopifnot(dir.create(home, recursive = TRUE))
  columns <- list(score = list(type = "number", range = list(10, 20), digits = 0L))
  package_ns$write_dataset(list(id = "practice-results", columns = columns), queue, text)

  call <- package_ns$call_queue_tool
  environment(call) <- list2env(list(run_practice = function(code, columns, text, title) {
    package_ns$run_practice(code, columns, text, "linux", home, allow_unsandboxed = TRUE, title = title)
  }), parent = package_ns)
  try_code <- function(title, code) call("try_code", list(title = title, code = code), queue, text)

  folders <- file.path(package_ns$results_directory(home), text$practice_folder)
  missing_title <- call("try_code", list(code = "nrow(data)"), queue, text)
  stopifnot(isTRUE(missing_title$isError),
            grepl("arguments.title", missing_title$content[[1L]]$text, fixed = TRUE))
  failed <- try_code("Failed", 'writeLines("partial file", "partial.txt"); stop("practice failed")')
  stopifnot(isTRUE(failed$isError), !dir.exists(folders),
            grepl("practice failed", failed$content[[1L]]$text, fixed = TRUE))

  code <- paste(
    'dir.create("nested")',
    sprintf('figure <- jsonlite::base64_dec("%s")', png_base64),
    'writeBin(figure, "nested/figure.PNG")',
    'writeBin(c(figure, raw(525000L)), "too-large.png")',
    'writeLines("child file", "practice.R")',
    'writeLines("another child file", "practice-2.R")',
    'stopifnot(file.symlink("nested/figure.PNG", "linked.png"), file.symlink("nested", "linked-folder"))',
    'nrow(data)',
    sep = "\n"
  )
  title <- paste0(".", text$practice_folder, "/figure.")
  response <- try_code(paste0("  ", title, "  "), code)
  # Read the response as an MCP client would, including the image item.
  reply <- jsonlite::parse_json(package_ns$wire_json(list(jsonrpc = "2.0", id = 1L, result = response)),
                               simplifyVector = FALSE)
  content <- reply$result$content
  name <- paste0("01__", text$practice_folder, "_figure_")
  saved <- file.path(folders, name)
  display_path <- file.path("~/rstatmcp-results", text$practice_folder, name)
  stopifnot(!isTRUE(reply$result$isError), identical(vapply(content, "[[", character(1L), "type"), c("text", "image")),
            identical(content[[2L]]$mimeType, "image/png"),
            identical(jsonlite::base64_dec(content[[2L]]$data), png),
            grepl(sprintf(text$practice_saved, 1L, display_path), content[[1L]]$text, fixed = TRUE),
            grepl(sprintf(text$practice_figures_omitted, 1L), content[[1L]]$text, fixed = TRUE),
            !grepl(home, content[[1L]]$text, fixed = TRUE),
            setequal(list.files(saved, all.files = TRUE, recursive = TRUE),
                     c("output.txt", "nested/figure.PNG", "too-large.png", "practice.R", "practice-2.R", "practice-3.R")),
            identical(readLines(file.path(saved, "practice.R")), "child file"),
            identical(readLines(file.path(saved, "practice-2.R")), "another child file"),
            identical(package_ns$read_file_bytes(file.path(saved, "practice-3.R")), charToRaw(code)),
            !file.exists(file.path(saved, "linked-folder")))

  stopifnot(dir.create(file.path(folders, "09_earlier")))
  concurrent <- parallel::mclapply(c("Left", "Right"), function(title) {
    package_ns$save_practice_files(saved, "nested/figure.PNG", "nrow(data)", title, home, text)
  }, mc.cores = 2L)
  numbers <- vapply(concurrent, "[[", integer(1L), "number")
  stopifnot(identical(sort(numbers), 10:11),
            all(vapply(concurrent, function(result) {
              file.exists(file.path(folders, basename(result$path), "practice.R"))
            }, logical(1L))))

  home <- file.path(root, "UNWRITABLE_HOME")
  stopifnot(dir.create(home), file.create(package_ns$results_directory(home)))
  unsaved <- try_code("Unavailable", code)
  stopifnot(!isTRUE(unsaved$isError), length(unsaved$content) == 2L,
            grepl(text$practice_save_failed, unsaved$content[[1L]]$text, fixed = TRUE),
            !grepl(home, unsaved$content[[1L]]$text, fixed = TRUE))
}

if (.Platform$OS.type == "unix") check_figures()
if (identical(Sys.info()[["sysname"]], "Linux")) check_practice()
