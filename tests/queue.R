Sys.unsetenv("R_TESTS")
library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()
if (!isTRUE(l10n_info()[["UTF-8"]])) text$log_filename <- "audit.csv"

queue <- package_ns$queue_directory()
stopifnot(startsWith(queue, file.path(tempdir(), "")), !dir.exists(queue),
          is.null(package_ns$read_dataset(queue, text)), !file.exists(package_ns$vault_path(queue)))
columns <- list(score = list(type = "number", range = list(10L, 50L), digits = 0L))
dataset <- list(id = "session-test", columns = columns)
password <- "session test password"
encrypted <- package_ns$encrypt_vault(charToRaw("score\n25\n"), "original.csv", dataset$id, password, text)
package_ns$save_vault(queue, encrypted, dataset, text)

run_arguments <- function(value) {
  list(code = paste0("mean(data$score) + ", value), summary = text$practice_range, packages = list())
}
enqueue <- function(value) {
  item <- package_ns$validated_request("run", run_arguments(value), dataset, text)
  package_ns$enqueue_request(queue, item, text)
}
for (id in 1:20) stopifnot(enqueue(id) == id)
stopifnot(enqueue(1L) == 1L, identical(package_ns$request_ids(queue), 1:20),
          inherits(tryCatch(enqueue(21L), error = identity), "error"))
dataset$id <- "replacement-test"
package_ns$write_dataset(dataset, queue, text)
precise <- "9007199254740991"
id <- enqueue(precise)
request <- package_ns$read_queue_request(queue, id, text)
stopifnot(id == 21L, identical(request$dataset_id, dataset$id),
          identical(request$code, run_arguments(precise)$code))
if (.Platform$OS.type != "windows") {
  directories <- c(queue, file.path(queue, "requests"), package_ns$request_directory(queue, id))
  stopifnot(all(file.mode(directories) == as.octmode("0700")))
}

# A new R process starts with an empty queue and still shares the persistent results folder.
home <- tempfile("results-shared-")
stopifnot(dir.create(home))
date <- as.Date("2026-01-02")
result <- package_ns$create_result_folder(home, text, date)
stopifnot(identical(basename(result$output), "2026-01-02_01"))
package_ns$log_review(home, request, "run", "done", text, result$number)

script <- tempfile(fileext = ".R")
payload <- tempfile()
output <- tempfile()
errors <- tempfile()
values <- vapply(c(home, text$log_filename, payload, queue,
                   dirname(getNamespaceInfo(package_ns, "path"))),
                 package_ns$r_path_literal, character(1L))
writeLines(c(
  paste0(".libPaths(c(", values[[5L]], ", .libPaths()))"),
  "library(rstatmcp)",
  'ns <- asNamespace("rstatmcp")',
  "text <- ns$install_text()",
  paste0("text$log_filename <- ", values[[2L]]),
  paste0("home <- ", values[[1L]]),
  "queue <- ns$queue_directory()",
  paste0("stopifnot(!identical(queue, ", values[[4L]], "), is.null(ns$read_dataset(queue, text)),"),
  "          !file.exists(ns$vault_path(queue)), !length(ns$request_ids(queue)))",
  'item <- list(type = "packages", packages = list("stats"))',
  "stopifnot(ns$enqueue_request(queue, item, text) == 1L)",
  'result <- ns$create_result_folder(home, text, as.Date("2026-01-02"))',
  'stopifnot(identical(basename(result$output), "2026-01-02_02"))',
  'ns$log_review(home, item, "run", "done", text, result$number)',
  paste0("writeLines(queue, ", values[[3L]], ")")
), script, useBytes = TRUE)
command <- package_ns$installer_config(text)$command
status <- system2(command, c("--vanilla", shQuote(script)), stdout = output, stderr = errors, timeout = 15L)
if (status != 0L) stop(paste(readLines(errors, warn = FALSE), collapse = "\n"), call. = FALSE)
stopifnot(!dir.exists(readLines(payload)), dir.exists(result$output),
          dir.exists(file.path(dirname(result$output), "2026-01-02_02")),
          file.exists(package_ns$vault_path(queue)))
log <- package_ns$read_file_bytes(file.path(dirname(result$output), text$log_filename))
rows <- read.csv(text = package_ns$utf8_text(log[-(1:3)]), encoding = "UTF-8")
stopifnot(identical(rows[[2L]], 1:2))
