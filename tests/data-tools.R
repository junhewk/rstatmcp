library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()
stopifnot(length(formals(add_data)) == 0L)
number_range <- package_ns$number_range
stopifnot(identical(number_range(rep(42:58, each = 10L)), c(42, 58)),
          identical(number_range(seq(1, 2.2, length.out = 120L)), c(1.1, 2.1)),
          identical(number_range(rep(40:79, each = 10L)), c(40, 75)),
          isTRUE(all.equal(number_range(rep(c(40.024, 40.985), each = 20L)), c(40.1, 40.9))))
skewed <- c(rep(80, 12), rep(84, 24), rep(100, 150), rep(127, 43), rep(130, 10), 9000)
stopifnot(identical(number_range(skewed), c(80, 130)),
          identical(number_range(skewed[-which(skewed == 130)[1:2]]), c(85, 125)))
number_labels <- package_ns$category_choice(rep(c("10", "9", "2"), each = 10L), text)
stopifnot(identical(number_labels$metadata$categories, list("2", "9", "10")))

unsafe_name <- paste0("flag\nfake", intToUtf8(0x2028L), "\rx", intToUtf8(0x85L))
unsafe_label <- paste0("a\nb", intToUtf8(0x2029L), "\tz", intToUtf8(0x9bL))
described_columns <- list(glucose = list(type = "number", range = list(80, 130)),
                          sex = list(type = "category", categories = list("1", "2")),
                          visit = list(type = "date", range = list(1990, 2020)))
described_columns[[unsafe_name]] <- list(type = "category", categories = list(unsafe_label))
described <- package_ns$describe_snapshot(list(columns = described_columns), text)
lines <- strsplit(described, "\n", fixed = TRUE)[[1L]]
stopifnot(length(lines) == 4L,
          identical(lines[1:3], c(
            paste0("glucose: ", text$types$number, ", ", text$practice_range, " 80~130"),
            paste("sex:", text$types$category, '"1", "2"'),
            paste0("visit: ", text$types$date, ", ", text$practice_range, " 1990~2020")
          )),
          startsWith(lines[[4L]], "flag\\nfake\\u2028\\rx\\u0085:"),
          endsWith(lines[[4L]], '"a\\nb\\u2029\\tz\\u009b"'))
if (isTRUE(l10n_info()[["UTF-8"]])) {
  console <- list(list(choice = list(metadata = list(type = "number"))),
                  list(choice = list(metadata = list(type = "number"), reason = text$hidden_user)))
  names(console) <- c(text$column_prefix, "XY")
  lines <- utils::capture.output(package_ns$show_choices(console, text))
  widths <- vapply(strsplit(lines, text$types$number, fixed = TRUE),
                   function(parts) nchar(parts[[1L]], type = "width"), integer(1L))
  stopifnot(length(lines) == 2L, widths[[1L]] == widths[[2L]],
            grepl(paste0("[", text$column_hidden, "]"), lines[[2L]], fixed = TRUE),
            endsWith(lines[[2L]], paste0("(", text$hidden_user, ")")))
}

root <- tempfile("data-tools-")
stopifnot(dir.create(root))
queue <- file.path(root, "queue")
path_prefix <- if (isTRUE(l10n_info()[["UTF-8"]])) paste0(text$column_prefix, " ") else ""
path <- file.path(root, paste0(path_prefix, "PRIVATE_CSV_PATH 'source'.csv"))

csv_text <- function(columns) {
  quote_field <- function(value) paste0('"', gsub('"', '""', enc2utf8(value), fixed = TRUE), '"')
  header <- paste(quote_field(names(columns)), collapse = ",")
  rows <- do.call(paste, c(unname(lapply(columns, quote_field)), list(sep = ",")))
  paste0(paste(c(header, rows), collapse = "\n"), "\n")
}

size <- 120L
glucose <- as.character(rep(seq.int(70L, 160L, by = 6L), length.out = size))
glucose[[size]] <- "9876543212345"
arm <- rep(c("A", "B"), each = size / 2L)
arm[1:3] <- "PRIVATE_SMALL_LABEL"
merge <- arm
merge[4:11] <- "PRIVATE_SMALL_OTHER"
years <- rep(seq.int(1990L, 2020L, by = 3L), length.out = size)
people <- paste0(intToUtf8(0xac00L), intToUtf8(0xac00L + seq_len(24L), multiple = TRUE))
code_name <- paste0(intToUtf8(96L), 'system("x")', intToUtf8(96L))
korean_name <- paste0(text$column_prefix, "-check")
columns <- list(
  paste0("PRIVATE_PERSON_", seq_len(size)), glucose, arm, merge, sprintf("%d-01-02", years),
  as.character(rep(seq(0.5, 7.5, by = 0.5), length.out = size)),
  rep(c(intToUtf8(0xac00L), intToUtf8(0xb098L)), each = size / 2L),
  rep(c("", "NA"), length.out = size), rep("7", size), rep(people, length.out = size),
  as.character(seq_len(size)), rep("1", size), rep("1", size), rep("1", size)
)
names(columns) <- c("patient_name", "glucose", "arm", "merge", "visit", code_name, korean_name,
                    "all_missing", "constant", "people", "serial", "", "repeated", "repeated")
korean_private <- text$sensitive_names[[4L]]
columns[[korean_private]] <- rep("PRIVATE_PERSON_KOREAN", size)
columns$long_text <- rep(strrep("PRIVATE_LONG_TEXT", 5L), size)
csv <- csv_text(columns)
writeBin(c(as.raw(c(239, 187, 191)), charToRaw(enc2utf8(csv))), path)
original <- package_ns$read_data_csv(path, text)
stopifnot(all(vapply(original, is.character, logical(1L))),
          identical(original$glucose, glucose), all(is.na(original$all_missing)),
          identical(names(original)[c(12L, 14L)], paste0(text$column_prefix, c(12L, 14L))))

plain_utf8 <- file.path(root, "utf8.csv")
writeBin(charToRaw(enc2utf8(csv)), plain_utf8)
cp949 <- file.path(root, "cp949.csv")
writeBin(iconv(csv, from = "UTF-8", to = "CP949", toRaw = TRUE)[[1L]], cp949)
stopifnot(identical(package_ns$read_data_csv(plain_utf8, text), original),
          identical(package_ns$read_data_csv(cp949, text), original))

one_row <- file.path(root, "one.csv")
writeBin(charToRaw(enc2utf8(csv_text(lapply(columns, "[", 1L)))), one_row)
empty <- file.path(root, "empty.csv")
writeBin(raw(0L), empty)
for (bad in c(one_row, empty, paste0(path, ".missing"))) {
  problem <- tryCatch(package_ns$inspect_data(package_ns$read_data_csv(bad, text), text), error = identity)
  stopifnot(inherits(problem, "error"),
            !grepl("PRIVATE_CSV_PATH", conditionMessage(problem), fixed = TRUE))
}
stopifnot(!dir.exists(queue))

profiles <- package_ns$inspect_data(original, text)
stopifnot(identical(profiles$patient_name$choice$reason, text$hidden_name),
          identical(profiles[[korean_private]]$choice$reason, text$hidden_name),
          identical(profiles$people$choice$reason, text$hidden_people_names),
          identical(profiles$serial$choice$reason, text$hidden_distinct_number),
          identical(profiles$long_text$choice$reason, text$hidden_long_text),
          !is.null(profiles$all_missing$choice$reason), !is.null(profiles$constant$choice$reason),
          identical(package_ns$column_choice(profiles$constant, "number", text)$reason, text$number_no_range),
          identical(profiles$visit$choice$values, as.numeric(years)),
          identical(profiles$visit$choice$metadata$type, "date"),
          isTRUE(profiles$arm$choice$dropped), all(is.na(profiles$arm$choice$values[1:3])),
          sum(profiles$merge$choice$values == text$other_category) == 11L)

set.seed(713L)
seed <- .Random.seed
prepared <- package_ns$prepare_dataset(profiles)
invisible(package_ns$practice_data(prepared$columns))
stopifnot(identical(seed, .Random.seed), !dir.exists(queue))
rm(".Random.seed", envir = .GlobalEnv)
package_ns$write_dataset(prepared, queue, text)
active <- package_ns$restore_dataset(original, prepared$columns, text)
stopifnot(identical(as.character(active$arm), profiles$arm$choice$values),
          identical(levels(active$arm), c("A", "B")), is.double(active$visit))

dataset <- package_ns$read_dataset(queue, text)
stopifnot(setequal(names(dataset), c("id", "columns")),
          !any(c("patient_name", "people", "serial", "all_missing", "constant") %in% names(dataset$columns)),
          dataset$columns[[code_name]]$digits == 1L)
practice <- package_ns$practice_data(dataset$columns)
stopifnot(nrow(practice) == 200L, identical(names(practice), names(active)),
          identical(levels(practice$merge), levels(active$merge)),
          all(vapply(practice, function(values) sum(is.na(values)) == 4L, logical(1L))),
          !exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
limits <- unlist(dataset$columns$glucose$range)
values <- profiles$glucose$choice$values
stopifnot(sum(values <= limits[[1L]]) >= 10L, sum(values >= limits[[2L]]) >= 10L,
          limits[[2L]] < 1000L,
          all(practice$glucose >= limits[[1L]] & practice$glucose <= limits[[2L]], na.rm = TRUE))

wire <- character()
call_tool <- function(name, arguments = NULL) {
  request <- list(jsonrpc = "2.0", id = 1L, method = "tools/call",
                  params = list(name = name, arguments = arguments))
  bytes <- charToRaw(enc2utf8(package_ns$encode_json(request)))
  response <- package_ns$handle_mcp_line(bytes, text, list(name = "rstatmcp"), queue, inbox = NULL)
  wire <<- c(wire, package_ns$wire_json(response))
  stopifnot(is.null(response$error))
  response$result
}
message_text <- function(result) result$content[[1L]]$text

description <- call_tool("describe_data")
stopifnot(identical(message_text(description),
                    paste(package_ns$describe_snapshot(prepared, text), text$pick_rule, sep = "\n\n")))
snippet_data <- function(snippet) {
  scope <- new.env(parent = baseenv())
  eval(parse(text = snippet, encoding = "UTF-8"), envir = scope)
  scope$data
}
snippet <- message_text(call_tool("get_practice_data"))
snippet_lines <- strsplit(snippet, "\n", fixed = TRUE)[[1L]]
stopifnot(identical(snippet_data(snippet), practice),
          startsWith(trimws(snippet_lines[[3L]]), "set.seed("),
          sum(startsWith(trimws(snippet_lines), paste0(package_ns$practice_marker, "[["))) == length(dataset$columns),
          !grepl(".Random.seed", snippet, fixed = TRUE))
empty_columns <- package_ns$empty_object()
stopifnot(identical(snippet_data(package_ns$practice_snippet(empty_columns)),
                    package_ns$practice_data(empty_columns)))
quoted_name <- paste0(korean_name, '"\\', '); stop("literal") #')
quoted_levels <- list('"; stop("literal") #', paste0(korean_name, "\\", intToUtf8(0x1f9eaL)))
quoted <- list(list(type = "category", categories = quoted_levels))
names(quoted) <- quoted_name
quoted_dataset <- dataset
quoted_dataset$columns <- c(dataset$columns, quoted)
package_ns$write_dataset(quoted_dataset, queue, text)
quoted_frame <- snippet_data(message_text(call_tool("get_practice_data")))
stopifnot(identical(quoted_frame, package_ns$practice_data(quoted_dataset$columns)),
          identical(tail(names(quoted_frame), 1L), quoted_name),
          identical(levels(quoted_frame[[quoted_name]]), unlist(quoted_levels)))
package_ns$write_dataset(dataset, queue, text)

summary <- strrep(text$column_prefix, 500L)
arguments <- list(code = "ggplot2::ggplot(data); mean(data$glucose, na.rm = TRUE)",
                  summary = summary, packages = list("survival"))
queued <- call_tool("request_run", arguments)
first_request <- package_ns$read_queue_request(queue, 1L, text)
stopifnot(identical(message_text(queued), sprintf(text$request_queued, 1L)),
          identical(first_request$summary, summary), identical(first_request$code, arguments$code),
          identical(first_request$packages, list("survival", "ggplot2")),
          identical(call_tool("request_run", arguments), queued),
          identical(message_text(call_tool("get_status", list(id = 1L))), sprintf(text$request_waiting, 1L)))
arguments$summary <- paste0(summary, "x")
stopifnot(isTRUE(call_tool("request_run", arguments)$isError))
arguments$summary <- text$practice_only
arguments$code <- paste(snippet, "nrow(data)", sep = "\n")
stopifnot(isTRUE(call_tool("request_run", arguments)$isError),
          isTRUE(package_ns$call_queue_tool("try_code", list(title = "Snippet", code = arguments$code),
                                           queue, text)$isError))
arguments$code <- 'base::system("PRIVATE_CSV_PATH")'
stopifnot(isTRUE(call_tool("request_run", arguments)$isError))
packages <- call_tool("request_packages", list(packages = list("ggplot2")))
stopifnot(identical(message_text(packages), sprintf(text$request_queued, 2L)),
          identical(message_text(call_tool("get_status", list(id = 2L))), sprintf(text$request_waiting, 2L)),
          isTRUE(call_tool("request_packages", list(packages = list("curl")))$isError),
          isTRUE(call_tool("describe_data", list(extra = "PRIVATE_PERSON_1"))$isError),
          isTRUE(call_tool("get_practice_data", list(extra = "PRIVATE_CSV_PATH"))$isError),
          isTRUE(call_tool("get_status", list(id = 999L))$isError),
          isTRUE(call_tool("get_status", list(id = "../PRIVATE_CSV_PATH"))$isError))
repeated_field <- paste0(
  '{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"get_status",',
  '"arguments":{"id":1,"id":1}}}'
)
repeated_reply <- package_ns$handle_mcp_line(charToRaw(repeated_field), text, list(name = "rstatmcp"), queue, inbox = NULL)
stopifnot(isTRUE(repeated_reply$result$isError))
wire <- c(wire, package_ns$wire_json(repeated_reply))

updated <- package_ns$prepare_dataset(profiles)
package_ns$write_dataset(updated, queue, text)
old <- package_ns$read_queue_request(queue, 1L, text)
stopifnot(identical(old$dataset_id, dataset$id), !identical(old$dataset_id, updated$id),
          identical(message_text(call_tool("get_status", list(id = 1L))), sprintf(text$request_failed, 1L)),
          identical(message_text(call_tool("get_status", list(id = 2L))), sprintf(text$request_waiting, 2L)))

connected <- file.path(root, "PRIVATE_PROJECT")
config_dir <- file.path(root, ".codex")
stopifnot(dir.create(connected), dir.create(config_dir))
connected_csv <- file.path(connected, basename(path))
stopifnot(file.copy(path, connected_csv))
config_path <- file.path(config_dir, "config.toml")
heading <- paste0("[projects.", package_ns$encode_json(package_ns$normalize_directory(connected)), "]")
config_bytes <- charToRaw(enc2utf8(paste(heading, 'trust_level = "trusted"', sep = "\n")))
writeBin(config_bytes, config_path)
inside <- utils::capture.output(package_ns$warn_data_location(connected_csv, text, home = root, codex = ""))
outside <- utils::capture.output(package_ns$warn_data_location(path, text, home = root, codex = ""))
overridden <- utils::capture.output(package_ns$warn_data_location(connected_csv, text, codex = config_dir))
stopifnot(length(inside) == 2L, length(outside) == 1L,
          identical(overridden, inside),
          identical(inside[[1L]], outside[[1L]]), identical(package_ns$read_file_bytes(config_path), config_bytes),
          !any(grepl("PRIVATE_", inside, fixed = TRUE)))
if (isTRUE(l10n_info()[["UTF-8"]])) {
  stopifnot(identical(inside, c(text$file_access_notice, text$connected_folder)))
}

files <- list.files(queue, all.files = TRUE, recursive = TRUE, full.names = TRUE)
messages <- c(wire, vapply(files, package_ns$read_json_text, character(1L)))
for (marker in c("PRIVATE_PERSON_", "PRIVATE_SMALL_LABEL", "PRIVATE_SMALL_OTHER", "PRIVATE_LONG_TEXT", "9876543212345",
                "PRIVATE_CSV_PATH", "patient_name")) {
  stopifnot(!any(grepl(marker, messages, fixed = TRUE, useBytes = TRUE)))
}
