library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$user_text("en")
ai <- package_ns$ai_text()
stopifnot(length(formals(add_data)) == 0L)
number_labels <- package_ns$category_choice(rep(c("10", "9", "2"), each = 10L),
                                            seq_len(30L), "ordered", NULL, text)
stopifnot(identical(number_labels$metadata$categories, list("2", "9", "10")))

unsafe_name <- paste0("flag\nfake", intToUtf8(0x2028L), "\rx", intToUtf8(0x85L))
unsafe_label <- paste0("a\nb", intToUtf8(0x2029L), "\tz", intToUtf8(0x9bL))
described_columns <- list(glucose = list(type = "number", knots = list(80, 130)),
                          sex = list(type = "ordered", categories = list("1", "2")),
                          visit = list(type = "date", range = list("1990", "2020")))
described_columns[[unsafe_name]] <- list(type = "unordered", categories = list(unsafe_label))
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
path_prefix <- if (isTRUE(l10n_info()[["UTF-8"]])) "\ud55c\uae00 " else ""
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
korean_name <- "\ud55c\uae00-check"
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
menu_calls <- 0L
consent <- utils::capture.output(selected <- package_ns$choose_columns(profiles["glucose"], "choose-test", text,
  read = function(prompt) "",
  menu = function(choices) {
    stopifnot(identical(choices, c(text$save_data, text$choose_again, text$cancel_data)))
    menu_calls <<- menu_calls + 1L
    cat("Save menu\n")
    1L
  }))
stopifnot(selected$id == "choose-test", menu_calls == 1L,
          identical(tail(consent, 3L), c(text$practice_small, text$live_consent, "Save menu")),
          grepl("~/rstatmcp-results", text$live_consent, fixed = TRUE))

constant <- profiles$constant
constant$type <- "number"
stopifnot(identical(profiles$patient_name$choice$reason, text$hidden_name),
          identical(profiles[[korean_private]]$choice$reason, text$hidden_name),
          identical(profiles$people$choice$reason, text$hidden_people_names),
          identical(profiles$serial$choice$reason, text$hidden_distinct_number),
          identical(profiles$long_text$choice$reason, text$hidden_long_text),
          !is.null(profiles$all_missing$choice$reason), !is.null(profiles$constant$choice$reason),
          identical(package_ns$column_choice(constant, text, seq_len(size))$reason, text$number_no_range),
          identical(profiles$visit$choice$values, as.numeric(as.Date(sprintf("%d-01-02", years)))),
          identical(profiles$visit$choice$metadata$type, "date"),
          isTRUE(profiles$arm$choice$dropped), all(is.na(profiles$arm$choice$values[1:3])),
          sum(profiles$merge$choice$values == text$other_category) == 11L)

set.seed(713L)
seed <- .Random.seed
prepared <- package_ns$prepare_dataset(profiles, text = text)
invisible(package_ns$make_practice_data(prepared))
stopifnot(identical(seed, .Random.seed), !dir.exists(queue))
rm(".Random.seed", envir = .GlobalEnv)
package_ns$write_dataset(prepared, queue, text)
active <- package_ns$restore_dataset(original, prepared$columns, text)
stopifnot(identical(as.character(active$arm), profiles$arm$choice$values),
          identical(levels(active$arm), c("A", "B")), inherits(active$visit, "Date"))

dataset <- package_ns$read_dataset(queue, text)
stopifnot(identical(dataset$id, prepared$id), is.null(dataset$model), is.null(dataset$confirmation_people),
          !any(c("patient_name", "people", "serial", "all_missing", "constant") %in% names(dataset$columns)),
          dataset$columns[[code_name]]$digits == 1L)
practice <- package_ns$make_practice_data(dataset)
stopifnot(nrow(practice) == 200L, identical(names(practice), names(active)),
          identical(levels(practice$merge), levels(active$merge)),
          all(vapply(practice, function(values) sum(is.na(values)), integer(1L)) ==
                round(200L * vapply(dataset$columns, "[[", numeric(1L), "missing"))),
          !exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
limits <- range(unlist(dataset$columns$glucose$knots))
values <- profiles$glucose$choice$values
stopifnot(sum(values <= limits[[1L]]) >= 10L, sum(values >= limits[[2L]]) >= 10L,
          limits[[2L]] < 1000L,
          all(practice$glucose >= limits[[1L]] & practice$glucose <= limits[[2L]], na.rm = TRUE))

wire <- character()
request_run <- package_ns$request_run
environment(request_run) <- list2env(list(
  missing_packages = function(packages) character(),
  run_practice = function(...) list(ok = TRUE)
), parent = package_ns)
call <- package_ns$call_session_tool
environment(call) <- list2env(list(request_run = request_run), parent = package_ns)
call_tool <- function(name, arguments = NULL) {
  response <- call(name, arguments, queue, root, ai, user = text)
  wire <<- c(wire, package_ns$encode_json(list(result = response)))
  response
}
message_text <- function(result) result$content[[1L]]$text

description <- call_tool("describe_data")
stopifnot(identical(message_text(description),
                    paste(package_ns$describe_snapshot(prepared, ai), ai$practice_independent, ai$practice_rule, ai$pick_rule,
                          ai$language_rule, sep = "\n\n")))
stopifnot(nrow(package_ns$make_practice_data(list(columns = package_ns$empty_object(), rows = 200L))) == 200L)
quoted_name <- paste0(korean_name, '"\\', '); stop("literal") #')
quoted_levels <- list('"; stop("literal") #', paste0(korean_name, "\\", intToUtf8(0x1f9eaL)))
quoted <- list(list(type = "ordered", categories = quoted_levels, cum = list(.5, 1), missing = .02))
names(quoted) <- quoted_name
quoted_dataset <- dataset
quoted_dataset$columns <- c(dataset$columns, quoted)
quoted_frame <- package_ns$make_practice_data(quoted_dataset)
stopifnot(identical(tail(names(quoted_frame), 1L), quoted_name),
          identical(levels(quoted_frame[[quoted_name]]), unlist(quoted_levels)))

summary <- strrep("a", 500L)
analysis_code <- "ggplot2::ggplot(data)\nmean(data$glucose, na.rm = TRUE)"
arguments <- list(code = sub("\n", "\r\n", analysis_code, fixed = TRUE),
                  summary = summary, packages = list("survival"))
queued <- call_tool("request_run", arguments)
first_request <- package_ns$read_queue_request(queue, 1L, text)
arguments$code <- analysis_code
stopifnot(identical(message_text(queued), sprintf(ai$request_queued, 1L)),
          identical(first_request$summary, summary), identical(first_request$code, analysis_code),
          identical(first_request$packages, list("survival", "ggplot2")),
          identical(call_tool("request_run", arguments), queued),
          identical(message_text(call_tool("get_status", list(id = 1L))), sprintf(ai$request_waiting, 1L)))
arguments$summary <- paste0(summary, "x")
stopifnot(isTRUE(call_tool("request_run", arguments)$isError))
arguments$summary <- text$practice_range
arguments$code <- 'base::system("PRIVATE_CSV_PATH")'
stopifnot(isTRUE(call_tool("request_run", arguments)$isError))
package_arguments <- list(packages = list("ggplot2", "stats"))
notice <- utils::capture.output(packages <- call_tool("request_packages", package_arguments))
package_arguments$packages <- rev(package_arguments$packages)
repeated_notice <- utils::capture.output(repeated_packages <- call_tool("request_packages", package_arguments))
stopifnot(identical(message_text(packages), sprintf(ai$request_queued, 2L)),
          identical(notice, c("The AI asked to install packages. Request 2: ggplot2, stats", text$review_requests)),
          identical(repeated_packages, packages), !length(repeated_notice),
          identical(message_text(call_tool("get_status", list(id = 2L))), sprintf(ai$request_waiting, 2L)),
          isTRUE(call_tool("request_packages", list(packages = list("curl")))$isError),
          isTRUE(call_tool("describe_data", list(extra = "PRIVATE_PERSON_1"))$isError),
          isTRUE(call_tool("get_status", list(id = 999L))$isError),
          isTRUE(call_tool("get_status", list(id = "../PRIVATE_CSV_PATH"))$isError))
repeated <- jsonlite::parse_json('{"id":1,"id":1}')
stopifnot(isTRUE(call_tool("get_status", repeated)$isError))

updated <- package_ns$prepare_dataset(profiles, text = text)
package_ns$write_dataset(updated, queue, text)
old <- package_ns$read_queue_request(queue, 1L, text)
stopifnot(identical(old$dataset_id, dataset$id), !identical(old$dataset_id, updated$id),
          identical(message_text(call_tool("get_status", list(id = 1L))), sprintf(ai$request_failed, 1L)),
          identical(message_text(call_tool("get_status", list(id = 2L))), sprintf(ai$request_waiting, 2L)))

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
