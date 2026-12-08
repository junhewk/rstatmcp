library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()
stopifnot(length(formals(add_data)) == 0L)
number_range <- package_ns$number_range
stopifnot(identical(number_range(rep(42:58, each = 10L)), c(45, 55)),
          identical(number_range(seq(1, 2.2, length.out = 120L)), c(1.5, 2)))
skewed <- c(rep(80, 12), rep(84, 24), rep(100, 150), rep(127, 43), rep(130, 10), 9000)
stopifnot(identical(number_range(skewed), c(80, 130)),
          identical(number_range(skewed[-which(skewed == 130)[1:2]]), c(80, 120)))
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
  problem <- tryCatch(package_ns$inspect_data_file(bad, text), error = identity)
  stopifnot(inherits(problem, "error"),
            !grepl("PRIVATE_CSV_PATH", conditionMessage(problem), fixed = TRUE))
}
stopifnot(!dir.exists(queue))

profiles <- package_ns$inspect_data_file(path, text)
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
stopifnot(identical(seed, .Random.seed), !dir.exists(queue))
rm(".Random.seed", envir = .GlobalEnv)
invisible(package_ns$prepare_dataset(profiles))
stopifnot(!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
package_ns$save_dataset(path, prepared, queue, text)
active <- package_ns$.data_session$current
stopifnot(identical(active$path, path), identical(active$data$arm, profiles$arm$choice$values))

dataset <- package_ns$read_dataset(queue, text)
stopifnot(setequal(names(dataset), c("id", "columns", "practice")),
          !any(c("patient_name", "people", "serial", "all_missing", "constant") %in% names(dataset$columns)),
          length(dataset$practice) == 200L)
practice <- package_ns$practice_data(dataset$practice, dataset$columns)
stopifnot(all(vapply(practice, function(values) sum(is.na(values)) == 4L, logical(1L))))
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
  response <- package_ns$handle_mcp_line(bytes, text, list(name = "rstatmcp"), queue)
  wire <<- c(wire, package_ns$wire_json(response))
  stopifnot(is.null(response$error))
  response$result
}
message_text <- function(result) result$content[[1L]]$text

description <- call_tool("describe_data")
stopifnot(identical(message_text(description), package_ns$describe_snapshot(prepared$snapshot, text)))
preview <- message_text(call_tool("preview_fake"))
stopifnot(startsWith(preview, text$practice_only),
          length(jsonlite::parse_json(substring(preview, nchar(text$practice_only) + 2L))) == 5L)
spec <- list(analysis = list(type = "mean_sd", column = code_name))
practice_result <- call_tool("try_analysis", list(spec = spec))
stopifnot(!isTRUE(practice_result$isError), startsWith(message_text(practice_result), text$practice_only))
encoded_spec <- package_ns$encode_json(spec)
reason <- strrep(text$column_prefix, 500L)
queued <- call_tool("request_analysis", list(spec = encoded_spec, reason = reason))
first_request <- package_ns$read_queue_request(queue, 1L, text)
stopifnot(identical(call_tool("try_analysis", list(spec = encoded_spec)), practice_result),
          identical(message_text(queued), sprintf(text$request_queued, 1L)),
          identical(first_request$reason, reason),
          isTRUE(call_tool("request_analysis", list(spec = spec, reason = paste0(reason, "x")))$isError),
          isTRUE(call_tool("try_analysis", list(spec = "{PRIVATE_CSV_PATH"))$isError))
duplicate <- list(filter = list(), analysis = list(column = code_name, type = "mean_sd"))
stopifnot(identical(call_tool("request_analysis", list(spec = duplicate, reason = "Second call")), queued),
          identical(message_text(call_tool("get_result", list(id = 1L))), sprintf(text$request_waiting, 1L)))

recode <- list(
  derive = list(list(name = "chosen", type = "recode", column = "arm",
                     groups = list(z_first = list("B"), a_second = list("A")))),
  analysis = list(type = "linear", outcome = "glucose", predictors = list("chosen"))
)
ordered <- call_tool("request_analysis", list(spec = recode, reason = "First reference"))
stored <- package_ns$read_queue_request(queue, 2L, text)
stopifnot(identical(message_text(ordered), sprintf(text$request_queued, 2L)),
          identical(names(stored$spec$derive[[1L]]$groups), c("z_first", "a_second")))
reordered_fields <- list(analysis = rev(recode$analysis), derive = lapply(recode$derive, rev))
stopifnot(identical(call_tool("request_analysis", list(spec = reordered_fields, reason = "Same reference")),
                    ordered))
recode$derive[[1L]]$groups <- rev(recode$derive[[1L]]$groups)
opposite <- call_tool("request_analysis", list(spec = recode, reason = "Second reference"))
stopifnot(identical(message_text(opposite), sprintf(text$request_queued, 3L)))

bad_spec <- list(filter = list(list(column = "arm", op = "==", value = "PRIVATE_SMALL_LABEL")),
                 analysis = list(type = "mean_sd", column = "glucose"))
stopifnot(isTRUE(call_tool("try_analysis", list(spec = bad_spec))$isError),
          isTRUE(call_tool("request_analysis", list(spec = bad_spec, reason = "invalid"))$isError),
          isTRUE(call_tool("describe_data", list(extra = "PRIVATE_PERSON_1"))$isError),
          isTRUE(call_tool("preview_fake", list(extra = "PRIVATE_CSV_PATH"))$isError),
          isTRUE(call_tool("get_result", list(id = 999L))$isError),
          isTRUE(call_tool("get_result", list(id = "../PRIVATE_CSV_PATH"))$isError))
repeated_field <- paste0(
  '{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"try_analysis",',
  '"arguments":{"spec":{"analysis":{"type":"mean_sd","column":"glucose","column":"glucose"}}}}}'
)
repeated_reply <- package_ns$handle_mcp_line(charToRaw(repeated_field), text, list(name = "rstatmcp"), queue)
stopifnot(isTRUE(repeated_reply$result$isError))
wire <- c(wire, package_ns$wire_json(repeated_reply))
constant_spec <- list(derive = list(list(name = "constant_number", type = "arithmetic", op = "-",
                                       left = 2L, right = 1L)),
                      analysis = list(type = "t_test", column = "constant_number", group = "arm"))
base_error <- tryCatch(package_ns$run_analysis(practice, constant_spec, dataset$columns, text),
                       error = identity)
failed <- call_tool("try_analysis", list(spec = constant_spec))
stopifnot(inherits(base_error, "error"), isTRUE(failed$isError),
          identical(message_text(failed), conditionMessage(base_error)))

updated <- package_ns$prepare_dataset(profiles)
package_ns$save_dataset(path, updated, queue, text)
old <- package_ns$read_queue_request(queue, 1L, text)
stopifnot(identical(old$dataset_id, dataset$id), !identical(old$dataset_id, updated$snapshot$id),
          identical(message_text(call_tool("get_result", list(id = 1L))), sprintf(text$request_obsolete, 1L)))

files <- list.files(queue, all.files = TRUE, recursive = TRUE, full.names = TRUE)
messages <- c(wire, vapply(files, package_ns$read_json_text, character(1L)))
for (marker in c("PRIVATE_PERSON_", "PRIVATE_SMALL_LABEL", "PRIVATE_SMALL_OTHER", "PRIVATE_LONG_TEXT", "9876543212345",
                "PRIVATE_CSV_PATH", "patient_name")) {
  stopifnot(!any(grepl(marker, messages, fixed = TRUE, useBytes = TRUE)))
}
