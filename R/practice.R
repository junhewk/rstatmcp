practice_marker <- ".rstatmcp_practice_data"

#' Generate practice data for the current R session
#'
#' Recreates the invented practice data for the dataset saved with
#' [add_data()] in this R session.
#'
#' @details
#' The generator draws invented people from rounded summaries. It
#' approximates pairwise relationships learned from the exploration half. If
#' either half has fewer than 100 people, it draws columns independently.
#' When person numbers are shown, columns marked as fixed per person have one
#' value per person and are missing for whole people. The model also
#' approximates how alike one person's rows are in numeric, binary, ordinal,
#' and date columns. R's random-number generator state stays unchanged. The
#' original CSV file and the encrypted copy stay closed.
#'
#' Save a dataset with [add_data()] before calling this function. The
#' listener runs `data <- rstatmcp::practice_data()` when it needs to prepare
#' `data` for a practice call.
#'
#' @return A data frame with one column for each selected column, or no
#'   columns when none are selected. The number of rows is the size of the
#'   exploration half rounded to two significant digits, capped at 2000.
#'   Independent practice uses 200 rows. Binary, ordinal, and nominal columns
#'   are factors, date columns are `Date` vectors, and text columns contain
#'   fixed example sentences. Person numbers are grouped integers, and the
#'   number of rows per person follows rounded shares from the real data.
#'   Other columns have rounded missing shares of at least two percent.
#' @seealso [add_data()], [review()].
#' @export
#' @examples
#' if (interactive()) {
#'   add_data()
#'   head(practice_data())
#' }
practice_data <- function() {
  text <- user_text()
  dataset <- read_dataset(queue_directory(), text)
  if (is.null(dataset)) stop(simpleError(text$practice_no_dataset))
  make_practice_data(dataset)
}

# Give each invented person a number of rows drawn from the real shares.
practice_people <- function(column, size, uniform) {
  counts <- unlist(column$row_counts, use.names = FALSE)
  rows <- if (length(counts) == 1L) {
    rep.int(counts, ceiling(size / counts))
  } else {
    shares <- cumsum(unlist(column$row_shares, use.names = FALSE))
    position <- findInterval(uniform(ceiling(size / min(counts))) * shares[[length(shares)]], shares)
    counts[pmin(position + 1L, length(counts))]
  }
  rep(seq_along(rows), rows)[seq_len(size)]
}

make_practice_data <- function(dataset) {
  # Use a local Park-Miller generator. Practice never changes R's RNG or .Random.seed.
  seed <- 2026
  uniform <- function(size) {
    values <- numeric(size)
    for (index in seq_len(size)) {
      seed <<- (16807 * seed) %% 2147483647
      values[[index]] <- seed / 2147483647
    }
    values
  }
  size <- dataset$rows
  columns <- dataset$columns
  margins <- model_margins(columns)
  person <- person_column(columns)
  people <- if (length(person)) practice_people(columns[[person]], size, uniform)
  drawn <- draw_model(dataset$model, margins, size, uniform, people)
  names(drawn) <- names(margins)
  data <- data.frame(row.names = seq_len(size))
  first_date <- NULL
  examples <- if (any(vapply(columns, function(column) column$type == "text", logical(1L)))) {
    unlist(user_text(dataset$language)$practice_examples, use.names = FALSE)
  }
  column_order <- names(columns)
  anchor <- dataset$date_anchor
  if (!is.null(anchor)) column_order <- c(anchor, setdiff(column_order, anchor))
  for (name in column_order) {
    column <- columns[[name]]
    type <- column$type
    if (type == "person") {
      data[[name]] <- people
      next
    }
    values <- drawn[[name]]
    interval <- type == "date" && !is.null(first_date) && !is.null(dataset$confirmation_people)
    if (type %in% c("ordered", "unordered")) {
      levels <- unlist(column$categories, use.names = FALSE)
      values <- factor(levels[values], levels = levels)
    } else if (type == "text") {
      values <- examples[1L + floor(length(examples) * uniform(size))]
    } else if (type == "date") {
      if (is.null(values)) values <- rep.int(NA_real_, size)
      values <- as.Date(values, origin = "1970-01-01")
    }
    if (isTRUE(column$fixed)) {
      available <- unique(people[!is.na(values)])
      missing <- round(length(available) * column$missing)
      absent <- available[order(uniform(length(available)))][seq_len(missing)]
      values[people %in% absent] <- NA
    } else {
      missing <- max(0L, round(size * column$missing) - sum(is.na(values)))
      available <- which(!is.na(values))
      values[available[order(uniform(length(available)))][seq_len(missing)]] <- NA
    }
    if (interval) values <- values + as.numeric(first_date)
    data[[name]] <- values
    if (type == "date" && is.null(first_date)) first_date <- values
  }
  if (!is.null(anchor)) data <- data[names(columns)]
  data
}

check_practice_title <- function(title, text) {
  if (!is_json_string(title) || !identical(title, clean_console(title))) {
    argument_error("title", text)
  }
  title <- trimws(title, whitespace = "[\\h\\v]")
  if (!nzchar(title) || nchar(title) > 60L) argument_error("title", text)
  title
}

practice_folder_name <- function(number, title) {
  prefix <- sprintf("%02d_", number)
  safe <- gsub('[/\\\\:*?"<>|]', "_", enc2utf8(title), perl = TRUE)
  budget <- 255L - nchar(prefix, type = "bytes")
  while (nchar(safe, type = "bytes") > budget) {
    safe <- substr(safe, 1L, nchar(safe) - 1L)
  }
  paste0(prefix, gsub("^\\.+|\\.+$", "_", safe))
}

practice_numbers <- function(root, pattern) {
  entries <- list.files(root, pattern = pattern, all.files = TRUE)
  suppressWarnings(as.integer(sub("^\\.?([0-9]+).*", "\\1", entries)))
}

reserve_practice_folder <- function(root, text) {
  for (attempt in seq_len(20L)) {
    highest <- max(c(0L, practice_numbers(root, "^([0-9]+_|\\.[0-9]+$)")), na.rm = TRUE)
    if (highest >= .Machine$integer.max) break
    number <- highest + 1L
    staging <- file.path(root, sprintf(".%02d", number))
    if (!dir.create(staging, mode = "0700", showWarnings = FALSE)) next

    # A different server may have published this number since the first listing.
    if (!number %in% practice_numbers(root, "^[0-9]+_")) {
      return(list(number = number, path = staging))
    }
    unlink(staging, recursive = TRUE, expand = FALSE)
  }
  stop(simpleError(text$practice_save_failed))
}

create_practice_folder <- function(title, home, text) {
  root <- file.path(results_directory(home), "practice")
  ensure_directory(root, text)
  reserved <- reserve_practice_folder(root, text)
  on.exit(unlink(reserved$path, recursive = TRUE, expand = FALSE))
  folder <- practice_folder_name(reserved$number, title)
  destination <- file.path(root, folder)
  if (file.exists(destination) || !file.rename(reserved$path, destination)) {
    stop(simpleError(text$practice_save_failed))
  }
  list(number = reserved$number, path = destination)
}

read_practice_png <- function(path, remaining) {
  if (!worker_file(path)) return(NULL)
  size <- file.size(path)
  signature <- as.raw(c(137L, 80L, 78L, 71L, 13L, 10L, 26L, 10L))
  if (is.na(size) || size < length(signature)) return(NULL)
  input <- file(path, open = "rb", raw = TRUE)
  on.exit(close(input))
  if (!identical(readBin(input, "raw", n = length(signature)), signature)) return(NULL)
  # Count valid PNG signatures that exceed the budget without reading their bodies.
  if (4 * ceiling(size / 3) > remaining) return(FALSE)
  bytes <- c(signature, readBin(input, "raw", n = size - length(signature)))
  if (length(bytes) == size) {
    list(type = "image", data = gsub("[\r\n]", "", jsonlite::base64_enc(bytes)), mimeType = "image/png")
  }
}

practice_figures <- function(output, files) {
  items <- list()
  omitted <- 0L
  remaining <- 700000L
  for (relative in files[grepl("\\.png$", files, ignore.case = TRUE)]) {
    budget <- if (length(items) >= 4L) 0L else remaining
    figure <- tryCatch(suppressWarnings(read_practice_png(file.path(output, relative), budget)),
                       error = function(error) NULL)
    if (identical(figure, FALSE)) {
      omitted <- omitted + 1L
    } else if (!is.null(figure)) {
      items[[length(items) + 1L]] <- figure
      remaining <- remaining - nchar(figure$data, type = "bytes")
    }
  }
  list(items = items, omitted = omitted)
}

restore_practice_sinks <- function(depth, messages) {
  while (sink.number() > depth) sink()
  if (sink.number(type = "message") != messages) {
    sink(type = "message")
    if (messages != 2L) sink(getConnection(messages), type = "message")
  }
}

write_practice_line <- function(value) {
  if (Sys.getlocale("LC_CTYPE") %in% c("C", "POSIX")) {
    writeLines(enc2utf8(value), useBytes = TRUE)
  } else {
    writeLines(value)
  }
}

practice_console <- function(code, title, folder, dataset, text, ai, deadline, state) {
  previous_directory <- getwd()
  previous_options <- options()
  on.exit(suspendInterrupts({
    options(previous_options)
    added <- setdiff(names(options()), names(previous_options))
    options(stats::setNames(rep(list(NULL), length(added)), added))
    setwd(previous_directory)
  }))
  setwd(folder$path)
  depth <- sink.number()
  messages <- sink.number(type = "message")
  # In the C locale, write UTF-8 package messages through the sink without
  # trying to convert those bytes from the native ASCII encoding.
  encoding <- if (Sys.getlocale("LC_CTYPE") %in% c("C", "POSIX")) "" else "UTF-8"
  output <- file("output.txt", open = "wt", encoding = encoding)
  on.exit(suspendInterrupts({
    restore_practice_sinks(depth, messages)
    close(output)
  }), add = TRUE)
  sink(output, split = TRUE)
  write_practice_line(sprintf(text$practice_heading, folder$number, title))

  initialize <- !exists("data", envir = .GlobalEnv, inherits = FALSE) || !identical(state$dataset_id, dataset$id)
  korean_font <- needs_korean_font(
    code, if (initialize) dataset$columns else get("data", envir = .GlobalEnv, inherits = FALSE),
    attr(text, "language")
  )
  reply_problem <- NULL
  result <- with_practice_plots(folder$path, text, korean_font, {
    result <- tryCatch(withCallingHandlers({
      elapsed <- min(45, deadline - as.numeric(Sys.time()) - 1)
      if (elapsed <= 0) {
        reply_problem <- ai$session_busy
        stop(simpleError(text$session_busy))
      }
      setTimeLimit(elapsed = elapsed, transient = TRUE)
      if (initialize) {
        cat("> data <- rstatmcp::practice_data()\n")
        eval(quote(data <- rstatmcp::practice_data()), envir = .GlobalEnv)
        state$dataset_id <- dataset$id
      }
      expressions <- tryCatch({
        check_code(code, text, require_data = FALSE)
        parse(text = code, keep.source = TRUE, encoding = "UTF-8")
      }, error = identity)
      if (inherits(expressions, "error")) {
        cat(paste0("> ", strsplit(code, "\n", fixed = TRUE)[[1L]], "\n"), sep = "")
        reply_problem <- tryCatch({
          check_code(code, ai, require_data = FALSE)
          conditionMessage(expressions)
        }, error = conditionMessage)
        stop(expressions)
      }
      source(exprs = expressions, local = .GlobalEnv, echo = TRUE, print.eval = TRUE,
             spaced = FALSE, verbose = FALSE, prompt.echo = "> ", continue.echo = "+ ",
             max.deparse.length = 100000L)
      list(ok = TRUE)
    }, message = function(message) {
      cat(conditionMessage(message), sep = "")
      tryInvokeRestart("muffleMessage")
    }, warning = function(warning) {
      write_practice_line(paste0(text$warning_prefix, conditionMessage(warning)))
      tryInvokeRestart("muffleWarning")
    }), error = function(error) {
      message <- conditionMessage(error)
      list(ok = FALSE, message = paste0(text$error_prefix, message),
           reply = paste0(ai$error_prefix, if (is.null(reply_problem)) message else reply_problem))
    }, interrupt = function(error) {
      list(ok = FALSE, message = text$practice_interrupted, reply = ai$practice_interrupted)
    }, finally = setTimeLimit(cpu = Inf, elapsed = Inf))
    restore_practice_sinks(depth + 1L, messages)
    result
  })
  if (!result$ok) write_practice_line(result$message)
  utils::flush.console()
  result
}

practice_transcript <- function(output, result, number, title, user, ai) {
  heading <- sprintf(user$practice_heading, number, title)
  if (startsWith(output, heading)) {
    output <- paste0(sprintf(ai$practice_heading, number, title), substring(output, nchar(heading) + 1L))
  }
  if (!identical(user$warning_prefix, ai$warning_prefix)) {
    output <- gsub(paste0("(?m)^", user$warning_prefix), ai$warning_prefix, output, perl = TRUE)
  }
  if (!identical(user$plot_copy_failed, ai$plot_copy_failed)) {
    output <- gsub(user$plot_copy_failed, ai$plot_copy_failed, output, fixed = TRUE)
  }
  if (!result$ok) {
    ending <- paste0(result$message, "\n")
    if (endsWith(output, ending)) {
      output <- substr(output, 1L, nchar(output) - nchar(ending))
    }
    if (nzchar(output) && !endsWith(output, "\n")) output <- paste0(output, "\n")
    output <- paste0(output, substr(result$reply, 1L, 20000L), "\n")
  }
  output
}

run_live_practice <- function(code, title, dataset, home, text, user, deadline, state = .live_state) {
  folder <- create_practice_folder(title, home, text)
  on.exit(suspendInterrupts(write_atomic(file.path(folder$path, "practice.R"),
                                        charToRaw(enc2utf8(code)), text)))
  result <- practice_console(code, title, folder, dataset, user, text, deadline, state)
  result$number <- folder$number
  result$output <- practice_transcript(read_worker_output(folder$path, text), result, folder$number,
                                       title, user, text)
  result$figures <- practice_figures(folder$path, result$plots)
  result
}
