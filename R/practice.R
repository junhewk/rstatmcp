practice_marker <- ".rstatmcp_practice_data"

practice_data <- function(columns) {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
  kind <- RNGkind()
  on.exit({
    suppressWarnings(do.call(RNGkind, as.list(kind)))
    if (had_seed) {
      assign(".Random.seed", seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  })
  set.seed(2026L, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")

  data <- data.frame(row.names = seq_len(200L))
  for (name in names(columns)) {
    column <- columns[[name]]
    if (column$type == "category") {
      levels <- unlist(column$categories, use.names = FALSE)
      drawn <- factor(sample(levels, 200L, replace = TRUE), levels = levels)
    } else {
      lower <- column$range[[1L]]
      upper <- column$range[[2L]]
      digits <- if (is.null(column$digits)) 0L else column$digits
      drawn <- round(stats::runif(200L, lower, upper), digits)
      drawn <- pmin(upper, pmax(lower, drawn))
    }
    drawn[sample.int(200L, 4L)] <- NA
    data[[name]] <- drawn
  }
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
  root <- file.path(results_directory(home), text$practice_folder)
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

practice_console <- function(code, title, folder, text, deadline) {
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
  output <- file("output.txt", open = "wt", encoding = "UTF-8")
  on.exit(suspendInterrupts({
    restore_practice_sinks(depth, messages)
    close(output)
  }), add = TRUE)
  sink(output, split = TRUE)
  cat(sprintf(text$practice_heading, folder$number, title), "\n", sep = "")

  with_practice_plots(folder$path, text, {
    result <- tryCatch(withCallingHandlers({
      elapsed <- min(45, deadline - as.numeric(Sys.time()) - 1)
      if (elapsed <= 0) stop(simpleError(text$session_busy))
      setTimeLimit(elapsed = elapsed, transient = TRUE)
      expressions <- tryCatch({
        check_code(code, text, require_data = FALSE)
        parse(text = code, keep.source = TRUE, encoding = "UTF-8")
      }, error = identity)
      if (inherits(expressions, "error")) {
        cat(paste0("> ", strsplit(code, "\n", fixed = TRUE)[[1L]], "\n"), sep = "")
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
      cat(gettext("Warning"), ": ", conditionMessage(warning), "\n", sep = "")
      tryInvokeRestart("muffleWarning")
    }), error = function(error) {
      list(ok = FALSE, message = paste0(gettext("Error"), ": ", conditionMessage(error)))
    }, interrupt = function(error) {
      list(ok = FALSE, message = text$practice_interrupted)
    }, finally = setTimeLimit(cpu = Inf, elapsed = Inf))
    restore_practice_sinks(depth + 1L, messages)
    if (!result$ok) cat(result$message, "\n", sep = "")
    utils::flush.console()
    result
  })
}

run_live_practice <- function(code, title, dataset, home, text, deadline, state = .live_state) {
  if (!exists("data", envir = .GlobalEnv, inherits = FALSE) || !identical(state$dataset_id, dataset$id)) {
    assign("data", practice_data(dataset$columns), envir = .GlobalEnv)
    state$dataset_id <- dataset$id
  }
  folder <- create_practice_folder(title, home, text)
  on.exit(suspendInterrupts(write_atomic(file.path(folder$path, "practice.R"),
                                        charToRaw(enc2utf8(code)), text)))
  result <- practice_console(code, title, folder, text, deadline)
  result$number <- folder$number
  result$output <- read_worker_output(folder$path, text)
  if (!result$ok && !grepl(result$message, result$output, fixed = TRUE)) {
    result$output <- paste(result$output, substr(result$message, 1L, 20000L), sep = "\n")
  }
  result$figures <- practice_figures(folder$path, result$plots)
  result
}
