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

practice_snippet <- function(columns) {
  assignments <- vapply(names(columns), function(name) {
    column <- columns[[name]]
    if (column$type == "category") {
      levels <- paste0("c(", paste(vapply(column$categories, r_value, character(1L)), collapse = ", "), ")")
      draw <- sprintf("factor(sample(%s, 200L, replace = TRUE), levels = %s)", levels, levels)
    } else {
      lower <- r_value(column$range[[1L]])
      upper <- r_value(column$range[[2L]])
      digits <- if (is.null(column$digits)) "0L" else r_value(column$digits)
      draw <- sprintf("pmin(%s, pmax(%s, round(stats::runif(200L, %s, %s), %s)))",
                      upper, lower, lower, upper, digits)
    }
    sprintf("  %s[[%s]] <- replace(%s, sample.int(200L, 4L), NA)", practice_marker, r_value(name), draw)
  }, character(1L))
  paste(c("data <- local({",
          paste0("  ", practice_marker, " <- data.frame(row.names = seq_len(200L))"),
          '  set.seed(2026L, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")',
          assignments, paste0("  ", practice_marker), "})"), collapse = "\n")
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

save_practice_files <- function(output, files, code, title, home, text) {
  root <- file.path(results_directory(home), text$practice_folder)
  ensure_directory(root, text)
  reserved <- reserve_practice_folder(root, text)
  on.exit(unlink(reserved$path, recursive = TRUE, expand = FALSE))
  staging <- file.path(reserved$path, "files")
  ensure_directory(staging, text)

  for (relative in files) {
    source <- file.path(output, relative)
    if (!worker_file(source)) next
    target <- file.path(staging, relative)
    ensure_directory(dirname(target), text)
    if (!file.copy(source, target, copy.mode = FALSE)) {
      stop(simpleError(text$practice_save_failed))
    }
  }
  script <- file.path(staging, "practice.R")
  suffix <- 2L
  while (file.exists(script)) {
    script <- file.path(staging, sprintf("practice-%d.R", suffix))
    suffix <- suffix + 1L
  }
  write_atomic(script, charToRaw(enc2utf8(code)), text)

  folder <- practice_folder_name(reserved$number, title)
  destination <- file.path(root, folder)
  if (file.exists(destination) || !file.rename(staging, destination)) {
    stop(simpleError(text$practice_save_failed))
  }
  list(number = reserved$number, path = file.path(results_directory("~"), text$practice_folder, folder))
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
