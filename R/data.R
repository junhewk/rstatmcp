read_data_csv <- function(path, text) read_csv_bytes(read_file_bytes(path), text)

read_csv_bytes <- function(bytes, text) {
  raw_data <- tryCatch(suppressWarnings({
    if (identical(utils::head(bytes, 3L), as.raw(c(239, 187, 191)))) {
      bytes <- bytes[-(1:3)]
    }
    source <- rawToChar(bytes)
    Encoding(source) <- "UTF-8"
    if (!validUTF8(source)) {
      Encoding(source) <- "unknown"
      source <- iconv(source, from = "CP949", to = "UTF-8")
    }
    if (is.na(source) || as.raw(0L) %in% bytes) {
      stop("Invalid CSV encoding", call. = FALSE)
    }
    input <- textConnection(source, open = "r", encoding = "UTF-8")
    tryCatch(utils::read.csv(input, header = FALSE, colClasses = "character", fill = FALSE,
                             na.strings = NULL, encoding = "UTF-8"),
             finally = close(input))
  }), error = function(error) NULL)
  if (is.null(raw_data)) {
    stop(text$csv_unreadable, call. = FALSE)
  }
  if (nrow(raw_data) <= 30L) {
    stop(text$csv_too_small, call. = FALSE)
  }

  headings <- vapply(raw_data, function(values) values[[1L]], character(1L))
  replace <- which(is.na(headings) | !nzchar(trimws(headings)) | duplicated(headings))
  for (index in replace) {
    name <- paste0(text$column_prefix, index)
    while (name %in% headings) {
      name <- paste0(name, "_")
    }
    headings[[index]] <- name
  }
  data <- lapply(raw_data, function(values) {
    values <- values[-1L]
    values[values %in% c("", "NA")] <- NA_character_
    values
  })
  names(data) <- unname(headings)
  data
}

decimal_places <- function(values) {
  values <- tolower(trimws(values))
  mantissa <- sub("e.*$", "", values)
  fraction <- ifelse(grepl(".", mantissa, fixed = TRUE),
                     nchar(sub("^.*\\.", "", mantissa)), 0L)
  exponent <- rep.int(0L, length(values))
  scientific <- grepl("e", values, fixed = TRUE)
  exponent[scientific] <- suppressWarnings(as.integer(sub("^.*e", "", values[scientific])))
  bins <- pmax(0L, pmin(15L, fraction - exponent))
  which.max(tabulate(bins + 1L, nbins = 16L)) - 1L
}

number_range <- function(values) {
  values <- sort(values[is.finite(values)])
  quantiles <- stats::quantile(values, c(0.05, 0.95), names = FALSE)
  minimum <- values[[10L]]
  maximum <- values[[length(values) - 9L]]
  lower <- max(quantiles[[1L]], minimum)
  upper <- min(quantiles[[2L]], maximum)
  width <- upper - lower
  if (!is.finite(width) || width <= 0) {
    return(NULL)
  }
  increments <- 10^floor(log10(width)) / c(1, 2, 5, 10)
  for (inward in c(FALSE, TRUE)) {
    for (increment in increments) {
      scaled <- c(lower, upper) / increment
      rounded <- round(scaled) * increment
      if (!all(is.finite(rounded))) {
        next
      }
      if (inward && rounded[[1L]] < minimum) {
        rounded[[1L]] <- ceiling(scaled[[1L]]) * increment
      }
      if (inward && rounded[[2L]] > maximum) {
        rounded[[2L]] <- floor(scaled[[2L]]) * increment
      }
      if (rounded[[1L]] < rounded[[2L]] && rounded[[1L]] >= minimum && rounded[[2L]] <= maximum) {
        return(rounded)
      }
    }
  }
  NULL
}

category_choice <- function(values, text) {
  labels <- sort(unique(values[!is.na(values)]), method = "radix")
  counts <- tabulate(match(values, labels), nbins = length(labels))
  rare <- counts < 10L
  in_other <- rare | labels == text$other_category
  dropped <- any(rare) && sum(counts[in_other]) < 10L
  if (any(rare)) {
    values[values %in% labels[rare]] <- if (dropped) NA_character_ else text$other_category
  }
  categories <- sort(unique(values[!is.na(values)]), method = "radix")
  numbers <- suppressWarnings(as.numeric(categories))
  if (all(is.finite(numbers))) {
    categories <- categories[order(numbers, method = "radix")]
  }
  reason <- if (length(categories) < 2L) text$category_too_few else
    if (length(categories) > 30L) text$category_too_many else NULL
  list(values = values, metadata = list(type = "category", categories = as.list(categories)),
       reason = reason, dropped = dropped)
}

column_choice <- function(profile, type, text) {
  if (type == "category") {
    values <- if (profile$date) as.character(profile$numbers) else profile$values
    choice <- category_choice(values, text)
    if (profile$date) {
      choice$metadata$years <- TRUE
    }
    return(choice)
  }
  values <- profile$numbers
  observed <- !is.na(values)
  metadata <- list(type = if (profile$date) "date" else "number")
  reason <- NULL
  digits <- 0L
  if (any(!is.na(profile$values) & !observed)) {
    reason <- text$number_unavailable
  } else if (sum(observed) < 30L) {
    reason <- text$number_too_few
  } else {
    range <- number_range(values)
    if (is.null(range)) {
      reason <- text$number_no_range
    } else {
      metadata$range <- as.list(range)
      if (!profile$date) {
        digits <- decimal_places(profile$values[observed])
      }
      metadata$digits <- digits
    }
  }
  list(values = values, metadata = metadata, reason = reason)
}

private_column_name <- function(name, text) {
  words <- tolower(gsub("([a-z0-9])([A-Z])", "\\1_\\2", name))
  english <- paste0(
    "(^|[^a-z0-9])(id[0-9]*|identifier|name|phone|mobile|tel|telephone|address|addr|",
    "email|e[-_ ]?mail|notes?|memo|comments?|remarks?)([^a-z0-9]|$)",
    "|^(patientid|userid|recordid|sampleid|participantid|fullname|firstname|lastname|",
    "phonenumber|mobilenumber|emailaddress)$"
  )
  grepl(english, words, perl = TRUE) ||
    any(vapply(text$sensitive_names, grepl, logical(1L), x = name, fixed = TRUE))
}

date_years <- function(values) {
  matches <- !is.na(values) & grepl("^[0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}$", values)
  years <- rep.int(NA_real_, length(values))
  dates <- as.Date(gsub("[/.]", "-", values[matches]), format = "%Y-%m-%d")
  years[matches] <- as.numeric(format(dates, "%Y"))
  years
}

read_numbers <- function(values) {
  numbers <- suppressWarnings(as.numeric(values))
  numbers[!is.finite(numbers)] <- NA_real_
  numbers
}

inspect_column <- function(values, name, text) {
  present <- !is.na(values)
  observed <- values[present]
  years <- date_years(values)
  is_date <- length(observed) > 0L && !anyNA(years[present])
  numbers <- if (is_date) years else read_numbers(values)
  numeric <- length(observed) > 0L && all(is.finite(numbers[!is.na(values)]))
  whole <- numeric && all(numbers[!is.na(values)] == trunc(numbers[!is.na(values)]))
  distinct <- length(unique(if (numeric) numbers[!is.na(values)] else observed))
  type <- if (is_date || (numeric && !(whole && distinct <= 10L))) "number" else "category"
  profile <- list(values = values, numbers = numbers, date = is_date)
  choice <- column_choice(profile, type, text)

  reason <- if (nchar(name) > 60L) text$hidden_column_length else
    if (private_column_name(name, text)) text$hidden_name else
    if (!is_date && whole && distinct > 10L && distinct / length(observed) >= 0.9) {
      text$hidden_distinct_number
    } else if (!numeric && distinct > 20L && mean(grepl(text$hangul_names, observed, perl = TRUE)) > 0.5) {
      text$hidden_people_names
    } else if (!numeric && any(nchar(observed) > 60L)) text$hidden_long_text else
      if (!numeric && distinct > 30L) text$hidden_distinct_text else NULL
  if (!is.null(reason)) {
    choice$reason <- reason
  }
  profile$choice <- choice
  profile
}

inspect_data <- function(data, text) {
  profiles <- lapply(names(data), function(name) inspect_column(data[[name]], name, text))
  names(profiles) <- names(data)
  profiles
}

prepare_dataset <- function(profiles, id = basename(tempfile("dataset-"))) {
  choices <- lapply(profiles, "[[", "choice")
  shown <- Filter(function(choice) is.null(choice$reason), choices)
  columns <- if (length(shown)) lapply(shown, "[[", "metadata") else empty_object()
  list(id = id, columns = columns)
}

selected_frame <- function(values, columns, size) {
  for (name in names(columns)) {
    column <- columns[[name]]
    if (column$type == "category") {
      values[[name]] <- factor(values[[name]], levels = unlist(column$categories, use.names = FALSE))
    } else {
      values[[name]] <- as.numeric(values[[name]])
    }
  }
  structure(values, names = names(columns), row.names = seq_len(size), class = "data.frame")
}

reload_data <- function(path, columns, text) restore_dataset(read_data_csv(path, text), columns, text)

restore_dataset <- function(raw, columns, text) {
  missing <- setdiff(names(columns), names(raw))
  if (length(missing)) {
    stop(simpleError(sprintf(text$missing_columns, paste(clean_console(missing), collapse = ", "))))
  }
  values <- raw[names(columns)]
  for (name in names(columns)) {
    column <- columns[[name]]
    observed <- values[[name]]
    if (column$type == "date" || isTRUE(column$years)) {
      observed <- date_years(observed)
    }
    if (column$type == "category") {
      observed <- as.character(observed)
      levels <- unlist(column$categories, use.names = FALSE)
      unknown <- !is.na(observed) & !(observed %in% levels)
      observed[unknown] <- if (text$other_category %in% levels) text$other_category else NA_character_
    } else {
      observed <- read_numbers(observed)
    }
    values[[name]] <- observed
  }
  selected_frame(values, columns, length(raw[[1L]]))
}

display_label <- function(value, quoted = FALSE) {
  encoded <- enc2utf8(encode_json(value))
  points <- utf8ToInt(encoded)
  controls <- (points >= 0x7fL & points <= 0x9fL) | points %in% c(0x2028L, 0x2029L)
  if (any(controls)) {
    characters <- intToUtf8(points, multiple = TRUE)
    characters[controls] <- sprintf("\\u%04x", points[controls])
    encoded <- paste0(characters, collapse = "")
  }
  if (quoted) encoded else substr(encoded, 2L, nchar(encoded) - 1L)
}

describe_snapshot <- function(snapshot, text) {
  columns <- snapshot$columns
  if (!length(columns)) {
    return(text$no_shown_columns)
  }
  descriptions <- vapply(names(columns), function(name) {
    column <- columns[[name]]
    heading <- paste0(display_label(name), ": ", text$types[[column$type]])
    if (column$type == "category") {
      labels <- vapply(column$categories, display_label, character(1L), quoted = TRUE)
      paste(heading, paste(labels, collapse = ", "))
    } else {
      bounds <- format(unlist(column$range, use.names = FALSE), trim = TRUE, digits = 15L,
                       scientific = FALSE, decimal.mark = ".")
      paste0(heading, ", ", text$practice_range, " ", paste(bounds, collapse = "~"))
    }
  }, character(1L))
  paste(descriptions, collapse = "\n")
}

pad_display <- function(values) {
  widths <- nchar(values, type = "width")
  paste0(values, strrep(" ", max(widths) - widths))
}

show_choices <- function(profiles, text) {
  choices <- lapply(profiles, "[[", "choice")
  labels <- vapply(names(profiles), display_label, character(1L))
  hidden <- vapply(choices, function(choice) !is.null(choice$reason), logical(1L))
  status <- paste0("[", ifelse(hidden, text$column_hidden, text$column_shown), "]")
  types <- vapply(choices, function(choice) text$types[[choice$metadata$type]], character(1L))
  lines <- paste(format(seq_along(profiles), width = 2L), pad_display(status),
                 pad_display(labels), pad_display(types), sep = "  ")
  for (index in seq_along(profiles)) {
    choice <- choices[[index]]
    line <- lines[[index]]
    if (hidden[[index]]) {
      line <- paste0(line, "  (", choice$reason, ")")
    }
    cat(trimws(line, which = "right"), "\n", sep = "")
    if (isTRUE(choice$dropped)) {
      cat(sprintf(text$rare_missing, labels[[index]]), "\n")
    }
  }
}

warn_data_location <- function(path, text, platform = desktop_platform(text),
                               home = os_home(list(platform = platform, text = text)),
                               codex = Sys.getenv("CODEX_HOME")) {
  cat(text$file_access_notice, "\n", sep = "")
  connected <- tryCatch(suppressWarnings({
    if (!nzchar(codex)) codex <- file.path(home, ".codex")
    config <- file.path(codex, "config.toml")
    if (!file.exists(config)) return(invisible(NULL))
    headings <- readLines(config, encoding = "UTF-8", warn = FALSE)
    pattern <- '^\\s*\\[\\s*projects\\s*\\.\\s*("(?:[^"\\\\]|\\\\.)*")\\s*\\]\\s*(?:#.*)?$'
    matches <- regmatches(headings, regexec(pattern, headings, perl = TRUE))
    chosen <- normalize_directory(path)
    selected <- if (platform == "win32") chartr("\\", "/", path) else path
    any(vapply(Filter(length, matches), function(match) {
      # Extract just the quoted key, including TOML's Unicode escapes.
      project <- tryCatch(parse(text = match[[2L]], keep.source = FALSE, encoding = "UTF-8")[[1L]],
                          error = function(error) NULL)
      if (!is_json_string(project) || !dir.exists(project)) return(FALSE)
      root <- normalize_directory(project)
      lexical <- if (platform == "win32") chartr("\\", "/", project) else project
      !is.null(home_relative(chosen, root, platform)) ||
        !is.null(home_relative(selected, lexical, platform))
    }, logical(1L)))
  }), error = function(error) FALSE)
  if (connected) cat(text$connected_folder, "\n", sep = "")
}

choose_columns <- function(profiles, id, text) {
  repeat {
    show_choices(profiles, text)
    answer <- trimws(readline(text$choose_column))
    if (nzchar(answer)) {
      index <- suppressWarnings(as.integer(answer))
      if (!grepl("^[0-9]+$", answer) || is.na(index) || index < 1L || index > length(profiles)) {
        cat(text$invalid_column, "\n")
        next
      }
      choice <- utils::menu(c(text$show_number, text$show_category, text$hide_column),
                            title = display_label(names(profiles)[[index]]))
      if (choice == 3L) {
        profiles[[index]]$choice$reason <- text$hidden_user
      } else if (choice > 0L && nchar(names(profiles)[[index]]) <= 60L) {
        type <- c("number", "category")[[choice]]
        profiles[[index]]$choice <- column_choice(profiles[[index]], type, text)
      }
      next
    }

    snapshot <- prepare_dataset(profiles, id)
    cat(describe_snapshot(snapshot, text), "\n", sep = "")
    cat(text$practice_preview, "\n")
    print(practice_data(snapshot$columns)[1:3, , drop = FALSE], row.names = FALSE)
    action <- utils::menu(c(text$save_data, text$choose_again, text$cancel_data))
    if (action == 2L) {
      next
    }
    return(if (action == 1L) snapshot else NULL)
  }
}

add_data_file <- function(queue, text, choose_file = file.choose, ask = openssl::askpass,
                          confirm = confirm_review, select = choose_columns) {
  on.exit({
    rm(list = intersect(c("bytes", "password", "checked", "profiles"), ls()), envir = environment())
    invisible(gc())
  })
  path <- tryCatch(suppressWarnings(choose_file()), error = function(error) NULL)
  if (is.null(path)) return(invisible(NULL))
  warn_data_location(path, text)
  cat(text$vault_reason, "\n", sep = "")
  previous_id <- read_dataset(queue, text)$id
  replacing <- file.exists(vault_path(queue))
  if (replacing && !isTRUE(confirm(text$vault_replace, text))) return(invisible(NULL))
  password <- new_vault_password(text, ask)
  if (is.null(password)) return(invisible(NULL))

  bytes <- tryCatch(suppressWarnings(read_file_bytes(path)), error = function(error) stop(simpleError(text$csv_unreadable)))
  id <- basename(tempfile("dataset-"))
  stage <- tempfile("rstatmcp-vault-")
  on.exit(unlink(stage, expand = FALSE), add = TRUE)
  encrypted <- tryCatch(encrypt_vault(bytes, basename(path), id, password, text),
                        error = function(error) vault_error(text))
  write_atomic(stage, encrypted, text, mode = private_file_mode())
  encrypted <- read_file_bytes(stage)
  checked <- decrypt_vault(vault_parts(encrypted, id, text), password, text)
  if (!identical(checked$bytes, bytes) || !identical(checked$name, enc2utf8(basename(path)))) vault_error(text)
  rm(checked, password)
  profiles <- inspect_data(read_csv_bytes(bytes, text), text)
  rm(bytes)
  dataset <- select(profiles, id, text)
  if (is.null(dataset)) return(invisible(NULL))
  rm(profiles)
  if (!identical(dataset$id, id)) stop(simpleError(text$dataset_changed))
  save_vault(queue, encrypted, dataset, previous_id, replacing, text)
  invisible(gc())
  cat(text$vault_done, "\n", sep = "")
  invisible(NULL)
}

add_data <- function() {
  text <- install_text()
  if (!interactive()) stop(text$data_interactive, call. = FALSE)
  resume <- pause_listener()
  on.exit(resume())
  add_data_file(queue_directory(), text)
}
