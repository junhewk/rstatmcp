.data_session <- new.env(parent = emptyenv())

read_data_csv <- function(path, text) {
  raw_data <- tryCatch(suppressWarnings({
    bytes <- read_file_bytes(path)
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
  step <- 10^floor(log10(width))
  for (increment in step / c(1, 2, 5, 10)) {
    scaled <- c(lower, upper) / increment
    rounded <- round(scaled) * increment
    if (!all(is.finite(rounded))) {
      next
    }
    if (rounded[[1L]] < minimum) {
      rounded[[1L]] <- ceiling(scaled[[1L]]) * increment
    }
    if (rounded[[2L]] > maximum) {
      rounded[[2L]] <- floor(scaled[[2L]]) * increment
    }
    if (rounded[[1L]] < rounded[[2L]] && rounded[[1L]] >= minimum && rounded[[2L]] <= maximum) {
      return(rounded)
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
    return(category_choice(values, text))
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
    }
  }
  list(values = values, metadata = metadata, digits = digits, reason = reason)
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

inspect_column <- function(values, name, text) {
  observed <- values[!is.na(values)]
  dates <- NULL
  if (length(observed) && all(grepl("^[0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}$", observed))) {
    dates <- as.Date(gsub("[/.]", "-", observed), format = "%Y-%m-%d")
  }
  is_date <- length(dates) > 0L && !anyNA(dates)
  numbers <- rep.int(NA_real_, length(values))
  numbers[!is.na(values)] <- if (is_date) as.numeric(format(dates, "%Y")) else
    suppressWarnings(as.numeric(observed))
  numbers[!is.finite(numbers)] <- NA_real_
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

inspect_data_file <- function(path, text) {
  data <- read_data_csv(path, text)
  profiles <- lapply(names(data), function(name) inspect_column(data[[name]], name, text))
  names(profiles) <- names(data)
  profiles
}

practice_rows <- function(choices) {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) {
    seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  }
  on.exit({
    if (had_seed) {
      assign(".Random.seed", seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  })

  columns <- lapply(choices, function(choice) {
    metadata <- choice$metadata
    if (metadata$type == "category") {
      levels <- unlist(metadata$categories, use.names = FALSE)
      values <- sample(levels, 200L, replace = TRUE)
    } else {
      lower <- metadata$range[[1L]]
      upper <- metadata$range[[2L]]
      values <- round(stats::runif(200L, lower, upper), choice$digits)
      values <- pmin(upper, pmax(lower, values))
    }
    values[sample.int(200L, 4L)] <- NA
    values
  })
  lapply(seq_len(200L), function(index) {
    if (length(columns)) lapply(columns, "[[", index) else empty_object()
  })
}

prepare_dataset <- function(profiles) {
  choices <- lapply(profiles, "[[", "choice")
  shown <- Filter(function(choice) is.null(choice$reason), choices)
  columns <- if (length(shown)) lapply(shown, "[[", "metadata") else empty_object()
  snapshot <- list(id = basename(tempfile("dataset-")), columns = columns,
                   practice = practice_rows(shown))
  list(snapshot = snapshot, data = lapply(shown, "[[", "values"))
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

practice_data <- function(rows, columns) {
  values <- lapply(names(columns), function(name) {
    if (columns[[name]]$type == "category") {
      vapply(rows, function(row) {
        value <- row[[name]]
        if (is.null(value)) NA_character_ else value
      }, character(1L))
    } else {
      vapply(rows, function(row) {
        value <- row[[name]]
        if (is.null(value)) NA_real_ else value
      }, numeric(1L))
    }
  })
  names(values) <- names(columns)
  values
}

save_dataset <- function(path, prepared, queue, text) {
  write_dataset(prepared$snapshot, queue, text)
  .data_session$current <- list(id = prepared$snapshot$id, path = path,
                                columns = prepared$snapshot$columns, data = prepared$data)
  invisible(NULL)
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

add_data <- function() {
  text <- install_text()
  if (!interactive()) {
    stop(text$data_interactive, call. = FALSE)
  }
  path <- tryCatch(suppressWarnings(file.choose()), error = function(error) NULL)
  if (is.null(path)) {
    return(invisible(NULL))
  }
  profiles <- inspect_data_file(path, text)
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

    prepared <- prepare_dataset(profiles)
    snapshot <- prepared$snapshot
    cat(describe_snapshot(snapshot, text), "\n", sep = "")
    cat(text$practice_preview, "\n")
    preview <- practice_data(snapshot$practice[1:3], snapshot$columns)
    table <- if (length(preview)) as.data.frame(preview, check.names = FALSE) else
      data.frame(row.names = seq_len(3L))
    print(table, row.names = FALSE)
    action <- utils::menu(c(text$save_data, text$choose_again, text$cancel_data))
    if (action == 2L) {
      next
    }
    if (action == 1L) {
      save_dataset(path, prepared, queue_directory(), text)
      cat(text$data_saved, "\n")
    }
    return(invisible(NULL))
  }
}
