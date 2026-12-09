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

id_column_name <- function(name, text) {
  words <- tolower(gsub("([a-z0-9])([A-Z])", "\\1_\\2", name))
  grepl("(^|[^a-z0-9])(id[0-9]*|identifier)([^a-z0-9]|$)|^(person|patient|participant|subject|user|record|sample)[_ -]?(id|no|number)$",
        words, perl = TRUE) ||
    grepl(text$person_id_pattern, name, perl = TRUE)
}

private_column_name <- function(name, text) {
  words <- tolower(gsub("([a-z0-9])([A-Z])", "\\1_\\2", name))
  english <- paste0(
    "(^|[^a-z0-9])(name|phone|mobile|tel|telephone|address|addr|",
    "email|e[-_ ]?mail|notes?|memo|comments?|remarks?)([^a-z0-9]|$)",
    "|^(fullname|firstname|lastname|phonenumber|mobilenumber|emailaddress)$"
  )
  id_column_name(name, text) || grepl(english, words, perl = TRUE) ||
    any(vapply(text$sensitive_names, grepl, logical(1L), x = name, fixed = TRUE))
}

read_dates <- function(values) {
  values <- sub("[Tt ][0-9]{1,2}:[0-9]{2}.*$", "", trimws(values))
  compact <- grepl("^(19|20)[0-9]{6}$", values)
  values[compact] <- sub("^([0-9]{4})([0-9]{2})([0-9]{2})$", "\\1-\\2-\\3", values[compact])
  matches <- !is.na(values) & grepl("^[0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}$", values)
  dates <- rep.int(NA_real_, length(values))
  dates[matches] <- as.numeric(as.Date(gsub("[/.]", "-", values[matches]), format = "%Y-%m-%d"))
  as.Date(dates, origin = "1970-01-01")
}

read_numbers <- function(values) {
  numbers <- suppressWarnings(as.numeric(values))
  numbers[!is.finite(numbers)] <- NA_real_
  numbers
}

date_range <- function(knots) {
  as.list(format(as.Date(range(knots), origin = "1970-01-01"), "%Y"))
}

person_column <- function(columns) {
  names(columns)[vapply(columns, function(column) identical(column$type, "person"), logical(1L))]
}

person_keys <- function(raw, person) {
  keys <- if (length(person)) raw[[person]] else rep.int(NA_character_, length(raw[[1L]]))
  missing <- is.na(keys)
  if (any(missing)) {
    # Prefix the field lengths so a separator inside a value is unambiguous.
    fields <- lapply(unname(raw), function(column) {
      values <- enc2utf8(column[missing])
      ifelse(is.na(values), "-", paste0(nchar(values, type = "bytes"), ":", values))
    })
    keys[missing] <- do.call(paste, c(fields, list(sep = "\x1f")))
  }
  enc2utf8(keys)
}

person_numbers <- function(raw, person, keys = person_keys(raw, person)) {
  if (!length(person)) return(seq_along(raw[[1L]]))
  keys <- paste0(ifelse(is.na(raw[[person]]), "row:", "id:"), keys)
  match(keys, unique(keys))
}

exploration_rows <- function(keys) {
  distinct <- unique(keys)
  explore <- substr(openssl::md5(distinct), 1L, 1L) %in% as.character(0:7)
  explore[match(keys, distinct)]
}

category_choice <- function(values, people, type, order, text) {
  labels <- sort(unique(values[!is.na(values)]), method = "radix")
  counts <- count_people(match(values, labels), people, length(labels))
  rare <- counts < 10L
  other <- text$other_category
  dropped <- any(rare) && length(unique(people[values %in% labels[rare | labels == other]])) < 10L
  if (any(rare)) values[values %in% labels[rare]] <- if (dropped) NA_character_ else other

  levels <- sort(unique(values[!is.na(values)]), method = "radix")
  ordinary <- setdiff(levels, other)
  numbers <- read_numbers(ordinary)
  if (!anyNA(numbers)) ordinary <- ordinary[base::order(numbers, method = "radix")]
  levels <- c(intersect(order, ordinary), setdiff(ordinary, order), intersect(other, levels))
  reason <- if (length(levels) < 2L) text$category_too_few else
    if (length(levels) > 30L) text$category_too_many else NULL
  list(values = values, metadata = list(type = type, categories = as.list(levels)),
       reason = reason, dropped = dropped)
}

# Shares of people by their number of rows. Counts held by fewer than 10 people
# join the nearest count.
row_count_shares <- function(people) {
  sizes <- tabulate(people)
  counts <- sort(unique(sizes))
  number <- vapply(counts, function(count) sum(sizes == count), numeric(1L))
  repeat {
    rare <- which(number < 10)
    if (!length(rare) || length(counts) == 1L) break
    index <- rare[[which.min(number[rare])]]
    lower <- if (index > 1L) counts[[index]] - counts[[index - 1L]] else Inf
    upper <- if (index < length(counts)) counts[[index + 1L]] - counts[[index]] else Inf
    target <- if (lower <= upper) index - 1L else index + 1L
    number[[target]] <- number[[target]] + number[[index]]
    counts <- counts[-index]
    number <- number[-index]
  }
  list(as.list(as.integer(counts)), as.list(round(number / sum(number), 2L)))
}

column_choice <- function(profile, text, people) {
  type <- profile$type
  metadata <- list(type = type)
  reason <- profile$hidden
  if (!is.null(reason)) return(list(metadata = metadata, reason = reason))

  values <- profile$values
  if (type %in% c("ordered", "unordered")) {
    choice <- category_choice(values, people, type, profile$order, text)
    # Order means nothing with two categories. The ordered model draws them best.
    if (length(choice$metadata$categories) == 2L) choice$metadata$type <- "ordered"
    return(choice)
  }
  if (type == "person") {
    if (all(is.na(values))) return(list(metadata = metadata, reason = text$person_unavailable))
    metadata[c("row_counts", "row_shares")] <- row_count_shares(people)
  }
  if (type %in% c("number", "date")) {
    present <- !is.na(values)
    values <- if (type == "date") as.numeric(profile$dates) else profile$numbers
    if (anyNA(values[present])) {
      reason <- if (type == "date") text$date_unavailable else text$number_unavailable
    } else if (type == "number" && sum(present) < 30L) {
      reason <- text$number_too_few
    } else {
      knots <- number_knots(values, people, minimum_step = if (type == "date") 1 else 0)
      if (is.null(knots) || (type == "number" && knots[[1L]] == knots[[length(knots)]])) {
        reason <- text$number_no_range
      } else {
        metadata$knots <- as.list(knots)
        metadata$digits <- if (type == "date") 0L else decimal_places(profile$values[present])
        if (type == "date") metadata$range <- date_range(knots)
      }
    }
  }
  list(values = values, metadata = metadata, reason = reason)
}

inspect_column <- function(values, name, text) {
  present <- !is.na(values)
  observed <- values[present]
  dates <- read_dates(values)
  numbers <- read_numbers(values)
  date <- length(observed) > 0L && !anyNA(dates[present])
  numeric <- length(observed) > 0L && !anyNA(numbers[present])
  whole <- numeric && all(numbers[present] == trunc(numbers[present]))
  distinct <- length(unique(if (numeric) numbers[present] else observed))
  type <- if (date) "date" else
    if ((whole && distinct <= 10L) || distinct == 2L) "ordered" else
      if (numeric) "number" else "unordered"

  hidden <- if (nchar(name) > 60L) text$hidden_column_length else
    if (private_column_name(name, text)) text$hidden_name else
    if (!date && whole && distinct > 10L && distinct / length(observed) >= 0.9) {
      text$hidden_distinct_number
    } else if (!numeric && !date && distinct > 20L && mean(grepl(text$hangul_names, observed, perl = TRUE)) > 0.5) {
      text$hidden_people_names
    } else if (!numeric && !date && any(nchar(observed) > 60L)) text$hidden_long_text else
      if (!numeric && !date && distinct > 30L) text$hidden_distinct_text else NULL
  list(values = values, numbers = numbers, dates = dates, type = type, hidden = hidden,
       id = id_column_name(name, text))
}

split_column <- function(profiles) {
  names(profiles)[vapply(profiles, function(profile) isTRUE(profile$split), logical(1L))]
}

refresh_choices <- function(profiles, text) {
  raw <- lapply(profiles, "[[", "values")
  people <- person_numbers(raw, split_column(profiles))
  lapply(profiles, function(profile) {
    profile$choice <- column_choice(profile, text, people)
    profile
  })
}

inspect_data <- function(data, text) {
  profiles <- lapply(names(data), function(name) inspect_column(data[[name]], name, text))
  names(profiles) <- names(data)
  ids <- which(vapply(profiles, function(profile) {
    profile$id && any(!is.na(profile$values))
  }, logical(1L)))
  repeated <- ids[vapply(profiles[ids], function(profile) {
    anyDuplicated(profile$values[!is.na(profile$values)]) > 0L
  }, logical(1L))]
  showable <- repeated[nchar(names(profiles)[repeated]) <= 60L]
  if (length(showable)) {
    index <- showable[[1L]]
    profiles[[index]]$type <- "person"
    profiles[[index]]$hidden <- NULL
  }
  # Hiding the person number still keeps that person's rows together.
  candidates <- c(showable, repeated, ids)
  if (length(candidates)) profiles[[candidates[[1L]]]]$split <- TRUE
  refresh_choices(profiles, text)
}

prepare_dataset <- function(profiles, id = basename(tempfile("dataset-")), text = user_text()) {
  shown <- Filter(function(choice) is.null(choice$reason), lapply(profiles, "[[", "choice"))
  columns <- if (length(shown)) lapply(shown, "[[", "metadata") else empty_object()
  raw <- lapply(profiles, "[[", "values")
  person_key <- split_column(profiles)
  keys <- person_keys(raw, person_key)
  people <- person_numbers(raw, person_key, keys)
  exploration <- exploration_rows(keys)
  confirmation_people <- length(unique(people[!exploration]))
  related <- length(unique(people[exploration])) >= 100L && confirmation_people >= 100L

  values <- lapply(shown, "[[", "values")
  has_person <- length(person_column(columns)) > 0L
  dates <- names(columns)[vapply(columns, function(column) column$type == "date", logical(1L))]
  date_anchor <- NULL
  if (related && length(dates) > 1L) {
    fixed_dates <- if (has_person) dates[vapply(values[dates], fixed_per_person, logical(1L), people = people)]
    anchor_name <- c(fixed_dates, dates)[[1L]]
    if (anchor_name != dates[[1L]]) date_anchor <- anchor_name
    anchor <- values[[anchor_name]]
    anchor_bounds <- range(unlist(columns[[anchor_name]]$knots, use.names = FALSE))
    for (name in setdiff(dates, anchor_name)) {
      values[[name]] <- values[[name]] - anchor
      knots <- number_knots(values[[name]], people, minimum_step = 1)
      columns[[name]]$knots <- if (!is.null(knots)) as.list(knots)
      columns[[name]]$range <- if (!is.null(knots)) date_range(anchor_bounds + range(knots))
    }
  }
  for (name in names(columns)) {
    column <- columns[[name]]
    if (column$type == "person") next
    observed <- values[[name]]
    # A later date is missing on its own or because the first date is.
    column$missing <- max(.02, round(mean(is.na(shown[[name]]$values)), 2L))
    if (column$type %in% c("ordered", "unordered")) {
      codes <- match(observed, unlist(column$categories, use.names = FALSE))
      column$cum <- as.list(round(cumsum(tabulate(codes, length(column$categories))) / sum(!is.na(codes)), 2L))
      values[[name]] <- codes
    }
    columns[[name]] <- column
  }
  margins <- model_margins(columns)
  if (has_person) {
    for (name in names(margins)) {
      if (fixed_per_person(values[[name]], people)) columns[[name]]$fixed <- TRUE
    }
    margins <- columns[names(margins)]
  }
  model <- if (related && length(margins)) {
    fit_model(lapply(values[names(margins)], function(value) value[exploration]),
              margins, people[exploration], has_person)
  }
  list(id = id, columns = columns, model = model, confirmation_people = if (related) confirmation_people,
       rows = if (related) min(2000L, signif(sum(exploration), 2L)) else 200L,
       person_key = if (length(person_key)) person_key,
       date_anchor = date_anchor,
       language = attr(text, "language"))
}

restore_dataset <- function(raw, columns, text, person_key = NULL) {
  missing <- setdiff(c(names(columns), person_key), names(raw))
  if (length(missing)) {
    stop(simpleError(sprintf(text$missing_columns, paste(clean_console(missing), collapse = ", "))))
  }
  values <- raw[names(columns)]
  for (name in names(columns)) {
    column <- columns[[name]]
    observed <- values[[name]]
    values[[name]] <- switch(column$type,
      number = read_numbers(observed),
      date = read_dates(observed),
      text = observed,
      person = person_numbers(raw, name), {
        levels <- unlist(column$categories, use.names = FALSE)
        unknown <- !is.na(observed) & !(observed %in% levels)
        observed[unknown] <- if (text$other_category %in% levels) text$other_category else NA_character_
        factor(observed, levels = levels)
      })
  }
  structure(values, row.names = seq_along(raw[[1L]]), class = "data.frame")
}

select_confirmation <- function(data, rows, person) {
  data <- data[rows, , drop = FALSE]
  if (length(person)) data[[person]] <- match(data[[person]], unique(data[[person]]))
  rownames(data) <- NULL
  data
}

reload_data <- function(path, columns, text, confirmation = FALSE, person_key = person_column(columns)) {
  raw <- read_data_csv(path, text)
  data <- restore_dataset(raw, columns, text, if (confirmation) person_key)
  if (confirmation) {
    data <- select_confirmation(data, !exploration_rows(person_keys(raw, person_key)), person_column(columns))
  }
  data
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

column_type_label <- function(column, text) {
  text$types[[if (length(column$categories) == 2L) "binary" else column$type]]
}

available_types <- function(profiles, index, text) {
  people <- person_numbers(lapply(profiles, "[[", "values"), split_column(profiles))
  choice <- category_choice(profiles[[index]]$values, people, "unordered", NULL, text)
  categories <- if (length(choice$metadata$categories) == 2L) "binary" else c("ordered", "unordered")
  c("number", categories, "date", "text", "person")
}

describe_snapshot <- function(snapshot, text) {
  columns <- snapshot$columns
  if (!length(columns)) {
    return(text$no_shown_columns)
  }
  descriptions <- vapply(names(columns), function(name) {
    column <- columns[[name]]
    heading <- paste0(display_label(name), ": ", column_type_label(column, text))
    if (column$type %in% c("ordered", "unordered")) {
      labels <- vapply(column$categories, display_label, character(1L), quoted = TRUE)
      separator <- if (column$type == "ordered" && length(labels) > 2L) " < " else ", "
      return(paste(heading, paste(labels, collapse = separator)))
    }
    if (column$type == "text") return(paste0(heading, ". ", text$text_description))
    if (column$type == "person") {
      description <- if (is.null(snapshot$model)) text$person_description else text$person_description_related
      return(paste0(heading, ". ", description))
    }
    bounds <- if (column$type == "date") {
      if (is.null(column$range)) return(paste(heading, text$number_no_range))
      unlist(column$range, use.names = FALSE)
    } else {
      ends <- unlist(column$knots[c(1L, length(column$knots))], use.names = FALSE)
      format(ends, trim = TRUE, digits = 15L, scientific = FALSE, decimal.mark = ".")
    }
    paste0(heading, ", ", text$practice_range, " ", paste(bounds, collapse = "~"))
  }, character(1L))
  fixed <- fixed_margins(columns)
  if (any(fixed)) descriptions[fixed] <- paste0(descriptions[fixed], ". ", text$fixed_description)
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
  types <- vapply(profiles, function(profile) {
    if (is.null(profile$hidden)) column_type_label(profile$choice$metadata, text) else ""
  }, character(1L))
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

category_order <- function(levels, text, read) {
  ordinary <- setdiff(unlist(levels, use.names = FALSE), text$other_category)
  if (length(levels) < 3L || all(!is.na(read_numbers(ordinary)))) return(ordinary)
  cat(paste(seq_along(ordinary), vapply(ordinary, display_label, character(1L))), sep = "\n")
  repeat {
    answer <- trimws(read(text$order_categories))
    if (!nzchar(answer)) return(ordinary)
    tokens <- strsplit(answer, "[[:space:]]+")[[1L]]
    if (length(tokens) == length(ordinary) && all(grepl("^[0-9]+$", tokens))) {
      index <- suppressWarnings(as.integer(tokens))
      if (setequal(index, seq_along(ordinary))) return(ordinary[index])
    }
    cat(text$invalid_order, "\n", sep = "")
  }
}

choose_columns <- function(profiles, id, text, menu = utils::menu, read = readline) {
  repeat {
    show_choices(profiles, text)
    answer <- trimws(read(text$choose_column))
    if (nzchar(answer)) {
      index <- suppressWarnings(as.integer(answer))
      if (!grepl("^[0-9]+$", answer) || is.na(index) || index < 1L || index > length(profiles)) {
        cat(text$invalid_column, "\n")
        next
      }
      types <- available_types(profiles, index, text)
      choices <- c(unlist(text$types[types], use.names = FALSE), text$hide_column)
      choice <- menu(choices, title = display_label(names(profiles)[[index]]))
      if (choice == 0L) next
      if (choice == length(choices)) {
        profiles[[index]]$hidden <- text$hidden_user
        profiles <- refresh_choices(profiles, text)
        next
      }
      if (nchar(names(profiles)[[index]]) > 60L) next
      type <- types[[choice]]
      profile <- profiles[[index]]
      profile$type <- if (type == "binary") "unordered" else type
      profile$hidden <- NULL
      profile$split <- NULL
      if (type == "person" && any(!is.na(profile$values))) {
        profile$split <- TRUE
        for (previous in setdiff(seq_along(profiles), index)) {
          profiles[[previous]]$split <- NULL
          if (profiles[[previous]]$type == "person" && is.null(profiles[[previous]]$hidden)) {
            profiles[[previous]]$hidden <- text$hidden_user
          }
        }
      }
      profiles[[index]] <- profile
      profiles <- refresh_choices(profiles, text)
      selected <- profiles[[index]]$choice
      if (type == "ordered" && is.null(selected$reason)) {
        profiles[[index]]$order <- category_order(selected$metadata$categories, text, read)
        profiles <- refresh_choices(profiles, text)
      }
      next
    }

    snapshot <- prepare_dataset(profiles, id, text)
    cat(describe_snapshot(snapshot, text), "\n", sep = "")
    cat(text$practice_preview, "\n")
    print(make_practice_data(snapshot)[1:3, , drop = FALSE], row.names = FALSE)
    cat(if (is.null(snapshot$confirmation_people)) text$practice_small else text$practice_notice, "\n", sep = "")
    cat(text$live_consent, "\n", sep = "")
    action <- menu(c(text$save_data, text$choose_again, text$cancel_data))
    if (action == 2L) {
      next
    }
    return(if (action == 1L) snapshot else NULL)
  }
}

add_data_file <- function(queue, text, choose_file = file.choose, ask = openssl::askpass,
                          select = choose_columns) {
  on.exit({
    rm(list = intersect(c("bytes", "password", "checked", "profiles"), ls()), envir = environment())
    invisible(gc())
  })
  path <- tryCatch(suppressWarnings(choose_file()), error = function(error) NULL)
  if (is.null(path)) return(invisible(NULL))
  warn_data_location(path, text)
  cat(text$vault_reason, "\n", sep = "")
  password <- new_vault_password(text, ask)
  if (is.null(password)) return(invisible(NULL))

  bytes <- tryCatch(suppressWarnings(read_file_bytes(path)), error = function(error) stop(simpleError(text$csv_unreadable)))
  id <- basename(tempfile("dataset-"))
  encrypted <- tryCatch(encrypt_vault(bytes, basename(path), id, password, text),
                        error = function(error) vault_error(text))
  checked <- decrypt_vault(vault_parts(encrypted, id, text), password, text)
  if (!identical(checked$bytes, bytes) || !identical(checked$name, enc2utf8(basename(path)))) vault_error(text)
  rm(checked, password)
  profiles <- inspect_data(read_csv_bytes(bytes, text), text)
  rm(bytes)
  dataset <- select(profiles, id, text)
  if (is.null(dataset)) return(invisible(NULL))
  rm(profiles)
  if (!identical(dataset$id, id)) stop(simpleError(text$dataset_changed))
  dataset$labels <- text[c("column_prefix", "other_category")]
  save_vault(queue, encrypted, dataset, text)
  invisible(gc())
  cat(text$vault_done, "\n", sep = "")
  invisible(TRUE)
}

#' Add a CSV file for AI practice and review
#'
#' Opens a file chooser for a CSV file in an interactive R session. Choose
#' the columns and their types, then check the description and practice rows
#' before saving. The types are numeric, binary, ordinal, nominal, date,
#' text, and person number for repeated rows of one person. You can also
#' hide a column.
#'
#' @details
#' Saving starts a local socket listener and allows the AI to run practice
#' code and create variables in this R session. The newest listening R
#' session receives calls from the registered tools. Practice files and real
#' results go in \file{~/rstatmcp-results}. The session keeps a
#' password-encrypted copy of the CSV file, the column description, and the
#' request queue in its temporary directory. R keeps the listener's port and
#' access token in \file{session.json} in the package's user data directory.
#' Run `add_data()` again after restarting R.
#'
#' R draws invented people from rounded column summaries and learns
#' approximate pairwise relationships from the exploration half of the
#' people. When a person ID is available, each person's rows stay together,
#' even if the person number is hidden. Use [review()] to check practice
#' findings on the confirmation half. If either half has fewer than 100
#' people, R draws practice columns independently and reviews all the data.
#' When a person number is shown, the preview marks columns with one value
#' per person.
#'
#' After you change the dataset, the next practice call prepares a new `data`
#' object with [practice_data()]. The password opens the encrypted copy when
#' [review()] needs the real data. The original CSV file stays where it is.
#'
#' Set `options(rstatmcp.language = "en")` or
#' `options(rstatmcp.language = "ko")` to choose the console language. By
#' default, messages follow the language of the R session, with English for
#' languages other than Korean.
#'
#' @return Invisibly, `NULL`.
#' @seealso [connect()] to install the connection, [practice_data()] for the
#'   practice data, [review()] to approve requests.
#' @export
#' @examples
#' if (interactive()) {
#'   add_data()
#' }
add_data <- function() {
  text <- user_text()
  if (!interactive()) stop(text$data_interactive, call. = FALSE)
  resume <- pause_listener()
  on.exit(resume())
  queue <- queue_directory()
  if (isTRUE(add_data_file(queue, text))) complete_data_session(queue, text)
  invisible(NULL)
}
