numeric_types <- c("number", "date")

spec_error <- function(field, text) {
  stop(sprintf(text$spec_invalid, field), call. = FALSE)
}

check_fields <- function(value, field, text, required = character(), optional = character()) {
  keys <- names(value)
  if (!is_json_object(value) || anyDuplicated(keys) || any(!keys %in% c(required, optional))) {
    spec_error(field, text)
  }
  missing <- setdiff(required, keys)
  if (length(missing)) {
    spec_error(paste0(field, ".", missing[[1L]]), text)
  }
}

check_array <- function(value, check, minimum, maximum, field, text) {
  if (!is_json_array(value) || length(value) < minimum || length(value) > maximum ||
      !all(vapply(value, check, logical(1L)))) {
    spec_error(field, text)
  }
}

is_spec_name <- function(value) {
  is_json_string(value) && nzchar(trimws(value)) && nchar(value) <= 60L
}

spec_column <- function(name, columns, types, field, text) {
  if (!is_spec_name(name)) {
    spec_error(field, text)
  }
  column <- columns[[name]]
  if (is.null(column) || !is_json_string(column$type) || !(column$type %in% types)) {
    spec_error(field, text)
  }
  column
}

derive_metadata <- function(item, columns, field, text) {
  type <- item[["type"]]
  fields <- list(cut = c("column", "breaks", "labels"),
                 recode = c("column", "groups"),
                 arithmetic = c("op", "left", "right"),
                 log = "column")
  if (!is_json_string(type) || !(type %in% names(fields))) {
    spec_error(paste0(field, ".type"), text)
  }
  check_fields(item, field, text, required = c("name", "type", fields[[type]]))
  name <- item[["name"]]
  if (!is_spec_name(name) || name %in% names(columns)) {
    spec_error(paste0(field, ".name"), text)
  }

  if (type == "arithmetic") {
    if (!is_json_string(item$op) || !(item$op %in% c("+", "-", "*", "/"))) {
      spec_error(paste0(field, ".op"), text)
    }
    for (side in c("left", "right")) {
      if (!is_json_number(item[[side]])) {
        spec_column(item[[side]], columns, numeric_types, paste0(field, ".", side), text)
      }
    }
    return(list(type = "number"))
  }

  types <- if (type == "recode") "category" else numeric_types
  source <- spec_column(item$column, columns, types, paste0(field, ".column"), text)
  if (type == "log") {
    return(list(type = "number"))
  }
  if (type == "cut") {
    check_array(item$breaks, is_json_number, 1L, 10L, paste0(field, ".breaks"), text)
    if (is.unsorted(unlist(item$breaks, use.names = FALSE), strictly = TRUE)) {
      spec_error(paste0(field, ".breaks"), text)
    }
    size <- length(item$breaks) + 1L
    check_array(item$labels, is_spec_name, size, size, paste0(field, ".labels"), text)
    if (anyDuplicated(unlist(item$labels, use.names = FALSE))) {
      spec_error(paste0(field, ".labels"), text)
    }
    return(list(type = "category", categories = item$labels))
  }

  groups <- item$groups
  group_field <- paste0(field, ".groups")
  if (!is_json_object(groups) || !length(groups) || anyDuplicated(names(groups)) ||
      !all(vapply(names(groups), is_spec_name, logical(1L)))) {
    spec_error(group_field, text)
  }
  categories <- unlist(source$categories, use.names = FALSE)
  valid <- function(value) is_json_string(value) && value %in% categories
  for (group in groups) {
    check_array(group, valid, 1L, length(categories), group_field, text)
  }
  if (anyDuplicated(unlist(groups, use.names = FALSE))) {
    spec_error(group_field, text)
  }
  list(type = "category", categories = as.list(names(groups)))
}

validate_filter <- function(item, columns, field, text) {
  check_fields(item, field, text, required = c("column", "op", "value"))
  op <- item$op
  if (!is_json_string(op) || !(op %in% c("==", "!=", "<", "<=", ">", ">=", "in"))) {
    spec_error(paste0(field, ".op"), text)
  }
  types <- if (op %in% c("==", "!=", "in")) c(numeric_types, "category") else numeric_types
  column <- spec_column(item$column, columns, types, paste0(field, ".column"), text)
  categories <- unlist(column$categories, use.names = FALSE)
  valid <- if (column$type %in% numeric_types) is_json_number else
    function(value) is_json_string(value) && value %in% categories
  if (op == "in") {
    check_array(item$value, valid, 1L, Inf, paste0(field, ".value"), text)
  } else if (!valid(item$value)) {
    spec_error(paste0(field, ".value"), text)
  }
}

validate_analysis <- function(analysis, columns, text) {
  field <- "analysis"
  if (!is_json_object(analysis)) {
    spec_error(field, text)
  }
  types <- list(frequency = "columns", mean_sd = "column", chisq = c("row", "column"),
                t_test = c("column", "group"), linear = c("outcome", "predictors"),
                logistic = c("outcome", "predictors", "event"))
  type <- analysis[["type"]]
  if (!is_json_string(type) || !(type %in% names(types))) {
    spec_error("analysis.type", text)
  }
  optional <- if (type == "mean_sd") "group" else character()
  check_fields(analysis, field, text, required = c("type", types[[type]]), optional = optional)
  if (type == "frequency") {
    check_array(analysis$columns, is_spec_name, 1L, 2L, "analysis.columns", text)
    if (anyDuplicated(unlist(analysis$columns, use.names = FALSE))) {
      spec_error("analysis.columns", text)
    }
    for (name in analysis$columns) {
      spec_column(name, columns, "category", "analysis.columns", text)
    }
  } else if (type == "chisq") {
    spec_column(analysis$row, columns, "category", "analysis.row", text)
    spec_column(analysis$column, columns, "category", "analysis.column", text)
    if (identical(analysis$row, analysis$column)) {
      spec_error("analysis.column", text)
    }
  } else if (type %in% c("mean_sd", "t_test")) {
    spec_column(analysis$column, columns, numeric_types, "analysis.column", text)
    if ("group" %in% names(analysis)) {
      spec_column(analysis$group, columns, "category", "analysis.group", text)
    }
  } else {
    logistic <- type == "logistic"
    outcome <- spec_column(analysis$outcome, columns, if (logistic) "category" else numeric_types,
                           "analysis.outcome", text)
    check_array(analysis$predictors, is_spec_name, 1L, 10L, "analysis.predictors", text)
    predictors <- unlist(analysis$predictors, use.names = FALSE)
    if (anyDuplicated(predictors) || analysis$outcome %in% predictors) {
      spec_error("analysis.predictors", text)
    }
    for (name in predictors) {
      spec_column(name, columns, c(numeric_types, "category"), "analysis.predictors", text)
    }
    if (logistic) {
      if (length(outcome$categories) != 2L) {
        spec_error("analysis.outcome", text)
      }
      if (!is_json_string(analysis$event) ||
          !(analysis$event %in% unlist(outcome$categories, use.names = FALSE))) {
        spec_error("analysis.event", text)
      }
    }
  }
}

validate_spec <- function(spec, columns, text) {
  if (is_json_string(spec)) {
    spec <- tryCatch(jsonlite::parse_json(spec, simplifyVector = FALSE),
                     error = function(error) spec_error("spec", text))
  }
  check_fields(spec, "spec", text, required = "analysis", optional = c("derive", "filter"))
  derive <- if ("derive" %in% names(spec)) spec$derive else list()
  filters <- if ("filter" %in% names(spec)) spec$filter else list()
  check_array(derive, is_json_object, 0L, 20L, "derive", text)
  check_array(filters, is_json_object, 0L, 10L, "filter", text)
  for (index in seq_along(derive)) {
    item <- derive[[index]]
    field <- sprintf("derive[%d]", index)
    metadata <- derive_metadata(item, columns, field, text)
    columns[[item$name]] <- metadata
  }
  for (index in seq_along(filters)) {
    validate_filter(filters[[index]], columns, sprintf("filter[%d]", index), text)
  }
  validate_analysis(spec$analysis, columns, text)
  list(spec = list(derive = derive, filter = filters, analysis = spec$analysis), columns = columns)
}
