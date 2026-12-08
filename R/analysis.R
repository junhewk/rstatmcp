apply_derivations <- function(data, derivations, size) {
  operand <- function(value) {
    if (is.character(value)) data[[value]] else value
  }
  for (item in derivations) {
    values <- switch(item$type,
      cut = as.character(cut(data[[item$column]],
                             c(-Inf, unlist(item$breaks, use.names = FALSE), Inf),
                             labels = unlist(item$labels, use.names = FALSE), right = FALSE)),
      recode = {
        labels <- rep(names(item$groups), lengths(item$groups))
        labels[match(data[[item$column]], unlist(item$groups, use.names = FALSE))]
      },
      arithmetic = {
        left <- operand(item$left)
        right <- operand(item$right)
        switch(item$op, "+" = left + right, "-" = left - right,
               "*" = left * right, "/" = left / right)
      },
      log = suppressWarnings(log(data[[item$column]]))
    )
    if (is.numeric(values)) {
      values[!is.finite(values)] <- NA_real_
    }
    data[[item$name]] <- if (length(values) == 1L) rep.int(values, size) else values
  }
  data
}

filter_rows <- function(data, filters, size) {
  keep <- rep.int(TRUE, size)
  for (item in filters) {
    values <- data[[item$column]]
    test <- item$value
    matched <- switch(item$op, "==" = values == test, "!=" = values != test,
                      "<" = values < test, "<=" = values <= test,
                      ">" = values > test, ">=" = values >= test,
                      "in" = values %in% unlist(test, use.names = FALSE))
    keep <- keep & !is.na(values) & matched
  }
  keep
}

analysis_variables <- function(analysis) {
  switch(analysis$type,
    frequency = unlist(analysis$columns, use.names = FALSE),
    mean_sd = c(analysis$column, analysis$group),
    chisq = c(analysis$row, analysis$column),
    t_test = c(analysis$column, analysis$group),
    c(analysis$outcome, unlist(analysis$predictors, use.names = FALSE))
  )
}

frequency_rows <- function(counts) {
  if (length(dim(counts)) == 1L) {
    return(data.frame(category = dimnames(counts)[[1L]], count = as.integer(counts),
                      row_percent = 100 * as.numeric(counts) / sum(counts)))
  }
  data.frame(row = rep(rownames(counts), times = ncol(counts)),
             column = rep(colnames(counts), each = nrow(counts)),
             count = as.integer(counts), row_percent = as.numeric(prop.table(counts, 1L)) * 100)
}

group_summary <- function(groups) {
  data.frame(group = names(groups), n = lengths(groups),
             mean = vapply(groups, mean, numeric(1L)),
             sd = vapply(groups, stats::sd, numeric(1L)), row.names = NULL)
}

regression_result <- function(analysis, data, factors, text) {
  logistic <- analysis$type == "logistic"
  outcome <- data[[analysis$outcome]]
  events <- non_events <- NULL
  if (logistic) {
    outcome <- as.integer(outcome == analysis$event)
    events <- sum(outcome)
    non_events <- length(outcome) - events
    if (!events || !non_events) {
      stop(text$analysis_groups, call. = FALSE)
    }
  }

  model_data <- data.frame(y = outcome)
  predictors <- unlist(analysis$predictors, use.names = FALSE)
  internal <- paste0("v", seq_along(predictors))
  terms <- c("(Intercept)" = "(Intercept)")
  references <- empty_object()
  contrasts <- list()
  for (index in seq_along(predictors)) {
    name <- predictors[[index]]
    key <- internal[[index]]
    group <- factors[[name]]
    if (is.null(group)) {
      model_data[[key]] <- data[[name]]
      terms[[key]] <- name
    } else {
      labels <- levels(group)
      codes <- paste0("l", seq_along(labels))
      group <- droplevels(factor(as.character(group), labels, codes))
      if (levels(group)[[1L]] != codes[[1L]]) {
        stop(text$analysis_reference, call. = FALSE)
      }
      if (nlevels(group) < 2L) {
        stop(text$analysis_groups, call. = FALSE)
      }
      model_data[[key]] <- group
      contrasts[[key]] <- stats::contr.treatment(levels(group))
      references[[name]] <- labels[[1L]]
      terms[paste0(key, codes[-1L])] <- paste(name, labels[-1L], sep = " = ")
    }
  }

  formula <- stats::reformulate(internal, response = "y")
  if (!length(contrasts)) {
    contrasts <- NULL
  }
  fit <- if (logistic) {
    stats::glm(formula, data = model_data, family = stats::binomial(),
               contrasts = contrasts, model = FALSE, na.action = stats::na.fail)
  } else {
    stats::lm(formula, data = model_data, contrasts = contrasts, model = FALSE,
              na.action = stats::na.fail)
  }
  fit_summary <- summary(fit)
  coefficients <- fit_summary$coefficients
  critical <- if (logistic) stats::qnorm(0.975) else stats::qt(0.975, stats::df.residual(fit))
  margin <- critical * coefficients[, 2L]
  estimates <- data.frame(term = unname(terms[rownames(coefficients)]),
                          estimate = coefficients[, 1L], std_error = coefficients[, 2L],
                          statistic = coefficients[, 3L], p_value = coefficients[, 4L],
                          lower_95 = coefficients[, 1L] - margin,
                          upper_95 = coefficients[, 1L] + margin, row.names = NULL)
  if (logistic) {
    estimates$odds_ratio <- exp(estimates$estimate)
    estimates$odds_ratio_lower_95 <- exp(estimates$lower_95)
    estimates$odds_ratio_upper_95 <- exp(estimates$upper_95)
  }
  estimated <- rownames(coefficients)[!is.na(coefficients[, 1L])]
  result <- list(coefficients = estimates, reference_categories = references,
                 unestimated_terms = as.list(unname(terms[!names(terms) %in% estimated])))
  if (!logistic) {
    result$r_squared <- fit_summary$r.squared
  }
  list(result = result, events = events, non_events = non_events,
       n_coefficients = length(stats::coef(fit)))
}

run_analysis <- function(data, spec, columns, text = install_text()) {
  checked <- validate_spec(spec, columns, text)
  spec <- checked$spec
  analysis <- spec$analysis
  type <- analysis$type
  size <- length(data[[1L]])
  data <- apply_derivations(data, spec$derive, size)
  keep <- filter_rows(data, spec$filter, size)
  used <- analysis_variables(analysis)
  data <- lapply(data[used], function(values) values[keep])
  complete <- Reduce("&", lapply(data, function(values) !is.na(values)))
  if (!any(complete)) {
    stop(text$analysis_no_rows, call. = FALSE)
  }
  data <- lapply(data, function(values) values[complete])
  columns <- checked$columns[used]
  categories <- names(Filter(function(column) column$type == "category", columns))
  factors <- lapply(categories, function(name) {
    factor(data[[name]], levels = unlist(columns[[name]]$categories, use.names = FALSE))
  })
  names(factors) <- categories
  # Missing analysis values are counted among the rows retained by the filters.
  metrics <- list(n_kept = sum(keep), n_removed = sum(!keep), n_missing = sum(!complete),
                  cell_counts = NULL, n_per_category = lapply(factors, table),
                  events = NULL, non_events = NULL, n_coefficients = 0L)

  result <- switch(type,
    frequency = {
      counts <- do.call(table, unname(factors))
      metrics$cell_counts <- counts
      list(table = frequency_rows(counts))
    },
    mean_sd = {
      values <- data[[analysis$column]]
      if (is.null(analysis$group)) {
        metrics$cell_counts <- length(values)
        list(n = length(values), mean = mean(values), sd = stats::sd(values))
      } else {
        groups <- split(values, factors[[analysis$group]])
        metrics$cell_counts <- lengths(groups)
        list(table = group_summary(groups))
      }
    },
    chisq = {
      counts <- table(factors[[analysis$row]], factors[[analysis$column]])
      metrics$cell_counts <- counts
      observed <- counts[rowSums(counts) > 0L, colSums(counts) > 0L, drop = FALSE]
      if (any(dim(observed) < 2L)) {
        stop(text$analysis_groups, call. = FALSE)
      }
      test <- stats::chisq.test(observed, correct = FALSE)
      list(statistic = unname(test$statistic), df = unname(test$parameter),
           p_value = test$p.value, table = frequency_rows(counts))
    },
    t_test = {
      group <- droplevels(factors[[analysis$group]])
      if (nlevels(group) != 2L) {
        stop(text$analysis_groups, call. = FALSE)
      }
      labels <- levels(group)
      groups <- split(data[[analysis$column]], group)
      test <- stats::t.test(groups[[1L]], groups[[2L]], var.equal = FALSE)
      metrics$cell_counts <- table(factors[[analysis$group]])
      list(groups = as.list(labels), means = as.list(unname(test$estimate)),
           table = group_summary(groups),
           statistic = unname(test$statistic), df = unname(test$parameter), p_value = test$p.value,
           interval = as.list(test$conf.int))
    },
    {
      model <- regression_result(analysis, data, factors, text)
      metrics[c("events", "non_events", "n_coefficients")] <- model[c("events", "non_events", "n_coefficients")]
      model$result
    }
  )
  result$n <- sum(complete)
  list(result = result, metrics = metrics)
}
