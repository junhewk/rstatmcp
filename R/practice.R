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
