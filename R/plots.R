copy_plot_png <- function(plot, path, darwin) {
  device <- grDevices::dev.cur()
  size <- grDevices::dev.size("in")
  if (!all(is.finite(size) & size > 0)) return(FALSE)
  res <- min(200, floor(1600 / max(size)))
  if (res < 1) return(FALSE)
  args <- list(filename = path, width = size[[1L]], height = size[[2L]], units = "in", res = res)
  cairo <- darwin && isTRUE(capabilities("cairo"))
  opened <- cairo && tryCatch({
    suppressWarnings(do.call(grDevices::png, c(args, list(type = "cairo", family = "AppleGothic"))))
    grDevices::dev.cur() != device
  }, error = function(error) FALSE)
  if (!opened) do.call(grDevices::png, c(args, if (darwin) list(type = "quartz")))
  png <- grDevices::dev.cur()
  if (png == device) return(FALSE)
  on.exit({
    if (png %in% grDevices::dev.list()) grDevices::dev.off(png)
    if (device %in% grDevices::dev.list()) grDevices::dev.set(device)
  })
  grDevices::replayPlot(plot)
  TRUE
}

plot_drawing <- function(plot) {
  # Keep the original snapshot for replay. Compare only drawing operations.
  setup <- c("par", "layout", "plot_new", "plot_window", "clip", "palette", "palette2",
             "newpage", "newpagerecording", "setGPar", "setviewport", "downviewport",
             "downvppath", "unsetviewport", "upviewport", "moveTo")
  display <- as.list(plot[[1L]])
  draws <- function(operation) {
    symbol <- operation[[2L]][[1L]]
    !(inherits(symbol, "NativeSymbolInfo") && sub("^[CL]_", "", symbol$name) %in% setup)
  }
  Filter(draws, display)
}

with_practice_plots <- function(directory, text, expr) {
  darwin <- identical(Sys.info()[["sysname"]], "Darwin")
  original <- grDevices::dev.cur()
  devices <- grDevices::dev.list()
  normal <- integer()
  parameters <- baseline <- list()
  hooks <- get(".userHooksEnv", envir = baseenv(), inherits = FALSE)
  previous_hooks <- as.list(hooks, all.names = TRUE)
  on.exit(suspendInterrupts({
    rm(list = setdiff(ls(hooks, all.names = TRUE), names(previous_hooks)), envir = hooks)
    list2env(previous_hooks, envir = hooks)
    for (id in setdiff(grDevices::dev.list(), c(devices, normal))) {
      try(suppressWarnings(grDevices::dev.off(id)), silent = TRUE)
    }
    for (key in names(parameters)) {
      id <- as.integer(key)
      if (id %in% grDevices::dev.list()) {
        grDevices::dev.set(id)
        previous <- parameters[[key]]
        if (!identical(graphics::par(no.readonly = TRUE), previous)) {
          try(suppressWarnings(graphics::par(previous)), silent = TRUE)
        }
      }
    }
    if (original %in% grDevices::dev.list()) grDevices::dev.set(original)
  }))
  for (id in devices) {
    grDevices::dev.set(id)
    key <- as.character(id)
    parameters[[key]] <- graphics::par(no.readonly = TRUE)
    plot <- tryCatch(grDevices::recordPlot(), error = function(error) NULL)
    baseline[[key]] <- plot_drawing(plot)
  }
  if (original %in% devices) grDevices::dev.set(original)

  copying <- FALSE
  plots <- character()
  number <- 0L
  remember_normal <- function(id) {
    if (original == 1L && !length(normal) &&
        (grDevices::dev.interactive() || identical(names(id), "RStudioGD"))) {
      # The Plots pane may open its first device during this run.
      normal <<- id
      parameters[[as.character(id)]] <<- graphics::par(no.readonly = TRUE)
    }
  }
  save_page <- function() {
    id <- grDevices::dev.cur()
    if (copying || id == 1L) return(invisible(NULL))
    key <- as.character(id)
    plot <- tryCatch(grDevices::recordPlot(), error = function(error) NULL)
    drawing <- plot_drawing(plot)
    if (!length(drawing) || identical(drawing, baseline[[key]])) return(invisible(NULL))
    remember_normal(id)
    baseline[[key]] <<- drawing
    next_number <- number + 1L
    repeat {
      name <- sprintf("plot-%04d.png", next_number)
      path <- file.path(directory, name)
      if (!file.exists(path) && !isTRUE(nzchar(Sys.readlink(path), keepNA = TRUE))) break
      next_number <- next_number + 1L
    }
    copying <<- TRUE
    on.exit(copying <<- FALSE)
    saved <- tryCatch(copy_plot_png(plot, path, darwin), error = function(error) FALSE)
    if (saved && file.exists(path)) {
      number <<- next_number
      plots <<- c(plots, name)
    } else {
      unlink(path, expand = FALSE)
      cat(text$plot_copy_failed, "\n", sep = "")
    }
    invisible(NULL)
  }
  start_page <- function() {
    if (copying) return(invisible(NULL))
    id <- grDevices::dev.cur()
    key <- as.character(id)
    baseline[[key]] <<- NULL
    remember_normal(id)
    invisible(NULL)
  }
  new_base_page <- FALSE
  setHook("before.plot.new", function() {
    if (copying) return(invisible(NULL))
    new_base_page <<- grDevices::dev.cur() == 1L ||
      (isTRUE(graphics::par("page")) && !isTRUE(graphics::par("new")))
    if (new_base_page) save_page()
  }, action = "prepend")
  setHook("plot.new", function() {
    if (new_base_page) start_page()
    if (!copying && darwin && !nzchar(graphics::par("family"))) graphics::par(family = "AppleGothic")
  }, action = "prepend")
  setHook("before.grid.newpage", save_page, action = "prepend")
  setHook("grid.newpage", start_page, action = "prepend")
  if (darwin && isTRUE(capabilities("cairo"))) options(bitmapType = "cairo")

  result <- force(expr)
  for (id in grDevices::dev.list()) {
    grDevices::dev.set(id)
    save_page()
  }
  result$plots <- plots
  result
}
