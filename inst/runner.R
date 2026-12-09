local({
  args <- commandArgs(trailingOnly = TRUE)
  work <- args[[1L]]
  practice <- identical(args[[2L]], "practice")
  text <- jsonlite::read_json(file.path(work, "settings.json"))
  count <- function(value) format(value, big.mark = ",", trim = TRUE, scientific = FALSE, decimal.mark = ".")
  default_device <- function(filename = "plot%02d.png", width = 1600L, height = 1200L, res = 200L, ...) {
    grDevices::png(filename, width, height, res = res, ...)
  }
  if (isTRUE(text$korean_font)) {
    # Quartz ignores the device font and draws Korean text as boxes; cairo uses it.
    grDevices::X11.options(family = "AppleGothic")
    cairo <- tryCatch({
      grDevices::png(tempfile(fileext = ".png"), type = "cairo")
      grDevices::dev.off()
      TRUE
    }, error = function(error) FALSE, warning = function(warning) FALSE)
    if (cairo) {
      options(bitmapType = "cairo")
    } else {
      setHook("before.plot.new", function(...) {
        if (identical(names(grDevices::dev.cur()), "quartz_off_screen")) graphics::par(family = "AppleGothic")
      })
    }
  }

  output <- file("output.txt", open = "wt", encoding = "UTF-8")
  output_depth <- sink.number()
  sink(output)
  sink(output, type = "message")
  options(warn = 1L, device = default_device)
  index <- 0L
  result <- tryCatch({
    input <- file("stdin", "rb")
    data <- tryCatch(unserialize(input), finally = close(input))
    header <- if (practice) sprintf(text$practice_run_header, count(nrow(data))) else
      sprintf(text$real_run_header, count(nrow(data)), count(ncol(data)), text$scope)
    cat(header, "\n", sep = "")
    workspace <- list2env(list(data = data), parent = globalenv())

    code <- file.path(work, "code.R")
    expressions <- parse(text = readLines(code, encoding = "UTF-8", warn = FALSE),
                         keep.source = FALSE, encoding = "UTF-8")
    for (index in seq_along(expressions)) {
      value <- withVisible(eval(expressions[[index]], envir = workspace))
      if (value$visible) {
        print(value$value)
      }
    }
    grDevices::graphics.off()
    list(ok = TRUE)
  }, error = function(error) list(ok = FALSE, expression = index, message = conditionMessage(error)))
  try(grDevices::graphics.off(), silent = TRUE)
  sink(type = "message")
  while (sink.number() > output_depth) sink()
  close(output)
  jsonlite::write_json(result, file.path(work, "status.json"), auto_unbox = TRUE)
})
