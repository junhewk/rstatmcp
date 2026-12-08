library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$install_text()
check <- package_ns$check_code
stopifnot("try_code" %in% package_ns$tool_names(text, "darwin"),
          !"try_code" %in% package_ns$tool_names(text, "linux"),
          !"try_code" %in% package_ns$tool_names(text, "win32"))

rejected <- function(code, label = NULL) {
  problem <- tryCatch(check(code, text), error = identity)
  stopifnot(inherits(problem, "error"))
  if (!is.null(label)) stopifnot(grepl(label, conditionMessage(problem), fixed = TRUE))
}

for (call in c("system", "system2", "shell", "shell.exec", "pipe", "url", "download.file",
               "socketConnection", "file.choose", "install.packages", "source", "sys.source",
               "setwd", "unlink", "file.remove", "dyn.load", ".Internal", "quit", "q", "browseURL")) {
  rejected(paste0(call, "()"), call)
  rejected(paste0("f <- function(x) if (x) ", call, "()"), call)
  rejected(paste0("base::", call, "()"), call)
}
rejected('base::"system"("x")', "system")
rejected("f <- base:::system", "system")
for (package in c("curl", "httr", "httr2", "RCurl", "processx", "callr", "reticulate")) {
  rejected(paste0(package, "::f()"), package)
  rejected(paste0("library(", package, ")"), package)
  rejected(paste0("requireNamespace(", package_ns$r_value(package), ")"), package)
}
for (path in c("/var/file", "/two words/file", "~/file", "~\\file", "C:/file",
               "C:\\file", "\\\\share\\file", "file:///file")) {
  rejected(paste0("print(", package_ns$r_value(path), "); data"))
}
for (string in c("/", "~", "~user/file", " /tmp/file", "/single", "\\d+")) {
  stopifnot(identical(check(paste0("paste(", package_ns$r_value(string), ", data)"), text), character()))
}
syntax <- "data +"
parse_error <- tryCatch(parse(text = syntax, keep.source = FALSE, encoding = "UTF-8"), error = identity)
stopifnot(identical(conditionMessage(tryCatch(check(syntax, text), error = identity)),
                    conditionMessage(parse_error)))
rejected("# comment")
long_code <- paste0("data #", strrep("x", 29994L))
stopifnot(identical(check(long_code, text), character()))
rejected(paste0(long_code, "x"))

for (code in c('print("data")', "1 # data", "x$data", "utils::data(iris)", "quote(data)")) {
  rejected(code, "data")
}
for (code in c("data <- iris", "data = iris", "iris -> data", "data <<- iris",
               'assign("data", iris)', 'base::assign(value = iris, x = "data")',
               "data <- obj$data", "data <- quote(data)")) {
  rejected(paste("nrow(data)", code, sep = "\n"), "data")
}
rejected(paste0("nrow(data) # ", package_ns$practice_marker), "get_practice_data")
for (code in c("data <- subset(data, TRUE)", "data = subset(data, TRUE)", "subset(data, TRUE) -> data",
               "data$flag <- TRUE", 'base::assign(value = subset(data, TRUE), x = "data")',
               'nrow(base::get("data"))')) {
  invisible(check(code, text))
}

packages <- check(paste(
  'suppressPackageStartupMessages(library(dplyr)); other <- function(keep) data[, "score"]',
  'base::require(quietly = TRUE, package = "ggplot2")',
  'requireNamespace("survival", quietly = TRUE)',
  'ggplot(data, aes(x = score)); dplyr::summarise(data, mean(score)); survival::Surv(time, event)',
  'write.csv(other(), "results/summary.csv")',
  sep = "\n"
), text)
stopifnot(identical(packages, c("dplyr", "ggplot2", "base", "survival")))
for (invalid in list(list("bad-name"), list("a"), list("ends."), list(1L), list("a\n"),
                     list(package = "valid"), "valid")) {
  stopifnot(inherits(tryCatch(package_ns$check_packages(invalid, text), error = identity), "error"))
}
