library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
en <- package_ns$user_text("en")
ko <- package_ns$user_text("ko")
ai <- package_ns$ai_text()

placeholders <- function(value) {
  pattern <- "%(?:[0-9]+\\$)?[-+ #0]*(?:[0-9]+|\\*)?(?:\\.(?:[0-9]+|\\*))?[aAdieEfFgGosuxX%]"
  regmatches(value, gregexpr(pattern, value, perl = TRUE))[[1L]]
}

compare_text <- function(left, right) {
  stopifnot(identical(typeof(left), typeof(right)),
            identical(names(left), names(right)), length(left) == length(right))
  if (is.list(left)) {
    for (index in seq_along(left)) compare_text(left[[index]], right[[index]])
  } else {
    stopifnot(identical(placeholders(left), placeholders(right)))
  }
}
compare_text(en, ko)
stopifnot(length(placeholders(en$review_request)) == 2L,
          all(as.integer(charToRaw(paste(unlist(ai), collapse = ""))) < 128L),
          identical(ai$language_rule, "Answer in the user's language."))

language <- package_ns$session_language
stopifnot(identical(language(NULL, c("", "", "", ""), ""), "en"),
          identical(language(NULL, c("ko_KR:en", "C", "", ""), ""), "ko"),
          identical(language(NULL, c("en:ko", "ko_KR.UTF-8", "", ""), ""), "en"),
          identical(language(NULL, c("", "C.UTF-8", "ko_KR.UTF-8", ""), ""), "en"),
          identical(language("unknown", c("", "", "ko_KR.UTF-8", "en_US"), ""), "ko"),
          identical(language(NULL, c("", "", "", "ko_KR.UTF-8"), ""), "ko"),
          identical(language(NULL, rep("", 4L), "Korean_Korea.utf8"), "ko"),
          identical(language("en", c("ko_KR", "", "", ""), ""), "en"),
          identical(language("ko", c("C", "", "", ""), ""), "ko"))
check_option <- function() {
  previous <- options(rstatmcp.language = "ko")
  on.exit(options(previous))
  stopifnot(identical(package_ns$user_text(), ko))
}
check_option()

font <- package_ns$needs_korean_font
hangul <- "\ud55c\uae00"
stopifnot(!font("plot(1)", data.frame(score = 1), "en", "Darwin"),
          font("plot(1)", data.frame(score = 1), "ko", "Darwin"),
          font(paste0("plot(1, main = '", hangul, "')"), data.frame(score = 1), "en", "Darwin"),
          font("plot(data$group)", data.frame(group = factor(hangul)), "en", "Darwin"),
          !font(hangul, data.frame(group = factor(hangul)), "ko", "Linux"),
          !font(hangul, data.frame(group = factor(hangul)), "ko", "win32"))

home <- tempfile("localized-results-")
root <- package_ns$results_directory(home)
stopifnot(dir.create(root, recursive = TRUE))
utf8 <- isTRUE(l10n_info()[["UTF-8"]])
if (utf8) {
  old_practice <- file.path(root, "\uc5f0\uc2b5")
  old_log <- file.path(root, "\uae30\ub85d.csv")
  stopifnot(dir.create(old_practice))
  writeLines("Old practice", file.path(old_practice, "output.txt"))
  writeLines("Old log", old_log)
}

folder <- package_ns$create_practice_folder("Example", home, ko)
stopifnot(identical(basename(dirname(folder$path)), "practice"))
time <- as.POSIXct("2026-01-02 03:04:05", tz = "UTC")
package_ns$log_review(home, list(type = "packages", id = 1L), "decline", "declined", ko, time = time)
bytes <- package_ns$read_file_bytes(file.path(root, "log.csv"))
expected <- paste0(
  package_ns$audit_row(unlist(ko$log_headings)),
  package_ns$audit_row(c(format(time, "%Y-%m-%d %H:%M:%S %z"), "1", ko$packages_summary,
                        ko$decline, ko$log_outcomes$declined))
)
stopifnot(identical(package_ns$utf8_text(bytes[-(1:3)]), enc2utf8(expected)))
if (utf8) {
  stopifnot(identical(readLines(file.path(old_practice, "output.txt")), "Old practice"),
            identical(readLines(old_log), "Old log"))
}
