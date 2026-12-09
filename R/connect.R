#' Connect a desktop AI app to R
#'
#' @description
#' Creates and opens a local installer for 'Claude Cowork' or 'ChatGPT Work'.
#' Choose Install in the app. If the ChatGPT plugin is already installed and
#' its tools fail, choose Uninstall in its \dQuote{...} menu, then Install.
#'
#' After installing, run `library(rstatmcp)` in an interactive R session and
#' save a dataset with [add_data()]. Keep Claude Desktop open while using
#' Cowork, or start a new Work conversation in ChatGPT. To check the
#' connection, ask the app to call its `describe_data` tool.
#'
#' @details
#' For ChatGPT, `connect()` asks for confirmation in an interactive R session
#' before it creates the installer files and updates
#' \file{~/.agents/plugins/marketplace.json}.
#'
#' The installed MCP server lists its tools on its own. It relays tool calls
#' to the newest listening R session over a local socket. Practice code,
#' output, and plots appear in that session. Keep real data out of the
#' listening workspace. Saving with [add_data()] refreshes a previously
#' installed ChatGPT launcher to use the current server. Run
#' `connect("Claude")` again to update the Claude installer.
#'
#' On Windows, `connect()` checks that the server starts and reports a
#' startup failure with the name of the Smart App Control setting.
#'
#' @param app Either `"Claude"` or `"ChatGPT"`. The default, `NULL`, opens a
#'   menu in an interactive R session.
#' @return Invisibly, the path to the Claude bundle or the ChatGPT
#'   installation link. Canceling the menu returns `NULL` invisibly.
#' @seealso [add_data()] to load data, [review()] to approve requests.
#' @export
#' @examples
#' if (interactive()) {
#'   connect()
#' }
connect <- function(app = NULL) {
  text <- user_text()
  apps <- c("Claude", "ChatGPT")
  if (is.null(app)) {
    if (!interactive()) {
      stop(text$app_required, call. = FALSE)
    }
    choice <- utils::menu(apps, title = text$menu)
    if (choice == 0L) {
      return(invisible(NULL))
    }
    app <- apps[[choice]]
  }
  if (!is_json_string(app) || !(app %in% apps)) {
    stop(text$invalid_app, call. = FALSE)
  }
  if (app == "ChatGPT") {
    if (!interactive()) stop(simpleError(text$chatgpt_interactive))
    if (!confirm_review(text$chatgpt_write_confirm, text)) return(invisible(NULL))
  }

  config <- installer_config(text)
  if (config$platform == "win32" && !server_starts(config$command)) {
    stop(simpleError(text$windows_server_blocked))
  }
  data_dir <- tools::R_user_dir(config$name, "data")
  if (app == "Claude") {
    target <- prepare_claude(config, data_dir)
    failed <- text$claude_open_failed
    install <- text$claude_install
    next_step <- text$claude_next
  } else {
    target <- prepare_chatgpt(config, data_dir, os_home(config))
    failed <- text$chatgpt_open_failed
    install <- text$chatgpt_install
    next_step <- text$chatgpt_next
  }
  steps <- if (open_installer(app, target, config$platform)) {
    c(install, next_step)
  } else {
    c(paste(failed, target), paste(install, next_step))
  }
  cat(c(steps, text$ask_for_check), sep = "\n")
  invisible(target)
}

server_starts <- function(command) {
  status <- tryCatch(suppressWarnings(system2(command, stdout = FALSE, stderr = FALSE)),
                     error = function(error) NA_integer_)
  isTRUE(status == 1L)
}

open_installer <- function(app, target, platform) {
  tryCatch({
    if (platform == "win32") {
      # shell.exec is only present in base R on Windows.
      launch <- get("shell.exec", envir = baseenv(), inherits = FALSE)
      launch(target)
      return(TRUE)
    }
    if (platform == "darwin") {
      bundle <- switch(app, Claude = "com.anthropic.claudefordesktop",
                       ChatGPT = "com.openai.codex")
      command <- "open"
      args <- c("-b", bundle, shQuote(target))
    } else {
      command <- "xdg-open"
      args <- shQuote(target)
    }
    system2(command, args, stdout = FALSE, stderr = FALSE) == 0L
  }, error = function(error) FALSE, warning = function(warning) FALSE)
}
