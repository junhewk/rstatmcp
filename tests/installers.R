# R CMD check sets a relative R_TESTS file that child R processes cannot find.
Sys.unsetenv("R_TESTS")

library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$user_text("en")
ai <- package_ns$ai_text()
current_config <- package_ns$installer_config(text)
config <- current_config
name <- config$name
windows <- config$platform == "win32"

quote <- if (windows) "'quote'" else "'single' \"double\""
utf8_locale <- isTRUE(l10n_info()[["UTF-8"]])
directory_name <- if (utf8_locale) "\ud55c\uae00" else "install"
root <- tempfile(paste0(directory_name, " ", quote, " %2F "))
stopifnot(dir.create(root))
root <- normalizePath(root, winslash = "/", mustWork = TRUE)
config$command <- file.path(root, "R script")
locale <- if (windows) "" else config$env$LANG
config$launcher <- package_ns$launcher_source(
  name, file.path(root, "previous R library"), file.path(root, "previous jsonlite library"), locale
)

read_bytes <- function(path) readBin(path, "raw", n = file.size(path))

expect_error <- function(expr, expected, prefix = FALSE) {
  problem <- tryCatch({
    force(expr)
    NULL
  }, error = identity)
  stopifnot(inherits(problem, "error"))
  if (utf8_locale) {
    actual <- conditionMessage(problem)
    stopifnot(if (prefix) startsWith(actual, expected) else identical(actual, expected))
  }
}

actual_text <- package_ns$user_text()
noninteractive_connect <- connect
environment(noninteractive_connect) <- list2env(list(interactive = function() FALSE), parent = package_ns)
expect_error(noninteractive_connect(), actual_text$app_required)
expect_error(noninteractive_connect("other"), actual_text$invalid_app)
expect_error(noninteractive_connect("ChatGPT"), actual_text$chatgpt_interactive)

local({
  calls <- character()
  approved <- FALSE
  ask <- connect
  environment(ask) <- list2env(list(
    interactive = function() TRUE,
    confirm_review = function(prompt, text) {
      stopifnot(identical(prompt, actual_text$chatgpt_write_confirm),
                grepl("~/.agents/plugins/marketplace.json", prompt, fixed = TRUE))
      calls <<- c(calls, "confirm")
      approved
    },
    installer_config = function(...) {
      calls <<- c(calls, "config")
      current_config
    },
    os_home = function(config) root,
    prepare_chatgpt = function(config, data_dir, home) {
      calls <<- c(calls, "prepare")
      stopifnot(identical(home, root))
      "codex://test"
    },
    open_installer = function(app, target, platform) {
      calls <<- c(calls, "open")
      TRUE
    }
  ), parent = package_ns)
  stopifnot(is.null(ask("ChatGPT")), identical(calls, "confirm"))
  approved <- TRUE
  calls <- character()
  steps <- utils::capture.output(link <- ask("ChatGPT"))
  stopifnot(identical(link, "codex://test"), length(steps) == 3L,
            identical(calls, c("confirm", "config", "prepare", "open")))
})

# Stored ZIP entries preserve arbitrary bytes, including under a UTF-8 name when supported.
crc <- package_ns$crc32_bytes(charToRaw("123456789"))
stopifnot(identical(paste(sprintf("%02x", as.integer(rev(crc))), collapse = ""), "cbf43926"))
member <- paste0(directory_name, "/data ", quote, ".bin")
entries <- list("readme.txt" = charToRaw("stored\n"))
entries[[member]] <- as.raw(0:255)
archive <- file.path(root, "test.zip")
writeBin(package_ns$stored_zip(entries), archive)
extracted <- file.path(root, "extracted")
utils::unzip(archive, exdir = extracted, unzip = "internal")
for (file in names(entries)) {
  stopifnot(identical(read_bytes(file.path(extracted, file)), entries[[file]]))
}

# A Claude reinstall updates its version and keeps the same entry point and runtime.
bundle <- package_ns$prepare_claude(config, root)
bundle_dir <- file.path(root, "bundle")
utils::unzip(bundle, exdir = bundle_dir, unzip = "internal")
manifest_path <- file.path(bundle_dir, "manifest.json")
manifest <- package_ns$read_json_file(manifest_path)
stopifnot(identical(manifest$manifest_version, "0.3"), identical(manifest$name, name),
          identical(manifest$description, ai$description),
          identical(manifest$compatibility$platforms, list(config$platform)),
          identical(manifest$server$type, "binary"),
          identical(manifest$server$entry_point, "server/launcher.R"),
          identical(manifest$server$mcp_config$command, config$command),
          identical(manifest$server$mcp_config$args,
                    list("--vanilla", "${__dirname}/server/launcher.R")),
          identical(manifest$server$mcp_config$env, config$env),
          identical(read_bytes(file.path(bundle_dir, manifest$server$entry_point)),
                    charToRaw(config$launcher)))
stopifnot(identical(package_ns$prepare_claude(config, root), bundle))
utils::unzip(bundle, exdir = bundle_dir, unzip = "internal", overwrite = TRUE)
stopifnot(utils::compareVersion(package_ns$read_json_file(manifest_path)$version, manifest$version) > 0L)

# Create the personal catalog and register a plugin whose data folder is under home.
home <- file.path(root, "home")
stopifnot(dir.create(home))
catalog_path <- file.path(home, ".agents", "plugins", "marketplace.json")
data_dir <- file.path(home, "R data 'local'", name)
korean_config <- config
korean_config$text <- package_ns$user_text("ko")
link <- package_ns$prepare_chatgpt(korean_config, data_dir, home)
catalog <- package_ns$read_json_file(catalog_path)
if (!windows) {
  stopifnot(file.mode(catalog_path) == as.octmode("0600"))
}
relative <- paste0("./R data 'local'/", name, "/chatgpt/", name)
stopifnot(identical(catalog$name, "personal"), length(catalog$plugins) == 1L,
          identical(catalog$plugins[[1L]]$name, name),
          identical(catalog$plugins[[1L]]$source, list(source = "local", path = relative)))
link_prefix <- paste0("codex://plugins/", name, "?marketplacePath=")
winslash <- if (windows) "\\" else "/"
marketplace_path <- normalizePath(catalog_path, winslash = winslash, mustWork = TRUE)
stopifnot(startsWith(link, link_prefix), grepl("%252F", link, fixed = TRUE),
          identical(utils::URLdecode(substring(link, nchar(link_prefix) + 1L)), marketplace_path))

plugin_dir <- file.path(home, substring(relative, 3L))
plugin_manifest <- file.path(plugin_dir, ".codex-plugin", "plugin.json")
plugin <- package_ns$read_json_file(plugin_manifest)
mcp_path <- file.path(plugin_dir, ".mcp.json")
mcp_bytes <- read_bytes(mcp_path)
mcp <- package_ns$read_json_file(mcp_path)$mcpServers[[name]]
run_dir <- file.path(data_dir, "chatgpt", "run")
script <- if (windows) "run.cmd" else "run.sh"
script_path <- file.path(run_dir, script)
launcher_path <- file.path(run_dir, "launcher.R")
script_before <- read_bytes(script_path)
launcher_before <- read_bytes(launcher_path)
command <- if (windows) "cmd.exe" else "/bin/sh"
runner_args <- function(path) {
  path <- normalizePath(path, winslash = winslash, mustWork = TRUE)
  if (windows) list("/d", "/c", path) else list(path)
}
stopifnot(identical(plugin$mcpServers, "./.mcp.json"), identical(plugin$skills, "./skills/"),
          identical(plugin$interface, list(displayName = name, shortDescription = ai$description,
                                          developerName = config$author$name, category = "Productivity",
                                          defaultPrompt = list(ai$default_prompt))),
          identical(mcp$type, "stdio"), identical(mcp$command, command),
          identical(mcp$args, runner_args(script_path)), !("cwd" %in% names(mcp)),
          identical(mcp$env, config$env), mcp$startup_timeout_sec == 10L,
          identical(launcher_before, charToRaw(config$launcher)),
          !file.exists(file.path(plugin_dir, "launcher.R")),
          all(c(ai$skill_instructions, ai$language_rule) %in%
              readLines(file.path(plugin_dir, "skills", name, "SKILL.md"), encoding = "UTF-8")))

manifest_before <- read_bytes(plugin_manifest)
package_ns$refresh_chatgpt_runner(data_dir, home, text)
stopifnot(identical(read_bytes(launcher_path), charToRaw(current_config$launcher)),
          identical(read_bytes(script_path), package_ns$chatgpt_runner(current_config, run_dir)$bytes),
          identical(read_bytes(mcp_path), mcp_bytes), identical(read_bytes(plugin_manifest), manifest_before))
usage <- package_ns$chatgpt_runner(current_config, run_dir)$usage
stopifnot(all(usage %in% readLines(file.path(plugin_dir, "skills", name, "SKILL.md"), encoding = "UTF-8")),
          all(paste(if (windows) "rem" else "#", usage) %in% readLines(script_path, encoding = "UTF-8")))
stamp <- Sys.time() - 600
stopifnot(Sys.setFileTime(c(launcher_path, script_path), stamp))
unchanged <- file.mtime(c(launcher_path, script_path))
package_ns$refresh_chatgpt_runner(data_dir, home, text)
stopifnot(identical(file.mtime(c(launcher_path, script_path)), unchanged))

# The second connect refreshes R paths while the MCP configuration stays byte-identical.
stopifnot(identical(package_ns$prepare_chatgpt(current_config, data_dir, home), link),
          identical(package_ns$read_json_file(catalog_path), catalog),
          identical(read_bytes(mcp_path), mcp_bytes),
          !identical(read_bytes(script_path), script_before),
          !identical(read_bytes(launcher_path), launcher_before),
          identical(read_bytes(launcher_path), charToRaw(current_config$launcher)),
          utils::compareVersion(package_ns$read_json_file(plugin_manifest)$version, plugin$version) > 0L)

check_chatgpt_launcher <- function(mcp, root, name) {
  input <- file.path(root, "work.stdin")
  output <- file.path(root, "work.stdout")
  errors <- file.path(root, "work.stderr")
  request <- paste0('{"jsonrpc":"2.0","id":1,"method":"initialize",',
                    '"params":{"protocolVersion":"2024-11-05","capabilities":{},',
                    '"clientInfo":{"name":"installer-test","version":"1.0.0"}}}', "\n")
  writeBin(charToRaw(request), input)
  previous <- setwd(root)
  on.exit(setwd(previous))
  args <- vapply(mcp$args, shQuote, character(1L), type = "sh")
  env <- paste0(names(mcp$env), "=", vapply(mcp$env, shQuote, character(1L), type = "sh"))
  status <- system2(mcp$command, args, env = env, stdin = input, stdout = output,
                    stderr = errors, timeout = mcp$startup_timeout_sec)
  if (status != 0L) {
    stop(paste(readLines(errors, warn = FALSE), collapse = "\n"), call. = FALSE)
  }
  response <- package_ns$read_json_file(output)
  stopifnot(length(readLines(output)) == 1L, file.size(errors) == 0L, response$id == 1L,
            identical(response$result$protocolVersion, "2024-11-05"),
            identical(response$result$serverInfo$name, name))
}

if (!windows) {
  # Start using the first connect's config and the second connect's launcher.
  check_chatgpt_launcher(mcp, root, name)
}

# Inspect the Windows batch file as bytes on any host.
windows_home <- file.path(root, "windows")
stopifnot(dir.create(windows_home))
windows_data <- file.path(windows_home, "data")
windows_config <- config
windows_config$platform <- "win32"
windows_config$env <- package_ns$empty_object()
windows_config$command <- "C:/Program Files/R \ud55c\uae00 (50% & !)/bin/Rscript.exe"
windows_config$launcher <- package_ns$launcher_source(name, "C:/R/library", "C:/R/jsonlite", "")
package_ns$prepare_chatgpt(windows_config, windows_data, windows_home)
batch_path <- file.path(windows_data, "chatgpt", "run", "run.cmd")
batch_expected <- paste(c(
  "@echo off", "rem Without arguments, serves MCP over stdio.",
  paste("rem", package_ns$command_usage('"path\\to\\run.cmd"')),
  "setlocal DisableDelayedExpansion", 'set "ERRORLEVEL="', "chcp 65001 <nul >nul",
  paste0('set "', c("LC_ALL", "LC_COLLATE", "LC_CTYPE", "LC_MONETARY", "LC_NUMERIC", "LC_TIME", "LANG"), '="'),
  paste0('set "RSTATMCP_INBOX=', package_ns$request_inbox(text, "win32"), '"'),
  '"C:\\Program Files\\R \ud55c\uae00 (50%% & !)\\bin\\Rscript.exe" --vanilla "%~dp0launcher.R" %*',
  "exit /b %errorlevel%", ""
), collapse = "\r\n")
stopifnot(identical(read_bytes(batch_path), charToRaw(enc2utf8(batch_expected))))
windows_mcp <- package_ns$read_json_file(file.path(windows_data, "chatgpt", name, ".mcp.json"))$mcpServers[[name]]
absolute_batch <- chartr("/", "\\", normalizePath(batch_path, winslash = "/", mustWork = TRUE))
stopifnot(identical(windows_mcp$command, "cmd.exe"),
          identical(windows_mcp$args, list("/d", "/c", absolute_batch)), !("cwd" %in% names(windows_mcp)))

worker_dir <- file.path(windows_home, "worker")
stopifnot(dir.create(worker_dir))
invisible(package_ns$worker_command(worker_dir, windows_home, "win32", windows_home, text,
                                    practice = FALSE, korean_font = FALSE))
worker_batch <- package_ns$read_json_text(file.path(worker_dir, "run.cmd"))
stopifnot("chcp 65001 <nul >nul" %in% strsplit(worker_batch, "\r\n", fixed = TRUE)[[1L]])

# A similarly prefixed directory outside home uses the fallback. Preserve unknown catalog values.
shared_home <- file.path(root, "shared")
shared_path <- file.path(shared_home, ".agents", "plugins", "marketplace.json")
stopifnot(dir.create(dirname(shared_path), recursive = TRUE))
large_points <- "[12.375,9007199254740991,9007199254740992,9007199254740993]"
existing_json <- paste0(
  '{"name":"custom catalog","settings":{"future":[{},[],null,12.375,true],',
  '"plugins":[{"name":"nested"}],"label":"', "\ud55c\uae00", ' \\"plugins\\": [ ]"},',
  '"plu\\u0067ins":[{"name":"another-plugin","source":{"source":"local","path":"./other"},',
  '"future":{"points":', large_points, '}} ]}\n'
)
writeBin(charToRaw(enc2utf8(existing_json)), shared_path)
if (!windows) {
  stopifnot(Sys.chmod(shared_path, "0640", use_umask = FALSE))
}
existing <- package_ns$read_json_file(shared_path)
outside <- paste0(shared_home, "-outside")
package_ns$prepare_chatgpt(config, outside, shared_home)
updated <- package_ns$read_json_file(shared_path)
if (!windows) {
  stopifnot(file.mode(shared_path) == as.octmode("0640"))
}
fallback <- paste0("./.", name)
fallback_run_dir <- file.path(shared_home, paste0(".", name, "-run"))
fallback_mcp <- package_ns$read_json_file(file.path(shared_home, fallback, ".mcp.json"))$mcpServers[[name]]
stopifnot(!dir.exists(outside), identical(updated$name, existing$name),
          identical(updated$settings, existing$settings), length(updated$plugins) == 2L,
          identical(updated$plugins[[1L]], existing$plugins[[1L]]),
          identical(updated$plugins[[2L]]$source$path, fallback),
          file.exists(file.path(fallback_run_dir, script), file.path(fallback_run_dir, "launcher.R")),
          identical(fallback_mcp$args, runner_args(file.path(fallback_run_dir, script))),
          !("cwd" %in% names(fallback_mcp)),
          file.exists(file.path(shared_home, fallback, ".codex-plugin", "plugin.json")))
updated_bytes <- read_bytes(shared_path)
stopifnot(grepl(large_points, rawToChar(updated_bytes), fixed = TRUE, useBytes = TRUE))
package_ns$refresh_chatgpt_runner(outside, shared_home, text)
stopifnot(!dir.exists(outside), identical(read_bytes(shared_path), updated_bytes),
          identical(read_bytes(file.path(fallback_run_dir, script)),
                    package_ns$chatgpt_runner(current_config, fallback_run_dir)$bytes))
package_ns$prepare_chatgpt(config, outside, shared_home)
stopifnot(identical(read_bytes(shared_path), updated_bytes))

for (invalid in c('{"not valid JSON"', '{"name":"personal","plugins":{}}')) {
  bytes <- charToRaw(invalid)
  writeBin(bytes, shared_path)
  expect_error(package_ns$prepare_chatgpt(config, outside, shared_home), text$invalid_catalog, prefix = TRUE)
  stopifnot(identical(read_bytes(shared_path), bytes))
}

# Only the top-level plugins array should change, even with lookalikes in the original text.
empty_catalog <- paste0(
  '{"name":"empty catalog","settings":{"plugins":[{"name":"nested"}],',
  '"label":"literal \\"plugins\\": [ { ] }"},"plugins":[  \t  ]}\n'
)
bytes <- charToRaw(empty_catalog)
writeBin(bytes, shared_path)
expected <- package_ns$read_json_file(shared_path)
expected$plugins <- list(updated$plugins[[2L]])

# Simulate a valid JSON edit that appends our entry and also changes the catalog's name.
prepare_with_wrong_edit <- package_ns$prepare_chatgpt
environment(prepare_with_wrong_edit) <- list2env(list(
  append_catalog_plugin = function(catalog, entry) {
    sub('"empty catalog"', '"changed catalog"', package_ns$append_catalog_plugin(catalog, entry), fixed = TRUE)
  }
), parent = package_ns)
expect_error(prepare_with_wrong_edit(config, outside, shared_home), text$invalid_catalog, prefix = TRUE)
stopifnot(identical(read_bytes(shared_path), bytes))

package_ns$prepare_chatgpt(config, outside, shared_home)
stopifnot(identical(package_ns$read_json_file(shared_path), expected))
