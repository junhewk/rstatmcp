library(resultgate)
gate <- asNamespace("resultgate")
text <- gate$install_text()
config <- gate$installer_config(text)
name <- config$name

quote <- if (.Platform$OS.type == "windows") "'quote'" else "'single' \"double\""
utf8_locale <- isTRUE(l10n_info()[["UTF-8"]])
directory_name <- if (utf8_locale) "\ud55c\uae00" else "install"
root <- tempfile(paste0(directory_name, " ", quote, " %2F "))
stopifnot(dir.create(root))
root <- normalizePath(root, winslash = "/", mustWork = TRUE)
config$command <- file.path(root, "R script")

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

expect_error(connect(), text$app_required)
expect_error(connect("other"), text$invalid_app)

# Stored ZIP entries preserve arbitrary bytes, including under a UTF-8 name when supported.
crc <- gate$crc32_bytes(charToRaw("123456789"))
stopifnot(identical(paste(sprintf("%02x", as.integer(rev(crc))), collapse = ""), "cbf43926"))
member <- paste0(directory_name, "/data ", quote, ".bin")
entries <- list("readme.txt" = charToRaw("stored\n"))
entries[[member]] <- as.raw(0:255)
archive <- file.path(root, "test.zip")
writeBin(gate$stored_zip(entries), archive)
extracted <- file.path(root, "extracted")
utils::unzip(archive, exdir = extracted, unzip = "internal")
for (file in names(entries)) {
  stopifnot(identical(read_bytes(file.path(extracted, file)), entries[[file]]))
}

# A Claude reinstall updates its version and keeps the same entry point and runtime.
bundle <- gate$prepare_claude(config, root)
bundle_dir <- file.path(root, "bundle")
utils::unzip(bundle, exdir = bundle_dir, unzip = "internal")
manifest_path <- file.path(bundle_dir, "manifest.json")
manifest <- gate$read_json_file(manifest_path)
stopifnot(identical(manifest$manifest_version, "0.3"), identical(manifest$name, name),
          identical(manifest$compatibility$platforms, list(config$platform)),
          identical(manifest$server$type, "binary"),
          identical(manifest$server$entry_point, "server/launcher.R"),
          identical(manifest$server$mcp_config$command, config$command),
          identical(manifest$server$mcp_config$args,
                    list("--vanilla", "${__dirname}/server/launcher.R")),
          identical(manifest$server$mcp_config$env, config$env),
          identical(read_bytes(file.path(bundle_dir, manifest$server$entry_point)),
                    charToRaw(config$launcher)))
stopifnot(identical(gate$prepare_claude(config, root), bundle))
utils::unzip(bundle, exdir = bundle_dir, unzip = "internal", overwrite = TRUE)
stopifnot(utils::compareVersion(gate$read_json_file(manifest_path)$version, manifest$version) > 0L)

# Create the personal catalog and register a plugin whose data folder is under home.
home <- file.path(root, "home")
stopifnot(dir.create(home))
catalog_path <- file.path(home, ".agents", "plugins", "marketplace.json")
data_dir <- file.path(home, "R data 'local'", name)
link <- gate$prepare_chatgpt(config, data_dir, home)
catalog <- gate$read_json_file(catalog_path)
if (config$platform != "win32") {
  stopifnot(file.mode(catalog_path) == as.octmode("0600"))
}
relative <- paste0("./R data 'local'/", name, "/chatgpt/", name)
stopifnot(identical(catalog$name, "personal"), length(catalog$plugins) == 1L,
          identical(catalog$plugins[[1L]]$name, name),
          identical(catalog$plugins[[1L]]$source, list(source = "local", path = relative)))
link_prefix <- paste0("codex://plugins/", name, "?marketplacePath=")
winslash <- if (config$platform == "win32") "\\" else "/"
marketplace_path <- normalizePath(catalog_path, winslash = winslash, mustWork = TRUE)
stopifnot(startsWith(link, link_prefix), grepl("%252F", link, fixed = TRUE),
          identical(utils::URLdecode(substring(link, nchar(link_prefix) + 1L)), marketplace_path))

plugin_dir <- file.path(home, substring(relative, 3L))
plugin_manifest <- file.path(plugin_dir, ".codex-plugin", "plugin.json")
plugin <- gate$read_json_file(plugin_manifest)
mcp <- gate$read_json_file(file.path(plugin_dir, ".mcp.json"))$mcpServers[[name]]
stopifnot(identical(plugin$mcpServers, "./.mcp.json"), identical(plugin$skills, "./skills/"),
          identical(plugin$interface, list(displayName = name, shortDescription = text$description,
                                          developerName = config$author$name, category = "Productivity",
                                          defaultPrompt = list(text$default_prompt))),
          identical(mcp$type, "stdio"), identical(mcp$command, config$command),
          identical(mcp$args, list("--vanilla", "./launcher.R")), identical(mcp$cwd, "."),
          identical(mcp$env, config$env), is.numeric(mcp$startup_timeout_sec),
          identical(read_bytes(file.path(plugin_dir, "launcher.R")), charToRaw(config$launcher)),
          text$instructions %in% readLines(file.path(plugin_dir, "skills", name, "SKILL.md"),
                                          encoding = "UTF-8"))
stopifnot(identical(gate$prepare_chatgpt(config, data_dir, home), link),
          identical(gate$read_json_file(catalog_path), catalog),
          utils::compareVersion(gate$read_json_file(plugin_manifest)$version, plugin$version) > 0L)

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
if (config$platform != "win32") {
  stopifnot(Sys.chmod(shared_path, "0640", use_umask = FALSE))
}
existing <- gate$read_json_file(shared_path)
outside <- paste0(shared_home, "-outside")
gate$prepare_chatgpt(config, outside, shared_home)
updated <- gate$read_json_file(shared_path)
if (config$platform != "win32") {
  stopifnot(file.mode(shared_path) == as.octmode("0640"))
}
fallback <- paste0("./.", name)
stopifnot(!dir.exists(outside), identical(updated$name, existing$name),
          identical(updated$settings, existing$settings), length(updated$plugins) == 2L,
          identical(updated$plugins[[1L]], existing$plugins[[1L]]),
          identical(updated$plugins[[2L]]$source$path, fallback),
          file.exists(file.path(shared_home, fallback, ".codex-plugin", "plugin.json")))
updated_bytes <- read_bytes(shared_path)
stopifnot(grepl(large_points, rawToChar(updated_bytes), fixed = TRUE, useBytes = TRUE))
gate$prepare_chatgpt(config, outside, shared_home)
stopifnot(identical(read_bytes(shared_path), updated_bytes))

for (invalid in c('{"not valid JSON"', '{"name":"personal","plugins":{}}')) {
  bytes <- charToRaw(invalid)
  writeBin(bytes, shared_path)
  expect_error(gate$prepare_chatgpt(config, outside, shared_home), text$invalid_catalog, prefix = TRUE)
  stopifnot(identical(read_bytes(shared_path), bytes))
}

# Only the top-level plugins array should change, even with lookalikes in the original text.
empty_catalog <- paste0(
  '{"name":"empty catalog","settings":{"plugins":[{"name":"nested"}],',
  '"label":"literal \\"plugins\\": [ { ] }"},"plugins":[  \t  ]}\n'
)
bytes <- charToRaw(empty_catalog)
writeBin(bytes, shared_path)
expected <- gate$read_json_file(shared_path)
expected$plugins <- list(updated$plugins[[2L]])

# Simulate a valid JSON edit that appends our entry and also changes the catalog's name.
prepare_with_wrong_edit <- gate$prepare_chatgpt
environment(prepare_with_wrong_edit) <- list2env(list(
  append_catalog_plugin = function(catalog, entry) {
    sub('"empty catalog"', '"changed catalog"', gate$append_catalog_plugin(catalog, entry), fixed = TRUE)
  }
), parent = gate)
expect_error(prepare_with_wrong_edit(config, outside, shared_home), text$invalid_catalog, prefix = TRUE)
stopifnot(identical(read_bytes(shared_path), bytes))

gate$prepare_chatgpt(config, outside, shared_home)
stopifnot(identical(gate$read_json_file(shared_path), expected))
