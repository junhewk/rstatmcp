library(rstatmcp)
package_ns <- asNamespace("rstatmcp")
text <- package_ns$user_text("en")
ai <- package_ns$ai_text()

check_vault <- function() {
  original_locale <- Sys.getlocale("LC_CTYPE")
  on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", original_locale)))
  if (!isTRUE(l10n_info()[["UTF-8"]])) suppressWarnings(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
  root <- tempfile("vault-test-")
  stopifnot(dir.create(root))
  queue <- file.path(root, "data", "queue")
  korean_name <- "\uc5f0\uad6c \uc6d0\ubcf8.csv"
  path <- file.path(root, if (isTRUE(l10n_info()[["UTF-8"]])) korean_name else "original.csv")
  password <- "\uc790\ub8cc \ube44\ubc00\ubc88\ud638 123"
  marker <- "PRIVATE_VAULT_VALUE"
  csv <- paste(c("score,patient_name,\ubc94\uc8fc",
                 paste(rep(1:12, each = 10L), marker, rep(c("\uac00", "\ub098"), each = 60L), sep = ","), ""),
               collapse = "\n")
  original <- iconv(enc2utf8(csv), from = "UTF-8", to = "CP949", toRaw = TRUE)[[1L]]
  writeBin(original, path)
  source_mode <- file.mode(path)

  files <- function(folder) list.files(folder, all.files = TRUE, recursive = TRUE, full.names = TRUE)
  before <- files(tempdir())
  select <- function(profiles, id, text) package_ns$prepare_dataset(profiles, id, text)
  input <- function() path
  ask <- function(prompt) password
  save <- function(..., add = package_ns$add_data_file) {
    invisible(utils::capture.output(add(queue, text, ...)))
  }
  save(choose_file = input, ask = ask, select = select)
  vault <- package_ns$vault_path(queue)
  metadata <- file.path(queue, "dataset.json")
  dataset <- package_ns$read_dataset(queue, text)
  switched <- package_ns$dataset_text(dataset, package_ns$user_text("ko"))
  stopifnot(identical(switched$column_prefix, text$column_prefix),
            identical(switched$other_category, text$other_category))
  legacy <- package_ns$dataset_text(list(columns = dataset$columns), text)
  stopifnot(identical(legacy$column_prefix, package_ns$user_text("ko")$column_prefix))
  cipher <- package_ns$read_file_bytes(vault)
  snapshot <- package_ns$read_file_bytes(metadata)
  original_file <- package_ns$vault_parts(cipher, dataset$id, text)
  opened <- package_ns$decrypt_vault(original_file, password, text)
  stopifnot(identical(opened$bytes, original), identical(opened$name, basename(path)),
            original_file$rounds == 128L,
            identical(package_ns$read_csv_bytes(opened$bytes, text), package_ns$read_data_csv(path, text)),
            !exists(".data_session", envir = package_ns, inherits = FALSE))
  if (.Platform$OS.type != "windows") stopifnot(file.mode(vault) == as.octmode("0600"))

  explicit_id <- "dataset-korean-test"
  korean_cipher <- package_ns$encrypt_vault(original, korean_name, explicit_id, password, text)
  korean <- package_ns$decrypt_vault(package_ns$vault_parts(korean_cipher, explicit_id, text), password, text)
  stopifnot(identical(korean, list(name = korean_name, bytes = original)))

  invalid <- function(value = cipher, id = dataset$id, key = password) {
    inherits(tryCatch(package_ns$decrypt_vault(package_ns$vault_parts(value, id, text), key, text),
                      error = identity), "rstatmcp_vault_invalid")
  }
  stopifnot(invalid(key = "wrong password"), invalid(id = "different-dataset"))
  for (offset in c(1L, 9L, 13L, 14L, 78L, 94L, 110L, length(cipher))) {
    changed <- cipher
    changed[[offset]] <- as.raw(bitwXor(as.integer(changed[[offset]]), 1L))
    stopifnot(invalid(changed))
  }

  preserved <- function() {
    stopifnot(identical(package_ns$read_file_bytes(vault), cipher),
              identical(package_ns$read_file_bytes(metadata), snapshot),
              identical(package_ns$read_file_bytes(path), original), identical(file.mode(path), source_mode))
  }
  save(choose_file = function() NULL)
  preserved()
  save(choose_file = input, ask = function(prompt) NULL)
  preserved()
  save(choose_file = input,
       ask = function(prompt) if (!identical(prompt, text$vault_confirm_password)) password)
  preserved()
  save(choose_file = input, ask = ask, select = function(...) NULL)
  preserved()
  interrupted <- tryCatch(save(choose_file = input, ask = ask,
                               select = function(...) stop("selection test error")), error = identity)
  stopifnot(inherits(interrupted, "error"))
  preserved()

  broken_commit <- package_ns$save_vault
  environment(broken_commit) <- list2env(list(write_dataset = function(...) stop("test write failure")),
                                        parent = package_ns)
  broken_add <- package_ns$add_data_file
  environment(broken_add) <- list2env(list(save_vault = broken_commit), parent = package_ns)
  failed <- tryCatch(save(choose_file = input, ask = ask, select = select, add = broken_add),
                     error = identity)
  stopifnot(inherits(failed, "error"))
  preserved()

  item <- package_ns$validated_request("run", list(code = "mean(data$score, na.rm = TRUE)",
                                                   summary = text$practice_range, packages = list()), dataset, text)
  scanned <- unique(c(files(file.path(root, "data")), setdiff(files(tempdir()), before)))
  after <- setdiff(scanned, path)
  stopifnot(!any(grepl("rstatmcp-vault-", after, fixed = TRUE)))
  for (secret in c(marker, basename(path), password)) {
    stopifnot(!any(vapply(after, function(file) {
      length(grepRaw(enc2utf8(secret), package_ns$read_file_bytes(file), fixed = TRUE)) > 0L
    }, logical(1L))))
  }

  if (identical(Sys.info()[["sysname"]], "Linux")) {
    id <- package_ns$enqueue_request(queue, item, text)
    pending <- package_ns$read_queue_request(queue, id, text)
    attempts <- 0L
    wrong <- function(prompt) {
      stopifnot(identical(prompt, text$vault_password))
      attempts <<- attempts + 1L
      "wrong password"
    }
    home <- file.path(root, "home")
    stopifnot(dir.create(home))
    invisible(utils::capture.output(result <- package_ns$review_item(
      pending, "run", queue, home, "linux", text, ask = wrong
    )))
    stopifnot(attempts == 3L, identical(result$state, "later"),
              !file.exists(package_ns$result_path(queue, id)),
              identical(package_ns$request_status(queue, id, ai), sprintf(ai$request_waiting, id)),
              !exists(".data_session", envir = package_ns, inherits = FALSE))
  }
  save(choose_file = input, ask = ask, select = select)
  updated <- package_ns$read_dataset(queue, text)
  stopifnot(!identical(updated$id, dataset$id),
            identical(package_ns$read_file_bytes(path), original),
            identical(file.mode(path), source_mode))
}

check_vault()
