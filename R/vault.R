vault_path <- function(queue) file.path(dirname(queue), "vault", "data.bin")

vault_error <- function(text) {
  stop(errorCondition(text$vault_error, class = "rstatmcp_vault_invalid"))
}

vault_integer <- function(value) writeBin(as.integer(value), raw(), size = 4L, endian = "big")

vault_id <- function(id, text) {
  if (!is_json_string(id) || !grepl("^[A-Za-z0-9-]{1,64}\\z", id, perl = TRUE)) vault_error(text)
  value <- charToRaw(id)
  c(value, raw(64L - length(value)))
}

vault_keys <- function(password, salt, rounds) {
  keys <- openssl::bcrypt_pbkdf(charToRaw(enc2utf8(password)), salt, rounds = rounds, size = 64L)
  list(encryption = keys[1:32], authentication = keys[33:64])
}

encrypt_vault <- function(bytes, filename, id, password, text) {
  rounds <- 128L
  salt <- openssl::rand_bytes(16L)
  iv <- openssl::rand_bytes(16L)
  keys <- vault_keys(password, salt, rounds)
  name <- charToRaw(enc2utf8(filename))
  if (!length(name) || length(name) > 4096L) vault_error(text)
  plaintext <- c(vault_integer(length(name)), name, bytes)
  ciphertext <- as.vector(openssl::aes_cbc_encrypt(plaintext, key = keys$encryption, iv = iv), "raw")
  # Magic (8), version (1), rounds (4), id (64), salt (16), IV (16), then ciphertext and MAC.
  payload <- c(charToRaw("RSTATMCP"), as.raw(1L), vault_integer(rounds), vault_id(id, text),
               salt, iv, ciphertext)
  c(payload, as.vector(openssl::sha256(payload, key = keys$authentication), "raw"))
}

vault_parts <- function(bytes, id, text) {
  size <- length(bytes)
  if (size < 157L || (size - 141L) %% 16L != 0L ||
      !identical(bytes[1:8], charToRaw("RSTATMCP")) || bytes[[9L]] != as.raw(1L) ||
      !identical(bytes[14:77], vault_id(id, text))) vault_error(text)
  rounds <- readBin(bytes[10:13], "integer", size = 4L, endian = "big", n = 1L)
  if (is.na(rounds) || rounds < 16L || rounds > 1024L) vault_error(text)
  list(rounds = rounds, payload = bytes[seq_len(size - 32L)],
       tag = bytes[(size - 31L):size])
}

decrypt_vault <- function(parts, password, text) {
  tryCatch({
    payload <- parts$payload
    keys <- vault_keys(password, payload[78:93], parts$rounds)
    tag <- openssl::sha256(payload, key = keys$authentication)
    if (sum(bitwXor(as.integer(tag), as.integer(parts$tag))) != 0L) vault_error(text)
    plaintext <- openssl::aes_cbc_decrypt(payload[110:length(payload)], key = keys$encryption, iv = payload[94:109])
    if (length(plaintext) < 5L) vault_error(text)
    name_size <- readBin(plaintext[1:4], "integer", size = 4L, endian = "big", n = 1L)
    if (is.na(name_size) || name_size < 1L || name_size > 4096L ||
        name_size + 4L >= length(plaintext)) vault_error(text)
    end <- name_size + 4L
    list(name = utf8_text(plaintext[5:end]), bytes = plaintext[-seq_len(end)])
  }, error = function(error) vault_error(text))
}

private_file_mode <- function() if (.Platform$OS.type == "windows") NULL else "0600"

save_vault <- function(queue, encrypted, dataset, text) {
  path <- vault_path(queue)
  ensure_directory(dirname(path), text)
  incoming <- tempfile(".incoming-vault-", tmpdir = dirname(path))
  on.exit(unlink(incoming, expand = FALSE))
  write_atomic(incoming, encrypted, text, mode = private_file_mode())
  replacing <- file.exists(path)
  backup <- tempfile(".previous-vault-", tmpdir = dirname(path))
  on.exit(unlink(backup, expand = FALSE), add = TRUE)
  if (replacing && !suppressWarnings(file.link(path, backup)) && !file.copy(path, backup)) {
    stop(simpleError(text$vault_save_failed))
  }
  suspendInterrupts({
    if (!suppressWarnings(file.rename(incoming, path))) stop(simpleError(text$vault_save_failed))
    tryCatch(write_dataset(dataset, queue, text), error = function(error) {
      restored <- if (replacing) suppressWarnings(file.rename(backup, path)) else unlink(path, expand = FALSE) == 0L
      if (!restored) {
        # Keep the backup available if the filesystem also refused the rollback.
        backup <<- character()
        stop(simpleError(text$vault_save_failed))
      }
      stop(error)
    })
  })
}

ask_vault_password <- function(ask, prompt) {
  value <- tryCatch(suppressWarnings(ask(prompt)), error = function(error) NULL)
  if (is_json_string(value) && nzchar(value)) value
}

new_vault_password <- function(text, ask) {
  for (attempt in seq_len(3L)) {
    password <- ask_vault_password(ask, text$vault_new_password)
    if (is.null(password)) return(NULL)
    if (nchar(password) < 8L) {
      cat(text$vault_short_password, "\n", sep = "")
      next
    }
    confirmation <- ask_vault_password(ask, text$vault_confirm_password)
    if (is.null(confirmation)) return(NULL)
    if (identical(enc2utf8(password), enc2utf8(confirmation))) return(password)
    cat(text$vault_password_mismatch, "\n", sep = "")
  }
  NULL
}

review_vault_data <- function(queue, dataset, session, text, ask) {
  if (identical(session$id, dataset$id)) return(session$data)
  if (isTRUE(session$deferred)) return(NULL)
  path <- vault_path(queue)
  if (!file.exists(path)) stop(simpleError(text$vault_missing))
  encrypted <- tryCatch(suppressWarnings(read_file_bytes(path)), error = function(error) vault_error(text))
  parts <- vault_parts(encrypted, dataset$id, text)
  for (attempt in seq_len(3L)) {
    password <- ask_vault_password(ask, text$vault_password)
    if (is.null(password)) break
    original <- tryCatch(decrypt_vault(parts, password, text), rstatmcp_vault_invalid = function(error) NULL)
    rm(password)
    if (!is.null(original)) {
      labels <- dataset_text(dataset, text)
      raw <- read_csv_bytes(original$bytes, labels)
      data <- restore_dataset(raw, dataset$columns, labels, dataset$person_key)
      session$confirmation <- if (!is.null(dataset$confirmation_people)) {
        !exploration_rows(person_keys(raw, dataset$person_key))
      }
      rm(original, raw)
      session$data <- data
      session$id <- dataset$id
      return(data)
    }
    cat(text$vault_error, "\n", sep = "")
  }
  session$deferred <- TRUE
  NULL
}

dataset_text <- function(dataset, text) {
  # Use the saved names and category labels when reopening the original CSV.
  keys <- c("column_prefix", "other_category")
  labels <- dataset$labels
  if (is.null(labels)) labels <- user_text("ko")
  text[keys] <- labels[keys]
  text
}
