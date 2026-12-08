crc32_bytes <- function(bytes) {
  path <- tempfile()
  on.exit(unlink(path))

  gzip <- gzfile(path, open = "wb")
  tryCatch(writeBin(bytes, gzip), finally = close(gzip))

  input <- file(path, open = "rb")
  tryCatch({
    # The gzip trailer stores the CRC32, then the input size, in little endian.
    seek(input, where = -8L, origin = "end")
    readBin(input, "raw", n = 4L)
  }, finally = close(input))
}

zip_uint <- function(width, ...) {
  as.raw(outer(256 ^ (seq_len(width) - 1L), c(...), function(divisor, value) {
    (value %/% divisor) %% 256
  }))
}

stored_zip <- function(entries, modified = Sys.time(), executables = character()) {
  time <- as.POSIXlt(modified)
  year <- min(2107L, max(1980L, time$year + 1900L))
  dos_date <- (year - 1980L) * 512L + (time$mon + 1L) * 32L + time$mday
  dos_time <- time$hour * 2048L + time$min * 32L + floor(time$sec / 2L)
  version <- 20L
  utf8_names <- 0x0800L
  made_by_unix <- 3L * 256L + version

  offset <- 0
  local_entries <- central_entries <- vector("list", length(entries))
  for (index in seq_along(entries)) {
    member <- names(entries)[[index]]
    name <- charToRaw(enc2utf8(member))
    unix_file_mode <- (if (member %in% executables) 0x81ed else 0x81a4) * 65536
    content <- entries[[index]]
    size <- length(content)
    metadata <- c(zip_uint(2L, version, utf8_names, 0L, dos_time, dos_date),
                  crc32_bytes(content), zip_uint(4L, size, size),
                  zip_uint(2L, length(name), 0L))
    local <- c(zip_uint(4L, 0x04034b50), metadata, name, content)
    local_entries[[index]] <- local
    central_entries[[index]] <- c(zip_uint(4L, 0x02014b50), zip_uint(2L, made_by_unix),
                                  metadata, zip_uint(2L, 0L, 0L, 0L),
                                  zip_uint(4L, unix_file_mode, offset), name)
    offset <- offset + length(local)
  }

  directory <- do.call(c, central_entries)
  count <- length(entries)
  end <- c(zip_uint(4L, 0x06054b50), zip_uint(2L, 0L, 0L, count, count),
           zip_uint(4L, length(directory), offset), zip_uint(2L, 0L))
  do.call(c, c(local_entries, list(directory, end)))
}
