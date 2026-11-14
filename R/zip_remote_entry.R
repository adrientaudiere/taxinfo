#' Extract one file of a remote zip archive without downloading the archive
#'
#' Reads the index (central directory) of the zip with HTTP range requests,
#' then downloads only the bytes of `entry`. The entry is written as a gzip
#' file: a zip entry and a gzip file hold the same compressed stream, so no
#' decompression is needed, and `read.csv()` and friends read the result
#' directly.
#'
#' @param url URL of the zip archive. The server must accept range requests.
#' @param entry Path of the file inside the archive.
#' @param dest Path of the gzip file to write (conventionally `*.gz`).
#' @param fetch Function `(url, start, n)` returning `n` bytes from the 0-based
#'  offset `start`, or the last `n` bytes when `start` is `NA`. Replaced in
#'  tests by a reader of a local file.
#' @returns `dest`, invisibly.
#' @noRd
zip_remote_entry <- function(url, entry, dest, fetch = zip_fetch_range) {
  # The end-of-central-directory record closes the archive; it is at most
  # 22 bytes plus a 65535-byte comment long.
  tail <- fetch(url, NA, 65557)
  eocd <- grepRaw(
    as.raw(c(0x50, 0x4b, 0x05, 0x06)),
    tail,
    fixed = TRUE,
    all = TRUE
  )
  if (length(eocd) == 0) {
    cli::cli_abort("{.url {url}} is not a zip archive.")
  }
  eocd <- max(eocd)
  cd_size <- zip_uint(tail, eocd + 12, 4)
  cd_offset <- zip_uint(tail, eocd + 16, 4)
  if (cd_offset == 0xFFFFFFFF) {
    # shortcut: zip64 archives (over 4 GB) are not read; add the zip64 locator
    # if an archive of that size is ever needed.
    cli::cli_abort("{.url {url}} is a zip64 archive, which is not supported.")
  }

  info <- zip_entry_info(fetch(url, cd_offset, cd_size), entry)
  if (info$method != 8) {
    cli::cli_abort(
      "{.file {entry}} is not stored with the deflate method in {.url {url}}."
    )
  }
  local_header <- fetch(url, info$header_offset, 30)
  data_offset <- info$header_offset +
    30 +
    zip_uint(local_header, 27, 2) +
    zip_uint(local_header, 29, 2)
  data <- fetch(url, data_offset, info$compressed_size)
  if (length(data) != info$compressed_size) {
    cli::cli_abort("Incomplete download of {.file {entry}} from {.url {url}}.")
  }

  # gzip member = 10-byte header + deflate stream + CRC-32 + size, the last
  # two being stored in the zip index in the byte order gzip expects.
  gzip_header <- as.raw(c(0x1f, 0x8b, 0x08, 0, 0, 0, 0, 0, 0, 0xff))
  writeBin(c(gzip_header, data, info$crc32, info$size), dest)
  invisible(dest)
}

#' Find an entry in the central directory of a zip archive
#'
#' @param cd Raw vector holding the central directory.
#' @param entry Path of the file inside the archive.
#' @returns A list: `method` (compression method), `compressed_size`,
#'  `header_offset` (0-based offset of the local file header), and the raw
#'  little-endian `crc32` and uncompressed `size` fields.
#' @noRd
zip_entry_info <- function(cd, entry) {
  name <- charToRaw(entry)
  signature <- as.raw(c(0x50, 0x4b, 0x01, 0x02))
  # The file name starts 46 bytes after the signature of its record.
  starts <- grepRaw(name, cd, fixed = TRUE, all = TRUE) - 46
  is_record <- vapply(
    starts,
    function(s) {
      s > 0 &&
        identical(cd[s:(s + 3)], signature) &&
        zip_uint(cd, s + 28, 2) == length(name)
    },
    logical(1)
  )
  starts <- starts[is_record]
  if (length(starts) != 1) {
    cli::cli_abort("{.file {entry}} was not found in the zip archive.")
  }
  list(
    method = zip_uint(cd, starts + 10, 2),
    crc32 = cd[(starts + 16):(starts + 19)],
    compressed_size = zip_uint(cd, starts + 20, 4),
    size = cd[(starts + 24):(starts + 27)],
    header_offset = zip_uint(cd, starts + 42, 4)
  )
}

#' Read an unsigned little-endian integer from a raw vector
#'
#' Returns a double: `readBin()` has no unsigned 4-byte integer.
#' @noRd
zip_uint <- function(x, at, n_bytes) {
  sum(as.numeric(x[at:(at + n_bytes - 1)]) * 256^(seq_len(n_bytes) - 1))
}

#' Download a byte range of a URL
#' @noRd
zip_fetch_range <- function(url, start, n) {
  fmt <- function(x) format(x, scientific = FALSE, trim = TRUE)
  range <- if (is.na(start)) {
    paste0("-", fmt(n))
  } else {
    paste0(fmt(start), "-", fmt(start + n - 1))
  }
  tmp <- tempfile()
  on.exit(unlink(tmp))
  utils::download.file(
    url,
    tmp,
    mode = "wb",
    quiet = TRUE,
    headers = c(Range = paste0("bytes=", range))
  )
  readBin(tmp, "raw", file.size(tmp))
}
