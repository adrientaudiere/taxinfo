local_zip_fetch <- function(url, start, n) {
  size <- file.size(url)
  if (is.na(start)) {
    start <- max(0, size - n)
  }
  con <- file(url, "rb")
  on.exit(close(con))
  seek(con, start)
  readBin(con, "raw", min(n, size - start))
}

test_that("zip_remote_entry extracts one entry through range reads", {
  skip_if(Sys.which("zip") == "", "zip is not available")
  dir <- withr::local_tempdir()
  wanted <- paste("line", rep(1:9, 80), "of the wanted file")
  dir.create(file.path(dir, "sub"))
  writeLines(paste("other", rep(letters, 30)), file.path(dir, "a.csv"))
  writeLines(wanted, file.path(dir, "sub", "b.csv"))
  withr::with_dir(
    dir,
    utils::zip("archive.zip", c("a.csv", "sub/b.csv"), flags = "-q")
  )
  archive <- file.path(dir, "archive.zip")
  dest <- file.path(dir, "b.csv.gz")

  zip_remote_entry(archive, "sub/b.csv", dest, fetch = local_zip_fetch)
  expect_equal(readLines(dest), wanted)

  expect_error(
    zip_remote_entry(archive, "missing.csv", dest, fetch = local_zip_fetch),
    "not found"
  )
  expect_error(
    zip_remote_entry(
      file.path(dir, "a.csv"),
      "a.csv",
      dest,
      fetch = local_zip_fetch
    ),
    "not a zip"
  )
})

test_that("zip_uint reads little-endian unsigned integers", {
  expect_equal(zip_uint(as.raw(c(0x01, 0x02)), 1, 2), 513)
  expect_equal(zip_uint(as.raw(c(0, 0xff, 0xff, 0xff, 0xff)), 2, 4), 4294967295)
})
