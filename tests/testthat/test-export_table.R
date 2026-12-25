test_that("RDS export keeps the object and gzip compression", {
  out_dir <- withr::local_tempdir()
  dat <- data.frame(
    label = c("São Paulo", NA_character_),
    date = as.Date(c("2024-01-01", "2024-01-02"))
  )

  paths <- export_table(dat, "Example", out_dir, extension = "rds")
  path <- file.path(out_dir, "example.rds")

  expect_identical(paths, path)
  expect_identical(readRDS(path), dat)
  expect_identical(readBin(path, "raw", n = 2), as.raw(c(0x1f, 0x8b)))

  # Serialization version 2 keeps files readable by R < 3.5, as readr did.
  con <- gzfile(path, "rb")
  withr::defer(close(con))
  expect_identical(readChar(con, 2, useBytes = TRUE), "X\n")
  expect_identical(readBin(con, "integer", endian = "big"), 2L)
})

test_that("XLSX export keeps columns, values, and overwrite behavior", {
  out_dir <- withr::local_tempdir()
  dat <- data.frame(
    label = c("São Paulo", "Rio"),
    value = c(1.5, NA_real_),
    date = as.Date(c("2024-01-01", NA)),
    flag = c(TRUE, FALSE)
  )
  path <- file.path(out_dir, "example.xlsx")

  paths <- export_table(dat, "Example", out_dir, extension = "xlsx")
  expect_identical(paths, path)
  expect_identical(
    unname(openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(path))),
    "Sheet1"
  )
  expect_equal(openxlsx2::read_xlsx(path, 1), dat, ignore_attr = TRUE)
  # Missing values stay blank cells instead of Excel #N/A errors.
  raw <- openxlsx2::read_xlsx(path, 1, na = "")
  expect_true(is.na(raw$value[2]))
  expect_true(is.na(raw$date[2]))

  original <- unname(tools::md5sum(path))
  expect_warning(
    skipped <- export_table(dat, "Example", out_dir, extension = "xlsx"),
    "already exists"
  )
  expect_length(skipped, 0)
  expect_identical(unname(tools::md5sum(path)), original)

  revised <- data.frame(label = "Brasília", value = 3.5)
  replaced <- export_table(
    revised,
    "Example",
    out_dir,
    extension = "xlsx",
    overwrite = TRUE
  )
  expect_identical(replaced, path)
  expect_equal(openxlsx2::read_xlsx(path, 1), revised, ignore_attr = TRUE)
})

test_that("XLSX export keeps integer64 digits, padded text, and seconds", {
  skip_if_not_installed("bit64")
  skip_if_not_installed("openxlsx")
  out_dir <- withr::local_tempdir()
  dat <- data.table::data.table(
    id = bit64::as.integer64("1234567890123456789"),
    label = "  padded  ",
    time = as.POSIXct("2024-01-02 03:04:05", tz = "UTC")
  )

  path <- export_table(dat, "Example", out_dir, extension = "xlsx")

  legacy <- openxlsx::read.xlsx(path, 1)
  expect_identical(legacy$id, "1234567890123456789")
  expect_identical(legacy$label, "  padded  ")
  expect_identical(cell_numfmt(path, "Sheet1", "C2"), "yyyy/mm/dd hh:mm:ss")
})

test_that("XLSX above Excel's limits is skipped from presets", {
  out_dir <- withr::local_tempdir()
  big <- data.frame(a = seq_len(1048576))

  expect_warning(
    paths <- suppressMessages(export_table(big, "big", out_dir, "dataverse")),
    "1,048,576 rows"
  )
  expect_false(file.exists(file.path(out_dir, "big.xlsx")))
  expect_true(all(file.exists(paths)))
  expect_setequal(basename(paths), c("big.csv", "big.parquet"))
})

test_that("XLSX above Excel's limits aborts when requested explicitly", {
  out_dir <- withr::local_tempdir()
  big <- data.frame(a = seq_len(1048576))
  wide <- as.data.frame(matrix(1L, nrow = 1, ncol = 16385))

  expect_error(
    export_table(big, "big", out_dir, c("csv", "xlsx")),
    "1,048,576 rows"
  )
  expect_error(export_table(wide, "wide", out_dir, "xlsx"), "16,385 columns")
  expect_length(list.files(out_dir), 0)
})

test_that("XLSX at Excel's limits is written in full", {
  out_dir <- withr::local_tempdir()
  tall <- data.frame(a = seq_len(1048575))
  wide <- as.data.frame(matrix(seq_len(16384), nrow = 1))

  tall_path <- suppressMessages(export_table(tall, "tall", out_dir, "xlsx"))
  wide_path <- suppressMessages(export_table(wide, "wide", out_dir, "xlsx"))

  last_row <- openxlsx2::wb_to_df(
    tall_path,
    dims = "A1048576",
    col_names = FALSE
  )
  last_col <- openxlsx2::wb_to_df(wide_path, dims = "XFD2", col_names = FALSE)
  expect_equal(last_row[[1]], 1048575)
  expect_equal(last_col[[1]], 16384)
})

test_that("explicit XLSX errors tell the caller how to recover", {
  big <- data.frame(a = seq_len(1048576))
  expect_error(
    export_table(big, "big", withr::local_tempdir(), "xlsx"),
    "extension"
  )
})

test_that("export_table() aborts when a requested format fails to write", {
  out_dir <- withr::local_tempdir()
  # Parquet has no complex type, so arrow cannot write this column.
  dat <- data.frame(id = 1:2, z = c(1i, 2i))

  expect_error(
    suppressMessages(
      export_table(dat, "tab", out_dir, extension = c("csv", "parquet"))
    ),
    "Failed to export parquet"
  )
  expect_error(
    suppressMessages(
      export_table(dat, "tab", out_dir, "dataverse", overwrite = TRUE)
    ),
    "Failed to export parquet"
  )
  expect_setequal(list.files(out_dir), c("tab.csv", "tab.xlsx"))
})

test_that("a failed export names the caller and keeps the original error", {
  dat <- data.frame(z = 1i)
  error <- expect_error(
    suppressMessages(
      export_table(dat, "tab", withr::local_tempdir(), "parquet")
    )
  )

  expect_identical(as.character(conditionCall(error))[1], "export_table")
  expect_s3_class(error$parent, "error")
  expect_match(conditionMessage(error$parent), "infer type")
})

test_that("a failed export only removes files from its own directory", {
  root <- withr::local_tempdir()
  # As a wildcard, `release[1]` matches `release1`.
  other <- file.path(root, "release1")
  target <- file.path(root, "release[1]")
  good <- data.frame(id = 1)
  suppressMessages(export_table(good, "tab", other, "parquet"))
  suppressMessages(export_table(good, "tab", target, "parquet"))

  expect_error(
    suppressMessages(
      export_table(data.frame(z = 1i), "tab", target, "parquet", TRUE)
    ),
    "Failed to export parquet"
  )
  expect_true(file.exists(file.path(other, "tab.parquet")))
  expect_false(file.exists(file.path(target, "tab.parquet")))
})

test_that("a failed export removes its file from a home directory path", {
  skip_on_os("windows")
  home <- withr::local_tempdir()
  withr::local_envvar(HOME = home)
  skip_if(path.expand("~") != home, "HOME does not set the home directory")
  # A directory literally named `~` must not be mistaken for the home one.
  withr::local_dir(withr::local_tempdir())
  dir.create(file.path(".", "~", "out"), recursive = TRUE)
  unrelated <- file.path(".", "~", "out", "tab.parquet")
  file.create(unrelated)
  suppressMessages(
    export_table(data.frame(id = 1), "tab", "~/out", "parquet")
  )

  expect_error(
    suppressMessages(
      export_table(data.frame(z = 1i), "tab", "~/out", "parquet", TRUE)
    ),
    "Failed to export parquet"
  )
  expect_false(file.exists(file.path(home, "out", "tab.parquet")))
  expect_true(file.exists(unrelated))
})

test_that("a failed export says when its file could not be removed", {
  skip_on_os("windows")
  out_dir <- withr::local_tempdir()
  suppressMessages(export_table(data.frame(id = 1), "tab", out_dir, "parquet"))
  Sys.chmod(out_dir, "0555")
  withr::defer(Sys.chmod(out_dir, "0755"))
  skip_if(file.access(out_dir, 2) == 0, "Directory is still writable")

  expect_error(
    suppressMessages(
      export_table(data.frame(z = 1i), "tab", out_dir, "parquet", TRUE)
    ),
    "Could not remove"
  )
})

test_that("export_table() aborts when a directory has the file's name", {
  out_dir <- withr::local_tempdir()
  dir.create(file.path(out_dir, "tab.xlsx"))

  expect_error(
    suppressMessages(
      export_table(data.frame(id = 1), "tab", out_dir, "xlsx", TRUE)
    ),
    "directory"
  )
  expect_length(list.files(file.path(out_dir, "tab.xlsx")), 0)
})

test_that("export_table() does not write an empty csv for a table with no columns", {
  out_dir <- withr::local_tempdir()

  expect_error(
    suppressMessages(
      export_table(data.frame(id = 1:2)[, 0], "tab", out_dir, "csv")
    ),
    "Failed to export csv"
  )
  expect_length(list.files(out_dir), 0)
})
