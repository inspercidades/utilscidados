test_that("export_tables_to_excel protects an existing workbook", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  tables <- list(data = data.frame(value = 1L))
  export_tables_to_excel(tables, path)
  original <- unname(tools::md5sum(path))

  expect_error(
    export_tables_to_excel(list(data = data.frame(value = 2L)), path),
    "overwrite"
  )
  expect_identical(unname(tools::md5sum(path)), original)

  export_tables_to_excel(
    list(data = data.frame(value = 2L)),
    path,
    overwrite = TRUE
  )
  expect_equal(openxlsx2::read_xlsx(path, "data")$value, 2)
})

test_that("Excel sheet names remain unique after truncation", {
  long_name <- paste(rep("a", 31), collapse = "")
  names <- c(long_name, long_name, paste0(long_name, "_extra"), "Data", "data")
  tables <- rep(list(data.frame(value = 1)), length(names))
  names(tables) <- names

  sheets <- utilscidados:::resolve_sheet_names(tables)
  expect_length(sheets, length(tables))
  expect_true(all(nchar(sheets) <= 31))
  expect_equal(anyDuplicated(tolower(sheets)), 0)

  path <- tempfile(fileext = ".xlsx")
  suppressMessages(export_tables_to_excel(tables, path))
  expect_setequal(
    openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(path)),
    sheets
  )
})

test_that("export_tables_to_excel sets fonts, header style, and widths", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  tables <- list(
    cars = data.frame(
      a_long_column_name = c("x", "y"),
      b = c(1, 2),
      d = as.Date(c("2024-01-01", NA))
    )
  )
  suppressMessages(export_tables_to_excel(
    tables,
    path,
    font_name = "Arial",
    font_size = 10,
    header_font_size = 14
  ))

  wb <- openxlsx2::wb_load(path)
  expect_identical(openxlsx2::wb_get_sheet_names(wb), c(cars = "cars"))
  base_font <- openxlsx2::wb_get_base_font(wb)
  expect_identical(base_font$name$val, "Arial")
  expect_identical(base_font$size$val, "10")

  cell_xf <- function(cell) {
    id <- as.integer(openxlsx2::wb_get_cell_style(wb, "cars", cell))
    wb$styles_mgr$styles$cellXfs[id + 1]
  }
  font_of <- function(cell) {
    font_id <- as.integer(sub('.*fontId="([0-9]+)".*', "\\1", cell_xf(cell)))
    wb$styles_mgr$styles$fonts[font_id + 1]
  }
  for (cell in c("A1", "B1", "C1")) {
    expect_match(font_of(cell), "<b( val=\"1\")?/>")
    expect_match(font_of(cell), '<sz val="14"/>', fixed = TRUE)
    expect_match(font_of(cell), '<name val="Arial"/>', fixed = TRUE)
  }
  expect_no_match(font_of("A2"), "<b[ />]")
  expect_match(cell_xf("C2"), 'numFmtId="14"', fixed = TRUE)

  cols <- wb$worksheets[[1]]$cols_attr
  expect_length(cols, 3)
  expect_true(all(grepl('customWidth="1"', cols, fixed = TRUE)))
  widths <- as.numeric(sub('.*width="([0-9.]+)".*', "\\1", cols))
  expect_identical(which.max(widths), 1L)

  expect_identical(
    openxlsx2::read_xlsx(path, "cars"),
    tables$cars,
    ignore_attr = TRUE
  )
})

test_that("sanitized sheet names do not displace valid names", {
  tables <- list(
    "a:b" = data.frame(value = 1),
    "a b" = data.frame(value = 2)
  )
  path <- withr::local_tempfile(fileext = ".xlsx")
  suppressMessages(export_tables_to_excel(tables, path))

  expect_equal(openxlsx2::read_xlsx(path, "a b")$value, 2)
  expect_equal(openxlsx2::read_xlsx(path, "a_b")$value, 1)
})

test_that("truncation collisions keep input order", {
  prefix <- strrep("a", 31)
  tables <- list(
    data.frame(value = 1),
    data.frame(value = 2)
  )
  names(tables) <- c(paste0(prefix, "_long"), prefix)
  path <- withr::local_tempfile(fileext = ".xlsx")
  suppressMessages(export_tables_to_excel(tables, path))

  expect_equal(openxlsx2::read_xlsx(path, prefix)$value, 1)
  expect_equal(
    openxlsx2::read_xlsx(path, paste0(strrep("a", 29), "_1"))$value,
    2
  )
})

test_that("export_tables_to_excel keeps integer64 digits, padded text, and seconds", {
  skip_if_not_installed("bit64")
  skip_if_not_installed("openxlsx")
  path <- withr::local_tempfile(fileext = ".xlsx")
  tables <- list(
    data = data.frame(
      id = bit64::as.integer64("1234567890123456789"),
      label = "  padded  ",
      time = as.POSIXct("2024-01-02 03:04:05", tz = "UTC")
    )
  )
  suppressMessages(export_tables_to_excel(tables, path))

  legacy <- openxlsx::read.xlsx(path, "data")
  expect_identical(legacy$id, "1234567890123456789")
  expect_identical(legacy$label, "  padded  ")
  expect_identical(cell_numfmt(path, "data", "C2"), "yyyy/mm/dd hh:mm:ss")
})

test_that("export_tables_to_excel aborts on tables above Excel's limits", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  tables <- list(
    small = data.frame(a = 1),
    big = data.frame(a = seq_len(1048576))
  )

  expect_error(
    suppressMessages(export_tables_to_excel(tables, path)),
    "big"
  )
  expect_false(file.exists(path))
})

test_that("export_tables_to_excel names unnamed tables above the limits", {
  tables <- list(small = data.frame(a = 1), data.frame(a = seq_len(1048576)))
  expect_error(
    suppressMessages(
      export_tables_to_excel(tables, withr::local_tempfile(fileext = ".xlsx"))
    ),
    "table 2"
  )
})
