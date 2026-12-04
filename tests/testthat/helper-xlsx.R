# Returns the number format code applied to one cell, without the
# backslashes openxlsx2 adds before literal characters such as `/`.
cell_numfmt <- function(path, sheet, cell) {
  wb <- openxlsx2::wb_load(path)
  id <- as.integer(openxlsx2::wb_get_cell_style(wb, sheet, cell))
  xf <- wb$styles_mgr$styles$cellXfs[id + 1]
  numfmt_id <- sub('.*numFmtId="([0-9]+)".*', "\\1", xf)
  fmts <- wb$styles_mgr$styles$numFmts
  fmt <- fmts[grepl(paste0('numFmtId="', numfmt_id, '"'), fmts, fixed = TRUE)]
  gsub("\\", "", sub('.*formatCode="([^"]+)".*', "\\1", fmt), fixed = TRUE)
}

# Returns the font, border, and number format XML of one cell's style.
cell_style_xml <- function(wb, sheet, cell) {
  id <- as.integer(openxlsx2::wb_get_cell_style(wb, sheet, cell))
  styles <- wb$styles_mgr$styles
  xf <- styles$cellXfs[id + 1]
  attr_id <- function(name) {
    as.integer(sub(paste0(".*", name, "=\"([0-9]+)\".*"), "\\1", xf)) + 1
  }
  list(
    xf = xf,
    font = styles$fonts[attr_id("fontId")],
    border = styles$borders[attr_id("borderId")]
  )
}

# Shared strings, as in workbooks saved by Excel.
write_metadata_xlsx <- function(path, sheet, x) {
  openxlsx2::wb_workbook()$add_worksheet(sheet)$add_data(
    x = x,
    col_names = FALSE,
    inline_strings = FALSE
  )$save(path)
}

sheet_names <- function(path) {
  unname(openxlsx2::wb_get_sheet_names(openxlsx2::wb_load(path)))
}
