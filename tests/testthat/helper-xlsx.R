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
