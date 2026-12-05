# export_tables_to_excel ----

#' Export a List of Data Frames to a Multi-sheet Excel Workbook
#'
#' Writes a named list of data frames to a single `.xlsx` file, one sheet
#' per element, with a styled header row and auto-sized column widths.
#'
#' @param tables A non-empty list of data frames. If the list has names,
#'   they are used as sheet names; otherwise generic names (`"Sheet1"`,
#'   `"Sheet2"`, ...) are assigned. Sheet names longer than 31 characters
#'   (Excel's limit) are truncated, and duplicates are made unique.
#' @param file_name Character scalar with the full path of the `.xlsx`
#'   file to write. Required.
#' @param font_name Character scalar with the font family applied to the
#'   workbook (default `"Arial"`).
#' @param font_size Numeric body font size (default `11`).
#' @param header_font_size Numeric header font size (default `12`).
#' @param overwrite Logical. If `TRUE`, replace an existing workbook.
#'   Defaults to `FALSE`.
#'
#' @details
#' Sheets where the corresponding list element is not a data frame are
#' skipped with a warning. An existing workbook is preserved unless
#' `overwrite = TRUE` is passed.
#'
#' @return Invisibly returns `file_name`.
#'
#' @examples
#' \dontrun{
#' tables <- list(
#'   iris = iris,
#'   mtcars = mtcars
#' )
#' export_tables_to_excel(tables, file_name = file.path(tempdir(), "out.xlsx"))
#' }
#'
#' @seealso [export_table()] for single-table multi-format export.
#' @export
export_tables_to_excel <- function(
  tables,
  file_name,
  font_name = "Arial",
  font_size = 11,
  header_font_size = 12,
  overwrite = FALSE
) {
  ## Input validation ----
  if (!is.list(tables) || length(tables) == 0) {
    cli::cli_abort(
      "Argument {.arg tables} must be a non-empty list of data frames."
    )
  }
  if (!is.character(file_name) || length(file_name) != 1) {
    cli::cli_abort(
      "Argument {.arg file_name} must be a single character string."
    )
  }
  if (!is.logical(overwrite) || length(overwrite) != 1 || is.na(overwrite)) {
    cli::cli_abort("{.arg overwrite} must be TRUE or FALSE.")
  }
  if (file.exists(file_name) && !overwrite) {
    cli::cli_abort(
      "File {.file {file_name}} already exists. Use {.arg overwrite = TRUE} to replace it."
    )
  }

  too_big <- vapply(
    tables,
    function(x) is.data.frame(x) && !is.null(excel_limit_issue(x)),
    logical(1)
  )
  if (any(too_big)) {
    labels <- names(tables) %||% character(length(tables))
    labels[!nzchar(labels)] <- paste("table", which(!nzchar(labels)))
    cli::cli_abort(c(
      "Tables exceed Excel's limit of 1,048,575 data rows and 16,384 columns: {.val {labels[too_big]}}.",
      i = "Split them or export them with {.fn export_table} in another format."
    ))
  }

  cli::cli_alert_info(
    "Starting Excel export with {.val {length(tables)}} table{?s}"
  )
  cli::cli_alert_info("Font: {.val {font_name}} (size {.val {font_size}})")

  ## Workbook setup ----
  wb <- openxlsx2::wb_workbook()
  wb <- openxlsx2::wb_set_base_font(
    wb,
    font_size = font_size,
    font_name = font_name
  )

  ## Sheet names ----
  sheet_names <- resolve_sheet_names(tables)
  if (anyDuplicated(tolower(sheet_names))) {
    cli::cli_abort("Sheet names must be unique regardless of letter case.")
  }

  ## Per-table write ----
  cli::cli_progress_bar("Processing tables", total = length(tables))

  for (i in seq_along(tables)) {
    sheet_name <- sheet_names[i]
    table_data <- tables[[i]]

    if (!is.data.frame(table_data)) {
      cli::cli_alert_danger(
        "Table {.val {i}} ({.val {sheet_name}}) is not a data frame - skipping"
      )
      cli::cli_progress_update()
      next
    }
    if (nrow(table_data) == 0) {
      cli::cli_alert_warning("Table {.val {sheet_name}} is empty (0 rows)")
    }
    if (ncol(table_data) > 50) {
      cli::cli_alert_warning(
        "Table {.val {sheet_name}} has {.val {ncol(table_data)}} columns - Excel performance may be slow"
      )
    }

    tryCatch(
      {
        wb <- openxlsx2::wb_add_worksheet(wb, sheet_name)
        # Later calls target the new sheet, whose name openxlsx2 may clean.
        wb <- add_table_data(wb, table_data)
        if (nrow(table_data) > 0 && ncol(table_data) > 0) {
          cols <- seq_len(ncol(table_data))
          wb <- openxlsx2::wb_add_font(
            wb,
            dims = openxlsx2::wb_dims(rows = 1, cols = cols),
            name = font_name,
            size = header_font_size,
            bold = TRUE
          )
          wb <- openxlsx2::wb_set_col_widths(
            wb,
            cols = cols,
            widths = "auto"
          )
        }
      },
      error = function(e) {
        cli::cli_alert_danger(
          "Failed to process table {.val {sheet_name}}: {.val {e$message}}"
        )
      }
    )
    cli::cli_progress_update()
  }

  cli::cli_progress_done()

  ## Save ----
  cli::cli_alert_info("Saving Excel file...")
  tryCatch(
    {
      openxlsx2::wb_save(wb, file_name, overwrite = overwrite)
      cli::cli_alert_success(
        "Excel file successfully saved as {.file {file_name}}"
      )
      file_size <- file.size(file_name)
      if (isTRUE(file_size > 1024^2)) {
        cli::cli_alert_info(
          "File size: {.val {round(file_size / 1024^2, 1)}} MB"
        )
      } else {
        cli::cli_alert_info(
          "File size: {.val {round(file_size / 1024, 1)}} KB"
        )
      }
    },
    error = function(e) {
      cli::cli_abort("Failed to save Excel file: {.val {e$message}}")
    }
  )

  return(invisible(file_name))
}

# Internal: derive Excel-safe, unique sheet names from a list ----
resolve_sheet_names <- function(tables) {
  if (is.null(names(tables))) {
    sheet_names <- paste0("Sheet", seq_along(tables))
    cli::cli_alert_warning(
      "No names found for tables, using generic sheet names: {.val {sheet_names}}"
    )
  } else {
    sheet_names <- names(tables)
    cli::cli_alert_info("Original sheet names: {.val {sheet_names}}")
  }

  original <- sheet_names
  sheet_names <- gsub("[\\[\\]:*?/\\\\]", "_", sheet_names, perl = TRUE)
  sanitized <- which(sheet_names != original)
  if (length(sanitized) > 0) {
    cli::cli_alert_warning(
      "Replaced characters Excel forbids in sheet names: {.val {original[sanitized]}} -> {.val {sheet_names[sanitized]}}"
    )
  }
  sheet_names <- ifelse(
    nchar(sheet_names) > 31,
    substr(sheet_names, 1, 31),
    sheet_names
  )

  truncated <- which(nchar(original) > 31)
  if (length(truncated) > 0) {
    cli::cli_alert_warning(
      "{length(truncated)} sheet name{?s} truncated to 31 characters (Excel limit):"
    )
    for (i in truncated) {
      cli::cli_alert_warning(
        "  {.val {original[i]}} -> {.val {sheet_names[i]}}"
      )
    }
  }

  if (anyDuplicated(tolower(sheet_names))) {
    cli::cli_alert_warning(
      "Duplicate sheet names detected after truncation - adding suffixes"
    )
    used <- character()
    # Names with replaced characters take the suffixes; the rest keep input order.
    for (i in order(seq_along(sheet_names) %in% sanitized)) {
      base <- sheet_names[i]
      candidate <- base
      suffix <- 1L
      while (tolower(candidate) %in% used) {
        ending <- paste0("_", suffix)
        candidate <- paste0(substr(base, 1, 31 - nchar(ending)), ending)
        suffix <- suffix + 1L
      }
      sheet_names[i] <- candidate
      used <- c(used, tolower(candidate))
    }
  }

  return(sheet_names)
}
