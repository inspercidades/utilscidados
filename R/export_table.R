# export_table ----

#' Per-format specifications for `export_table()`
#' @keywords internal
#' @noRd
TABLE_FORMATS <- list(
  csv = list(
    label = "csv",
    dataverse = TRUE,
    path_fn = function(dat, out_dir, clean_name) {
      ext <- if (nrow(dat) > 2e6) ".csv.gz" else ".csv"
      file.path(out_dir, paste0(clean_name, ext))
    },
    writer = function(dat, path, overwrite) {
      if (ncol(dat) == 0) {
        cli::cli_abort("A table without columns cannot be written as csv.")
      }
      if (endsWith(path, ".gz")) {
        data.table::fwrite(dat, path, compress = "gzip")
      } else {
        data.table::fwrite(dat, path)
      }
    }
  ),
  xlsx = list(
    ext = ".xlsx",
    label = "xlsx",
    dataverse = TRUE,
    writer = function(dat, path, overwrite) {
      openxlsx2::wb_workbook(theme = "Office 2013 - 2022 Theme") |>
        openxlsx2::wb_add_worksheet("Sheet1") |>
        add_table_data(dat) |>
        openxlsx2::wb_save(path)
    }
  ),
  parquet = list(
    ext = ".parquet",
    label = "parquet",
    dataverse = TRUE,
    writer = function(dat, path, overwrite) {
      arrow::write_parquet(dat, path)
    }
  ),
  rds = list(
    ext = ".rds",
    label = "rds",
    writer = function(dat, path, overwrite) {
      saveRDS(dat, path, version = 2, compress = "gzip")
    }
  ),
  feather = list(
    ext = ".feather",
    label = "feather",
    writer = function(dat, path, overwrite) {
      arrow::write_feather(dat, path)
    }
  )
)

#' Export a Data Frame to Multiple Formats
#'
#' Writes a single data frame (or tibble / data.table) to one or more
#' file formats in a common output directory, using a sanitised base
#' file name.
#'
#' @param dat A `data.frame`, `tibble`, or `data.table`.
#' @param file_name Character scalar with the base file name (no
#'   extension). Required. Will be sanitised for filesystem safety.
#' @param out_dir Character scalar with the output directory. Defaults
#'   to the current working directory; created if it does not exist.
#' @param extension Character vector of format(s) to export. Valid:
#'   * `"all"` (default): csv, xlsx, parquet, rds, feather
#'   * `"dataverse"`: csv, xlsx, parquet (formats accepted by Dataverse)
#'   * One or more of: `"csv"`, `"xlsx"`, `"parquet"`, `"rds"`, `"feather"`
#' @param overwrite Logical. If `TRUE`, existing files are replaced. If
#'   `FALSE` (default), existing files are skipped with a warning.
#'
#' @details
#' For data frames above 2 million rows, CSV output is gzip-compressed
#' and gets a `.csv.gz` extension. Excel sheets hold at most 1,048,575
#' data rows and 16,384 columns. Above either limit, `export_table()`
#' aborts if `"xlsx"` was requested by name, and otherwise skips the
#' xlsx file with a warning and writes the other formats.
#'
#' If a format fails to write, `export_table()` aborts and removes that
#' format's file, including a file it was replacing. Formats written before
#' the failure are kept.
#'
#' @return Invisibly returns a character vector of paths to successfully
#'   exported files.
#'
#' @examples
#' \dontrun{
#' iris_tbl <- tibble::as_tibble(iris)
#' export_table(iris_tbl, "iris", out_dir = tempdir())
#' export_table(
#'   iris_tbl,
#'   "iris",
#'   out_dir   = tempdir(),
#'   extension = c("csv", "parquet"),
#'   overwrite = TRUE
#' )
#' }
#'
#' @seealso [export_shapefile()], [export_tables_to_excel()].
#' @importFrom data.table fwrite
#' @importFrom arrow write_parquet write_feather
#' @export
export_table <- function(
  dat,
  file_name,
  out_dir = getwd(),
  extension = "all",
  overwrite = FALSE
) {
  if (!is.data.frame(dat)) {
    cli::cli_abort(
      "Argument {.arg dat} must be a {.cls data.frame}, {.cls tibble}, or {.cls data.table}."
    )
  }
  if (
    missing(file_name) || !is.character(file_name) || length(file_name) != 1
  ) {
    cli::cli_abort(
      "Argument {.arg file_name} must be a single character string."
    )
  }

  valid_ext <- c("all", "dataverse", names(TABLE_FORMATS))
  check_extension(extension, valid_ext)

  clean_name <- clean_file_name(file_name)
  if (is.na(clean_name) || !nzchar(clean_name)) {
    cli::cli_abort("Argument {.arg file_name} must contain a letter or number.")
  }
  out_dir <- resolve_out_dir(out_dir)

  formats <- resolve_formats(extension, TABLE_FORMATS)
  excel_issue <- if ("xlsx" %in% formats) excel_limit_issue(dat)
  if (!is.null(excel_issue)) {
    if ("xlsx" %in% extension) {
      cli::cli_abort(c(
        "Cannot write xlsx: {excel_issue}.",
        i = "Drop {.val xlsx} from {.arg extension} or split the table."
      ))
    }
    cli::cli_warn("Skipped xlsx: {excel_issue}.")
    formats <- setdiff(formats, "xlsx")
  }

  exported_files <- character()
  for (fmt in formats) {
    written <- write_via_spec(
      TABLE_FORMATS[[fmt]],
      dat,
      out_dir,
      clean_name,
      overwrite
    )
    exported_files <- c(exported_files, written)
  }

  summarise_exports(exported_files, out_dir)
  return(invisible(exported_files))
}
