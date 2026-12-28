# Internal helpers ----

#' Sanitize a file name
#'
#' Lower-cases the name, replaces runs of non-alphanumerics with a single
#' underscore, and trims leading/trailing underscores.
#'
#' @param file_name A character scalar.
#' @return A cleaned character scalar.
#' @keywords internal
#' @noRd
clean_file_name <- function(file_name) {
  return(
    file_name |>
      stringr::str_to_lower() |>
      stringr::str_replace_all("[^a-z0-9_]+", "_") |>
      stringr::str_replace_all("_{2,}", "_") |>
      stringr::str_remove("^_+") |>
      stringr::str_remove("_+$")
  )
}

#' Resolve an output directory, creating it if needed
#'
#' Creates `out_dir` (recursively) if it does not exist.
#'
#' @param out_dir Character scalar with a directory path.
#' @return The directory path (unchanged).
#' @keywords internal
#' @noRd
resolve_out_dir <- function(out_dir) {
  if (!is.character(out_dir) || length(out_dir) != 1) {
    cli::cli_abort("{.arg out_dir} must be a single character path.")
  }
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    cli::cli_inform("Created output directory: {.path {out_dir}}")
  }
  return(out_dir)
}

#' Validate that `extension` is a subset of `valid`
#'
#' @param extension Character vector of requested extensions.
#' @param valid Character vector of allowed values.
#' @keywords internal
#' @noRd
check_extension <- function(extension, valid) {
  if (!is.character(extension) || length(extension) == 0) {
    cli::cli_abort(
      "Argument {.arg extension} must be a non-empty character vector."
    )
  }
  bad <- setdiff(extension, valid)
  if (length(bad) > 0) {
    cli::cli_abort(
      "Argument {.arg extension} must be one or more of: {.val {valid}}.
       Invalid value{?s}: {.val {bad}}."
    )
  }
  return(invisible(TRUE))
}

#' Resolve a vector of requested extensions to a vector of format keys
#'
#' Handles the `"all"` and `"dataverse"` aliases against a registry of
#' format specs (each of which may set `dataverse = TRUE`).
#'
#' @keywords internal
#' @noRd
resolve_formats <- function(extension, registry) {
  all_fmts <- names(registry)
  if ("all" %in% extension) {
    return(all_fmts)
  }
  fmts <- intersect(extension, all_fmts)
  if ("dataverse" %in% extension) {
    dv <- names(registry)[
      vapply(registry, \(s) isTRUE(s$dataverse), logical(1))
    ]
    fmts <- union(fmts, dv)
  }
  return(fmts)
}

#' Write one format from a registry spec
#'
#' Builds the path (via `spec$path_fn` if present), runs `spec$pre`, then
#' calls `spec$writer` with overwrite protection. When the writer fails,
#' removes the file, or every file listed by `spec$enumerate`, and aborts.
#'
#' @return Character vector of paths actually written (length 0 when an
#'   existing file is skipped).
#' @keywords internal
#' @noRd
write_via_spec <- function(
  spec,
  dat,
  out_dir,
  clean_name,
  overwrite,
  call = rlang::caller_env()
) {
  path <- if (is.null(spec$path_fn)) {
    file.path(out_dir, paste0(clean_name, spec$ext))
  } else {
    spec$path_fn(dat, out_dir, clean_name)
  }

  if (dir.exists(path)) {
    cli::cli_abort(
      "Cannot write {spec$label}: {.path {path}} is a directory.",
      call = call
    )
  }
  if (file.exists(path) && !overwrite) {
    cli::cli_warn(paste0(
      "{spec$label} file already exists: {.file {basename(path)}}. ",
      "Use {.arg overwrite = TRUE} to replace it."
    ))
    return(character(0))
  }
  existed <- file.exists(path)

  return(tryCatch(
    {
      spec$writer(dat, path, overwrite = overwrite)
      written <- if (!is.null(spec$enumerate)) spec$enumerate(path) else path
      action <- if (existed) "Overwritten" else "Exported"
      cli::cli_inform("{action} {spec$label}: {.file {basename(written[1])}}")
      if (length(written) > 1) {
        cli::cli_inform("Components: {.file {basename(written)}}")
      }
      written
    },
    error = function(e) {
      partial <- if (is.null(spec$enumerate)) path else spec$enumerate(path)
      partial <- partial[file.exists(partial)]
      # Unlike unlink(), file.remove() never expands wildcards in the path.
      kept <- partial[!suppressWarnings(file.remove(partial))]
      cli::cli_abort(
        c(
          "Failed to export {spec$label}: {.file {basename(path)}}.",
          x = if (length(kept) > 0) {
            "Could not remove {.file {kept}}. Delete {cli::qty(kept)}{?it/them} before using the folder."
          }
        ),
        parent = e,
        call = call
      )
    }
  ))
}

#' Summarise a set of exported files for the user
#'
#' @param exported_files Character vector of paths.
#' @param out_dir Output directory.
#' @param epsg Optional EPSG code to display (for spatial exports).
#' @keywords internal
#' @noRd
summarise_exports <- function(exported_files, out_dir, epsg = NULL) {
  if (length(exported_files) == 0) {
    cli::cli_alert_danger("No files were successfully exported!")
    return(invisible(NULL))
  }

  if (!is.null(epsg)) {
    cli::cli_alert_info("File{?s} exported using EPSG: {epsg}.")
  }
  cli::cli_alert_success(
    "Successfully exported {length(exported_files)} file{?s} to: {.path {out_dir}}"
  )

  total_size <- sum(file.size(exported_files), na.rm = TRUE)
  if (total_size > 0) {
    size_mb <- round(total_size / 1024^2, 2)
    cli::cli_inform("Total size: {size_mb} MB")
  }
  return(invisible(NULL))
}

#' Write a data frame to the current worksheet
#'
#' Keeps the cell output of openxlsx: shared strings, blank missing
#' cells, integer64 columns as text, and datetimes with seconds.
#'
#' @param wb A `wbWorkbook`.
#' @param x A data frame.
#' @return The modified `wbWorkbook`.
#' @keywords internal
#' @noRd
add_table_data <- function(wb, x) {
  for (i in which(vapply(x, inherits, logical(1), what = "integer64"))) {
    x[[i]] <- as.character(x[[i]])
  }

  old <- options(openxlsx2.datetimeFormat = "yyyy/mm/dd hh:mm:ss")
  on.exit(options(old), add = TRUE)
  openxlsx2::wb_add_data(wb, x = x, na = NULL, inline_strings = FALSE)
}

# Excel limits ----

#' Describe why a table does not fit in an Excel sheet
#'
#' Excel sheets hold 1,048,576 rows (one is the header) and 16,384
#' columns.
#' @return `NULL` when `dat` fits, otherwise a sentence fragment.
#' @keywords internal
#' @noRd
excel_limit_issue <- function(dat) {
  n_rows <- nrow(dat)
  n_cols <- ncol(dat)
  if (n_rows <= 1048575 && n_cols <= 16384) {
    return(NULL)
  }
  count <- function(n, unit) {
    paste(format(n, big.mark = ","), if (n == 1) unit else paste0(unit, "s"))
  }
  paste0(
    count(n_rows, "row"),
    " and ",
    count(n_cols, "column"),
    " exceed Excel's limit of 1,048,575 data rows and 16,384 columns"
  )
}
