# zip_shapefile ----

#' Zip an Exported Shapefile
#'
#' Packs the Shapefile written by [export_shapefile()] into
#' `out_dir/<file_name>.zip`, tests the archive, and then removes the loose
#' files.
#'
#' @param out_dir Character scalar with the directory passed to
#'   [export_shapefile()], which holds the Shapefile's folder.
#' @param file_name Character scalar with the base file name passed to
#'   [export_shapefile()]. It is sanitised in the same way.
#'
#' @details
#' * The archive holds only the Shapefile's own files, such as `.shp`,
#'   `.shx`, `.dbf`, `.prj` and `.cpg`, without a folder.
#' * The archive is extracted to a temporary directory and compared with the
#'   original files. If they differ, the function aborts and keeps the loose
#'   files and any earlier archive.
#' * An existing archive with the same name is replaced after that test.
#' * Other files in the Shapefile's folder are neither zipped nor removed.
#'   The folder is removed only when nothing else is left in it.
#'
#' @return Invisibly returns the path to the archive.
#'
#' @examples
#' \dontrun{
#' nc <- sf::st_read(system.file("shape/nc.shp", package = "sf"))
#' export_shapefile(nc, "north_carolina", tempdir(), extension = "shp")
#' zip_shapefile(tempdir(), "north_carolina")
#' }
#'
#' @seealso [export_shapefile()].
#' @export
zip_shapefile <- function(out_dir, file_name) {
  if (!rlang::is_string(out_dir)) {
    cli::cli_abort("{.arg out_dir} must be a single character path.")
  }
  if (!rlang::is_string(file_name)) {
    cli::cli_abort(
      "Argument {.arg file_name} must be a single character string."
    )
  }
  clean_name <- clean_file_name(file_name)
  if (!nzchar(clean_name)) {
    cli::cli_abort("Argument {.arg file_name} must contain a letter or number.")
  }

  shp_dir <- file.path(out_dir, clean_name)
  parts <- list_shapefile_parts(
    file.path(shp_dir, paste0(clean_name, ".shp"))
  )
  # "Pontos.shp" is another layer on a case-sensitive file system.
  parts <- parts[startsWith(basename(parts), paste0(clean_name, "."))]
  if (length(parts) == 0) {
    cli::cli_abort("No Shapefile found in {.path {shp_dir}}.")
  }
  absent <- setdiff(
    c("shp", "shx", "dbf"),
    tolower(tools::file_ext(parts))
  )
  if (length(absent) > 0) {
    cli::cli_abort(
      "The Shapefile in {.path {shp_dir}} has no {.val {absent}} file."
    )
  }

  # Only a tested archive takes the final name, so a failure keeps the old one.
  path <- file.path(out_dir, paste0(clean_name, ".zip"))
  tmp <- tempfile("zip_", tmpdir = out_dir, fileext = ".zip")
  on.exit(suppressWarnings(file.remove(tmp)), add = TRUE)
  call <- rlang::current_env()
  tryCatch(
    {
      zip::zip(tmp, files = parts, mode = "cherry-pick")
      check_shapefile_zip(tmp, parts)
      if (!file.rename(tmp, path)) {
        cli::cli_abort("Could not write to {.path {path}}.")
      }
    },
    error = function(e) {
      cli::cli_abort(
        "Failed to zip {.path {shp_dir}}.",
        parent = e,
        call = call
      )
    }
  )
  cli::cli_inform("Exported ZIP: {.file {basename(path)}}")

  kept <- parts[!suppressWarnings(file.remove(parts))]
  if (length(kept) > 0) {
    cli::cli_warn("Could not remove {.file {kept}} after zipping.")
  } else if (length(list.files(shp_dir, all.files = TRUE, no.. = TRUE)) > 0) {
    cli::cli_inform("Kept {.path {shp_dir}} because it has other files.")
  } else {
    unlink(shp_dir, recursive = TRUE, expand = FALSE)
  }
  return(invisible(path))
}

# Internal helpers ----

#' Check that an archive holds exact copies of the given files
#'
#' @param path Path to the `.zip` file.
#' @param files Paths to the original files.
#' @return `TRUE`, invisibly; aborts on a mismatch.
#' @keywords internal
#' @noRd
check_shapefile_zip <- function(path, files) {
  extracted_dir <- tempfile()
  on.exit(unlink(extracted_dir, recursive = TRUE), add = TRUE)
  zip::unzip(path, exdir = extracted_dir)

  copies <- file.path(extracted_dir, basename(files))
  is_same <- unname(tools::md5sum(copies)) == unname(tools::md5sum(files))
  if (!all(is_same %in% TRUE)) {
    bad <- basename(files)[!is_same %in% TRUE]
    cli::cli_abort("The archive has no exact copy of {.file {bad}}.")
  }
  return(invisible(TRUE))
}
