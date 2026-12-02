# check_spatial_crs ----

#' Check the CRS of Spatial Files Against the Stated EPSG Code
#'
#' Reads the coordinate reference system (CRS) of every spatial file in a
#' folder, or of a set of files, and aborts if any of them differs from the
#' EPSG code stated in the dataset metadata.
#'
#' @param path Character. A folder, scanned recursively, or a vector of file
#'   paths. Only `.geojson`, `.gpkg`, `.shp` and `.parquet` files are
#'   checked; other files are ignored.
#' @param epsg A single whole number with the EPSG code the metadata states,
#'   such as `4326`.
#' @param description Optional character scalar with the metadata
#'   description. Every `EPSG:<code>` mention in it (case-insensitive) must
#'   match `epsg`. This check runs before any file is read.
#'
#' @details
#' * GeoJSON, GeoPackage and Shapefile CRS come from [sf::st_layers()], so
#'   only the layer headers are read. Every layer of a GeoPackage is checked.
#' * GeoParquet is read with [sfarrow::st_read_parquet()]. A GeoParquet
#'   without a `crs` entry in its `geo` metadata is reported as having no
#'   CRS.
#' * A file matches when its CRS is equivalent to `sf::st_crs(epsg)`
#'   (compared with `==`), so a Shapefile whose `.prj` describes EPSG:31983
#'   without naming the code still matches `epsg = 31983`.
#' * A file without a CRS never matches.
#'
#' @return Invisibly, a tibble with one row per file layer and the columns
#'   `file` (path relative to `path` when `path` is a folder), `layer`,
#'   `crs` (such as `"EPSG:4326"`) and `match`. The function aborts instead
#'   of returning when any layer does not match.
#'
#' @examples
#' \dontrun{
#' check_spatial_crs("data/shipped", epsg = 4326)
#' check_spatial_crs(
#'   "data/shipped",
#'   epsg = 4326,
#'   description = "Coordinates in WGS 84 (EPSG:4326)."
#' )
#' }
#'
#' @seealso [export_shapefile()].
#' @export
check_spatial_crs <- function(path, epsg, description = NULL) {
  is_whole <- is.numeric(epsg) &&
    length(epsg) == 1 &&
    !is.na(epsg) &&
    epsg > 0 &&
    epsg == round(epsg)
  if (!is_whole) {
    cli::cli_abort("{.arg epsg} must be a single whole number, such as 4326.")
  }
  epsg <- as.integer(epsg)

  if (!is.null(description)) {
    check_description_epsg(description, epsg)
  }

  files <- list_spatial_files(path)
  target <- sf::st_crs(epsg)

  rows <- lapply(seq_along(files$file), function(i) {
    crs_list <- read_file_crs(files$full_path[i])
    return(tibble::tibble(
      file = files$file[i],
      layer = names(crs_list),
      crs = vapply(crs_list, format_crs, character(1), USE.NAMES = FALSE),
      match = vapply(
        crs_list,
        function(crs) !is.na(crs) && crs == target,
        logical(1),
        USE.NAMES = FALSE
      )
    ))
  })
  out <- dplyr::bind_rows(rows)

  if (!all(out$match)) {
    bad <- out[!out$match, ]
    lines <- sprintf("%s [%s]: %s", bad$file, bad$layer, bad$crs)
    cli::cli_abort(c(
      "{nrow(bad)} layer{?s} {?is/are} not in EPSG:{epsg}:",
      rlang::set_names(lines, "x")
    ))
  }

  cli::cli_inform(
    "Checked {length(files$file)} spatial file{?s}: all in EPSG:{epsg}."
  )
  return(invisible(out))
}

# Helpers ----

#' Abort if a description mentions an EPSG code other than `epsg`
#' @keywords internal
#' @noRd
check_description_epsg <- function(
  description,
  epsg,
  call = rlang::caller_env()
) {
  if (!is.character(description) || length(description) != 1) {
    cli::cli_abort("{.arg description} must be a single string.", call = call)
  }
  pattern <- stringr::regex("EPSG:\\s*(\\d+)", ignore_case = TRUE)
  codes <- as.integer(stringr::str_match_all(description, pattern)[[1]][, 2])
  bad <- unique(codes[codes != epsg])
  if (length(bad) > 0) {
    cli::cli_abort(
      "{.arg description} states EPSG:{bad}, but {.arg epsg} is {epsg}.",
      call = call
    )
  }
  return(invisible(NULL))
}

#' List the spatial files under `path`
#'
#' @return A list with `file` (label shown to the user) and `full_path`.
#' @keywords internal
#' @noRd
list_spatial_files <- function(path, call = rlang::caller_env()) {
  if (!is.character(path) || length(path) == 0) {
    cli::cli_abort(
      "{.arg path} must be a folder or a vector of file paths.",
      call = call
    )
  }
  missing <- path[!file.exists(path)]
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.arg path} does not exist: {.file {missing}}.",
      call = call
    )
  }

  is_folder <- length(path) == 1 && dir.exists(path)
  if (is_folder) {
    file <- list.files(path, recursive = TRUE)
    full_path <- file.path(path, file)
  } else {
    file <- path
    full_path <- path
  }

  keep <- grepl("\\.(geojson|gpkg|shp|parquet)$", file, ignore.case = TRUE)
  if (!any(keep)) {
    cli::cli_abort("No spatial files found in {.file {path}}.", call = call)
  }
  return(list(file = file[keep], full_path = full_path[keep]))
}

#' Read the CRS of each layer in a spatial file
#'
#' @return A named list of `crs` objects, one per layer.
#' @keywords internal
#' @noRd
read_file_crs <- function(path) {
  if (grepl("\\.parquet$", path, ignore.case = TRUE)) {
    # ponytail: loads the whole file; parse the `geo` schema metadata if
    # GeoParquet files grow large enough for this to matter.
    crs <- sf::st_crs(sfarrow::st_read_parquet(path))
    return(rlang::set_names(list(crs), sub("\\.[^.]+$", "", basename(path))))
  }
  layers <- sf::st_layers(path)
  return(rlang::set_names(layers$crs, layers$name))
}

#' Format a CRS as `"EPSG:<code>"`, its name, or `"none"`
#' @keywords internal
#' @noRd
format_crs <- function(crs) {
  if (is.na(crs)) {
    return("none")
  }
  if (!is.na(crs$epsg)) {
    return(paste0("EPSG:", crs$epsg))
  }
  return(crs$input)
}
