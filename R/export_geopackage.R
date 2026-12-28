# export_geopackage ----

#' Format specification for `export_geopackage()`
#'
#' `dat` is a named list of `sf` objects instead of a single one.
#' @keywords internal
#' @noRd
GPKG_LAYERS_SPEC <- list(
  ext = ".gpkg",
  label = "GeoPackage",
  writer = function(dat, path, overwrite) {
    # GDAL can keep a failed file locked on Windows, where it could not be
    # removed, so only a complete file reaches the output directory.
    tmp <- tempfile(fileext = ".gpkg")
    on.exit(unlink(tmp), add = TRUE)
    for (layer in names(dat)) {
      write_gpkg_layer(dat[[layer]], tmp, layer)
    }
    check_gpkg_layers(tmp, dat)
    if (!file.copy(tmp, path, overwrite = TRUE)) {
      cli::cli_abort("Could not write to {.path {dirname(path)}}.")
    }
  }
)

#' Export Several Layers to One GeoPackage
#'
#' Writes a named list of `sf` objects to a single `.gpkg` file, one layer
#' per element. Use [export_shapefile()] to write one layer to several
#' formats.
#'
#' @param layers A non-empty named list of `sf` objects. The names become
#'   the layer names, exactly as given. They must be unique regardless of
#'   letter case.
#' @inheritParams export_shapefile
#' @param overwrite Logical. If `TRUE`, an existing file is replaced with
#'   all its layers. If `FALSE` (default), an existing file is kept and the
#'   export is skipped with a warning.
#'
#' @details
#' * Each layer keeps its own CRS, which is reported after the export. Use
#'   [check_spatial_crs()] to check every layer against one EPSG code.
#' * A source column named `fid` is kept as a regular column. The primary
#'   key of that layer is then named `gpkg_fid`, or a variant of it if the
#'   layer already has a column with that name.
#' * After writing, the feature and field counts of every layer are checked
#'   against `layers`. If a layer fails to write, is incomplete, or raises
#'   a warning while it is written, the function aborts and removes the
#'   file, including a file it was replacing.
#' * An existing file with a SQLite `-wal` or `-journal` file next to it is
#'   not replaced, and the function aborts. QGIS keeps a `-wal` file while a
#'   GeoPackage is open. Close the file in other programs before exporting.
#' * This check runs once, before writing. If another program starts writing to
#'   the same file during the export, the file can be corrupted.
#'
#' @return Invisibly returns the path to the exported file, or a
#'   zero-length character vector when an existing file is skipped.
#'
#' @examples
#' \dontrun{
#' nc <- sf::st_read(system.file("shape/nc.shp", package = "sf"))
#' layers <- list(counties = nc, centroids = sf::st_centroid(nc))
#' export_geopackage(layers, "north_carolina", out_dir = tempdir())
#' }
#'
#' @seealso [export_shapefile()], [check_spatial_crs()].
#' @export
export_geopackage <- function(
  layers,
  file_name,
  out_dir = getwd(),
  overwrite = FALSE
) {
  is_sf <- is.list(layers) &&
    length(layers) > 0 &&
    all(vapply(layers, inherits, logical(1), what = "sf"))
  if (!is_sf || !rlang::is_named(layers)) {
    cli::cli_abort(
      "Argument {.arg layers} must be a non-empty named list of {.cls sf} objects."
    )
  }
  if (anyDuplicated(tolower(names(layers)))) {
    cli::cli_abort(
      "Names of {.arg layers} must be unique regardless of letter case."
    )
  }
  if (
    missing(file_name) || !is.character(file_name) || length(file_name) != 1
  ) {
    cli::cli_abort(
      "Argument {.arg file_name} must be a single character string."
    )
  }
  if (!rlang::is_bool(overwrite)) {
    cli::cli_abort("{.arg overwrite} must be TRUE or FALSE.")
  }
  clean_name <- clean_file_name(file_name)
  if (is.na(clean_name) || !nzchar(clean_name)) {
    cli::cli_abort("Argument {.arg file_name} must contain a letter or number.")
  }
  out_dir <- resolve_out_dir(out_dir)

  # SQLite keeps these files while a GeoPackage is open. Replacing the
  # GeoPackage next to them would corrupt it.
  path <- file.path(out_dir, paste0(clean_name, ".gpkg"))
  if (overwrite && any(file.exists(paste0(path, c("-wal", "-journal"))))) {
    cli::cli_abort(c(
      "Cannot replace {.file {path}}, which is open in another program.",
      i = "Close it there. After a crash, open and close it once so that SQLite can recover it."
    ))
  }

  exported <- write_via_spec(
    GPKG_LAYERS_SPEC,
    layers,
    out_dir,
    clean_name,
    overwrite
  )
  if (length(exported) > 0) {
    for (layer in names(layers)) {
      crs_label <- format_crs(sf::st_crs(layers[[layer]]))
      cli::cli_alert_info("Layer {.val {layer}} exported with CRS {crs_label}.")
    }
  }

  summarise_exports(exported, out_dir)
  return(invisible(exported))
}

# Internal helpers ----

#' Add one layer to a GeoPackage
#'
#' Aborts on any warning, because sf and GDAL only warn when they drop a
#' column, round a large integer or cannot create the spatial index.
#'
#' @param shp An `sf` object.
#' @param path Path to the `.gpkg` file.
#' @param layer Name of the layer.
#' @keywords internal
#' @noRd
write_gpkg_layer <- function(shp, path, layer) {
  # GDAL would turn a source column named fid into the primary key.
  columns <- tolower(names(shp))
  key <- utils::tail(make.unique(c(columns, "gpkg_fid"), sep = "_"), 1)

  problem <- NULL
  withCallingHandlers(
    sf::st_write(
      shp,
      path,
      layer = layer,
      layer_options = if ("fid" %in% columns) paste0("FID=", key),
      append = TRUE,
      quiet = TRUE
    ),
    warning = function(w) {
      problem <<- w
    }
  )
  if (!is.null(problem)) {
    cli::cli_abort(
      "Layer {.val {layer}} was not written in full.",
      parent = problem
    )
  }
  return(invisible(path))
}

#' Check that a written GeoPackage holds every layer, feature and field
#'
#' @param path Path to the `.gpkg` file.
#' @param layers The named list of `sf` objects that was written.
#' @return `TRUE`, invisibly; aborts on a mismatch.
#' @keywords internal
#' @noRd
check_gpkg_layers <- function(path, layers) {
  written <- sf::st_layers(path)
  i <- match(names(layers), written$name)
  n_rows <- vapply(layers, nrow, numeric(1))
  n_fields <- vapply(layers, ncol, numeric(1)) - 1

  complete <- written$features[i] == n_rows & written$fields[i] == n_fields
  incomplete <- names(layers)[!complete %in% TRUE]
  if (length(incomplete) > 0) {
    cli::cli_abort(c(
      "Layer{?s} {.val {incomplete}} lost features or columns.",
      i = "GeoPackage names its geometry column {.val geom}. Rename any attribute with that name."
    ))
  }
  return(invisible(TRUE))
}
