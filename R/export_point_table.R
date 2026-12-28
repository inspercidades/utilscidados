# export_point_table ----

#' Export a Point Layer as a Table with Longitude and Latitude
#'
#' Replaces the geometry of a point layer with `longitude` and `latitude`
#' columns and writes the table with [export_table()], so readers without
#' GIS tools can open it.
#'
#' @param shp An `sf` object with `POINT` geometries and a CRS.
#' @inheritParams export_table
#' @param extension Character vector of format(s) to export: `"csv"`,
#'   `"xlsx"`, or both (default).
#'
#' @details
#' * Coordinates are in WGS84 (EPSG:4326), whatever the CRS of `shp`.
#'   Empty geometries get missing coordinates.
#' * The coordinates of `shp` are read in longitude, latitude order, as `sf`
#'   reads them from files, whatever [sf::st_axis_order()] says.
#' * The function aborts if a non-empty geometry is not a `POINT`, which
#'   includes `MULTIPOINT`, if a point has no valid location in EPSG:4326,
#'   or if `shp` already has a `longitude`, `latitude` or second geometry
#'   column.
#' * Parquet is not offered because the file would have the same name as
#'   the GeoParquet written by [export_shapefile()].
#' * If the table exceeds Excel's limits, the function aborts before writing
#'   unless `extension = "csv"`. See [export_table()] for the limits.
#'
#' @return Invisibly returns a character vector of paths to successfully
#'   exported files.
#'
#' @examples
#' \dontrun{
#' nc <- sf::st_read(system.file("shape/nc.shp", package = "sf"))
#' export_point_table(sf::st_centroid(nc), "nc_centroids", out_dir = tempdir())
#' }
#'
#' @seealso [export_table()], [export_shapefile()].
#' @export
export_point_table <- function(
  shp,
  file_name,
  out_dir = getwd(),
  extension = c("csv", "xlsx"),
  overwrite = FALSE
) {
  if (!inherits(shp, "sf")) {
    cli::cli_abort("Argument {.arg shp} must be an {.cls sf} object.")
  }
  check_extension(extension, c("csv", "xlsx"))
  dat <- point_layer_to_table(shp)

  return(export_table(
    dat,
    file_name,
    out_dir = out_dir,
    extension = extension,
    overwrite = overwrite
  ))
}

# Internal helpers ----

#' Replace the geometry of a point layer with WGS84 coordinates
#'
#' @param shp An `sf` object.
#' @param call Environment reported in error messages.
#' @return `shp` without geometry, plus `longitude` and `latitude`.
#' @keywords internal
#' @noRd
point_layer_to_table <- function(shp, call = rlang::caller_env()) {
  geom <- sf::st_geometry(shp)
  is_empty <- sf::st_is_empty(geom)
  is_point <- sf::st_geometry_type(geom) == "POINT"
  layer_type <- sf::st_geometry_type(geom, by_geometry = FALSE)
  if (layer_type != "POINT" && !(any(is_point) && all(is_point | is_empty))) {
    cli::cli_abort(
      c(
        "Argument {.arg shp} must have only {.val POINT} geometries.",
        i = "Convert single-part multipoints with {.code sf::st_cast(shp, \"POINT\")}."
      ),
      call = call
    )
  }
  if (is.na(sf::st_crs(geom))) {
    cli::cli_abort(
      c(
        "Argument {.arg shp} has no CRS, so its coordinates cannot be converted.",
        i = "Set it with {.fn sf::st_set_crs}."
      ),
      call = call
    )
  }

  dat <- sf::st_drop_geometry(shp)
  other_geometry <- names(dat)[vapply(dat, inherits, logical(1), what = "sfc")]
  if (length(other_geometry) > 0) {
    cli::cli_abort(
      c(
        "Argument {.arg shp} has more than one geometry column.",
        i = "Drop {.val {other_geometry}} before exporting."
      ),
      call = call
    )
  }
  taken <- intersect(c("longitude", "latitude"), names(dat))
  if (length(taken) > 0) {
    cli::cli_abort(
      c(
        "Argument {.arg shp} already has {.val {taken}} column{?s}.",
        i = "Drop or rename {cli::qty(taken)}{?it/them} before exporting."
      ),
      call = call
    )
  }

  # sf stores longitude first, but swaps the axes here with st_axis_order(TRUE).
  old_axis_order <- sf::st_axis_order(FALSE)
  on.exit(sf::st_axis_order(old_axis_order), add = TRUE)
  geom <- sf::st_transform(geom[!is_empty], 4326)
  coords <- matrix(NA_real_, nrow(shp), 2)
  if (length(geom) > 0) {
    coords[!is_empty, ] <- sf::st_coordinates(geom)[, c("X", "Y")]
  }
  # The tolerance absorbs rounding in points on the antimeridian or a pole.
  is_valid <- is.finite(coords[, 1]) &
    is.finite(coords[, 2]) &
    abs(coords[, 1]) <= 180 + 1e-9 &
    abs(coords[, 2]) <= 90 + 1e-9
  if (!all(is_valid[!is_empty])) {
    cli::cli_abort(
      c(
        "Some points in {.arg shp} have no valid location in EPSG:4326.",
        i = "Check the CRS and the coordinates of the layer.",
        i = "Drop unused Z or M values with {.fn sf::st_zm}."
      ),
      call = call
    )
  }

  dat$longitude <- coords[, 1]
  dat$latitude <- coords[, 2]
  return(dat)
}
