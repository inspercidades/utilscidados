# check_spatial_crs ----

#' Check the CRS of Spatial Files Against the Stated EPSG Code
#'
#' Reads the coordinate reference system (CRS) of every spatial file in a
#' folder, or of a set of files, and aborts if any of them differs from the
#' EPSG code stated in the dataset metadata.
#'
#' @param path Character. Folders, scanned recursively, and/or file paths.
#'   Only `.geojson`, `.gpkg`, `.shp` and `.parquet` files are checked;
#'   other files, including zipped ones, are ignored.
#' @param epsg A single whole number with the EPSG code the metadata states,
#'   such as `4326`. It must be a code that [sf::st_crs()] knows.
#' @param description Optional character scalar with the metadata
#'   description. Every EPSG code mentioned in it, written as `EPSG:4326`,
#'   `EPSG 4326`, `EPSG::4326`, `EPSG-4326` or `EPSG=4326`
#'   (case-insensitive), must match `epsg`. This check runs before any file
#'   is read.
#'
#' @details
#' * GeoJSON, GeoPackage and Shapefile CRS come from [sf::st_layers()], so
#'   only the layer headers are read. Every spatial layer of a GeoPackage is
#'   checked; attribute-only tables are skipped.
#' * GeoParquet CRS comes from the `geo` entry of the Parquet schema
#'   metadata, using the primary geometry column. Following the GeoParquet
#'   specification, a column without a `crs` entry is in OGC:CRS84 and a
#'   `null` `crs` means no CRS. A Parquet file without `geo` metadata is a
#'   plain table and is skipped.
#' * A file matches when its CRS is equivalent to `sf::st_crs(epsg)`
#'   (compared with `==`), so a Shapefile whose `.prj` describes EPSG:31983
#'   without naming the code still matches `epsg = 31983`. The comparison
#'   ignores axis order, so OGC:CRS84 matches EPSG:4326.
#' * A file without a CRS never matches.
#'
#' @return Invisibly, a tibble with one row per spatial layer and the
#'   columns `file` (path relative to `path` when `path` is a single folder),
#'   `layer`, `crs` (such as `"EPSG:4326"`) and `match`. The function aborts
#'   instead of returning when any layer does not match.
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
    is.finite(epsg) &&
    epsg > 0 &&
    epsg == round(epsg)
  if (!is_whole) {
    cli::cli_abort("{.arg epsg} must be a single whole number, such as 4326.")
  }
  target <- suppressWarnings(sf::st_crs(epsg))
  if (is.na(target)) {
    cli::cli_abort("{.arg epsg} {epsg} is not an EPSG code that sf knows.")
  }
  epsg <- as.integer(epsg)

  if (!is.null(description)) {
    check_description_epsg(description, epsg)
  }

  files <- list_spatial_files(path)
  rows <- lapply(seq_along(files$file), function(i) {
    crs_list <- read_file_crs(files$full_path[i])
    return(tibble::tibble(
      file = rep(files$file[i], length(crs_list)),
      layer = names(crs_list) %||% character(),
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
  if (nrow(out) == 0) {
    cli::cli_abort("No spatial layers found in {.file {path}}.")
  }

  if (!all(out$match)) {
    bad <- out[!out$match, ]
    lines <- sprintf("%s [%s]: %s", bad$file, bad$layer, bad$crs)
    lines <- gsub("([{}])", "\\1\\1", lines)
    cli::cli_abort(c(
      "{nrow(bad)} layer{?s} {?is/are} not in EPSG:{epsg}:",
      rlang::set_names(lines, "x")
    ))
  }

  n_files <- length(unique(out$file))
  cli::cli_inform(
    "Checked {n_files} spatial file{?s}: all in EPSG:{epsg}."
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
  if (!rlang::is_string(description)) {
    cli::cli_abort("{.arg description} must be a single string.", call = call)
  }
  pattern <- stringr::regex("EPSG[\\s:=-]*(\\d+)", ignore_case = TRUE)
  codes <- stringr::str_match_all(description, pattern)[[1]][, 2]
  bad <- unique(codes[codes != as.character(epsg)])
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
#' Folders in `path` are scanned recursively; files are kept as given.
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

  full_path <- unique(unlist(lapply(path, function(p) {
    if (!dir.exists(p)) {
      return(p)
    }
    return(file.path(p, list.files(p, recursive = TRUE)))
  })))
  file <- full_path
  if (length(path) == 1 && dir.exists(path)) {
    file <- list.files(path, recursive = TRUE)
  }

  keep <- grepl("\\.(geojson|gpkg|shp|parquet)$", file, ignore.case = TRUE)
  if (!any(keep)) {
    cli::cli_abort("No spatial files found in {.file {path}}.", call = call)
  }
  return(list(file = file[keep], full_path = full_path[keep]))
}

#' Read the CRS of each spatial layer in a file
#'
#' @return A named list of `crs` objects, one per spatial layer. Empty when
#'   the file has no spatial layer.
#' @keywords internal
#' @noRd
read_file_crs <- function(path, call = rlang::caller_env()) {
  read <- if (grepl("\\.parquet$", path, ignore.case = TRUE)) {
    read_parquet_crs
  } else {
    read_layers_crs
  }
  crs_list <- tryCatch(read(path), error = function(e) {
    cli::cli_abort("Could not read {.file {path}}.", parent = e, call = call)
  })
  return(crs_list)
}

#' Read the CRS of each spatial layer with GDAL
#' @keywords internal
#' @noRd
read_layers_crs <- function(path) {
  layers <- sf::st_layers(path)
  spatial <- !is.na(unlist(layers$geomtype))
  return(rlang::set_names(layers$crs[spatial], layers$name[spatial]))
}

#' Read the CRS of a GeoParquet file from its `geo` schema metadata
#'
#' @return A named list with one `crs`, or an empty list for a Parquet file
#'   without `geo` metadata.
#' @keywords internal
#' @noRd
read_parquet_crs <- function(path) {
  geo <- arrow::open_dataset(path)$schema$metadata$geo
  if (is.null(geo)) {
    return(list())
  }
  members <- json_members(geo)
  columns <- json_members(members[["columns"]])
  column <- json_members(columns[[json_string(members[["primary_column"]])]])
  crs_json <- column[["crs"]]
  crs <- if (is.null(crs_json)) {
    sf::st_crs("OGC:CRS84")
  } else if (crs_json == "null") {
    sf::st_crs(NA)
  } else if (startsWith(crs_json, '"')) {
    sf::st_crs(json_string(crs_json))
  } else {
    sf::st_crs(crs_json)
  }
  layer <- sub("\\.[^.]+$", "", basename(path))
  return(rlang::set_names(list(crs), layer))
}

#' Split a JSON object into its top-level members
#'
#' @param json A JSON object as a string. Assumed valid JSON.
#' @return A named list of raw JSON values (strings), named by the decoded
#'   keys.
#' @keywords internal
#' @noRd
json_members <- function(json) {
  str <- '"(?:[^"\\\\]|\\\\.)*+"'
  value <- paste0(
    "(?<v>[{\\[](?:[^{}\\[\\]\"]++|",
    str,
    "|(?&v))*+[}\\]]|",
    str,
    "|[^,{}\\[\\]\"\\s]++)"
  )
  member <- paste0("(", str, ")\\s*+:\\s*+", value)
  inner <- sub("^\\s*\\{(.*)\\}\\s*$", "\\1", json)
  found <- regmatches(inner, gregexpr(member, inner, perl = TRUE))[[1]]
  keys <- regmatches(found, regexpr(str, found, perl = TRUE))
  values <- substring(found, nchar(keys) + 1)
  values <- sub("^\\s*:\\s*", "", values)
  keys <- vapply(keys, json_string, character(1))
  return(rlang::set_names(as.list(values), keys))
}

#' Decode a raw JSON string value
#' @keywords internal
#' @noRd
json_string <- function(json) {
  decoded <- arrow::read_json_arrow(
    I(paste0('{"x":', json, "}")),
    schema = arrow::schema(x = arrow::utf8())
  )
  return(decoded$x)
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
  return(crs$Name)
}
