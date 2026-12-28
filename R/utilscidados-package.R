#' utilscidados: Internal Helpers for Insper Cidades Data Work
#'
#' The package supports two recurring workflows at Insper Cidades:
#'
#' 1. Data exports for publication on Insper's Dataverse, including
#'    sanitised file names, column-level metadata (data dictionaries),
#'    README skeletons, and metadata workbook management.
#' 2. A simplified shapefile -> Mapbox Studio (GeoPortal) pipeline,
#'    with WGS84 GeoJSON output and consistent naming.
#'
#' @section Main functions:
#' * [export_table()] - write a data frame to csv / xlsx / parquet / rds / feather
#' * [export_shapefile()] - write an `sf` object to geojson / gpkg / shp / geoparquet
#' * [export_geopackage()] - write a list of `sf` objects as layers of one gpkg
#' * [zip_shapefile()] - zip an exported Shapefile and remove the loose files
#' * [export_tables_to_excel()] - write a list of data frames to a multi-sheet xlsx
#' * [export_point_table()] - write a point layer as a table with longitude
#'   and latitude
#' * [mapbox_upload()] - upload an `sf` object to Mapbox Studio as a tileset
#' * [build_data_dictionary()] - build a column-level data dictionary
#' * [build_file_index()] - build an index of file/table names
#' * [write_dataset_readme()] - generate a bilingual README.txt skeleton
#' * [read_metadata()] / [update_metadata()] - read or write values in a
#'   Dataverse metadata workbook
#' * [create_metadata_workbook()] / [create_metadata_sheet()] - create a
#'   metadata workbook, or add a blank sheet for a new dataset
#' * [validate_metadata()] - check a metadata sheet for missing fields or
#'   placeholder markers
#' * [check_spatial_crs()] - check that shipped spatial files use the EPSG
#'   code stated in the metadata
#'
#' Each project decides which formats it delivers and lists them in
#' `extension`.
#'
#' @keywords internal
"_PACKAGE"
