# utilscidados 0.3.0

## Breaking changes

* Changed `export_table()` and `export_shapefile()` to raise an error when
  a requested format fails to write, and to remove that format's file. They
  used to warn and return fewer paths, except for Shapefile. Skipping xlsx
  above Excel's limits still only warns (#46).
* Changed `export_shapefile()` to write Shapefile text in UTF-8, with a
  `.cpg` file. Characters outside Latin-1 used to become "?". Accented
  letters now take two of the 254 bytes in a text field, so long text can
  be cut sooner, with a warning (#45).

## New features

* Added `export_geopackage()`, which writes a named list of `sf` objects
  as layers of one GeoPackage (#47).
* Added `export_point_table()`, which writes a point layer to csv and xlsx
  with `longitude` and `latitude` columns in EPSG:4326 (#48).
* Added support for a named list of tables in `build_data_dictionary()`.
  It returns one dictionary with a `tabela` column, and `tbl_description`
  accepts a `table_name` column to tell the tables apart (#49).
* Added `zip_shapefile()`, which packs an exported Shapefile into one
  tested archive and removes the loose files (#45).

## Documentation

* Documented the `"dataverse"` preset of `export_shapefile()` as legacy.
  It still writes geojson, gpkg, shp and geoparquet, and new code should
  list its formats (#45).

## Dependencies

* Added `zip` to Imports.

# utilscidados 0.2.0

## Breaking changes

* Removed the `template_sheet` argument of `create_metadata_sheet()`. The
  new sheet is built from the package's field list instead of cloned from
  another sheet (#34).
* Changed `update_metadata()` to raise an error for an unknown field key,
  and for a known field the sheet has no row for. Both used to warn and
  drop the value. The error for a missing row says the sheet predates the
  field (#34).
* Changed `distributor` to a multi-row field, like `subject`, `contact`,
  and `geographic_coverage`. The new `topic_classification` field is
  multi-row too. Updating either with a single value clears the field's
  other rows (#34).
* Changed the data frame `update_metadata()` returns invisibly to include
  column `D` (Preenchimento) for sheets made by
  `create_metadata_workbook()` or `create_metadata_sheet()` (#34).
* Changed `validate_metadata()` to also require `Título` and
  `Descrição`, following the required fields of the new sheet
  layout (#34).
* Changed `read_metadata()` to require `sheet_name` for workbooks with
  more than one sheet. It used to read the first sheet silently (#33).
* Replaced `openxlsx` with `openxlsx2` (>= 1.31) for every workbook read
  and write (#41). Visible differences:
  * Auto column widths differ by about one character.
  * `export_tables_to_excel()` replaces characters Excel forbids in sheet
    names with `_` and warns.
  * `read_metadata()` reads explicit empty-string cells as `NA`.
  * The data frame `update_metadata()` returns invisibly has columns `A`,
    `B`, `C` instead of `X1`, `X2`, `X3`.
  * `NaN` cells show `#VALUE!` instead of `#NUM!`.
  * Datetime cells keep the `yyyy/mm/dd hh:mm:ss` format, but openxlsx2
    stores it as `yyyy\/mm\/dd hh:mm:ss`. Excel shows both the same way.

## New features

* Added `create_metadata_workbook()`, which writes a workbook with one
  blank metadata sheet per dataset (#34).
* Added rows for related publications to new metadata sheets:
  `related_datasets`, `publication_citation`, `publication_url`,
  `publication_id_type`, and `publication_id`. Also added
  `topic_classification` (#34).
* Changed new metadata sheets to a four-column layout (Termo, Campo,
  Valor, Preenchimento) with sections, required fields in bold, frozen
  headers, and a landscape A4 print setup (#34).
* Added `check_spatial_crs()`, which checks that shipped GeoJSON,
  GeoPackage, Shapefile, and GeoParquet files use the EPSG code stated in
  the metadata. When given the dataset description, it also checks that
  every EPSG code mentioned there matches (#37).
* Added a row for the geometry column of `sf` inputs to
  `build_data_dictionary()`, with the geometry type and CRS (#35).

## Bug fixes

* Fixed `export_table()` and `export_tables_to_excel()` writing xlsx
  files above Excel's limit of 1,048,575 data rows and 16,384 columns.
  `export_table()` now skips the xlsx file with a warning when it comes
  from `"all"` or `"dataverse"`, and aborts when `"xlsx"` is requested by
  name. `export_tables_to_excel()` aborts before writing (#42).
* Fixed `read_metadata()` reading the wrong column when column A is
  empty (#41).
* Fixed `read_metadata()` raising an opaque error for an unknown sheet
  name or index. It now lists the available sheets (#33).

# utilscidados 0.1.0

First working release.

## Breaking changes

* Renamed `build_readme()` to `write_dataset_readme()`,
  `build_documentation()` to `build_data_dictionary()`, and
  `create_documentation_index()` to `build_file_index()`. The old names
  are gone, with no deprecated aliases.
* Changed `write_dataset_readme()` and `export_tables_to_excel()` to keep
  existing files by default. Pass `overwrite = TRUE` to replace them
  (#12).
* Changed `export_shapefile()` to raise an error and remove partial files
  when a Shapefile write fails. It previously only warned (#3).
* Removed `write_with_check()` and unused internal workbook formatting
  helpers (#20).

## New features

* Added `make_short_names()`, which shortens column names to fit a byte
  limit (10 by default, the Shapefile limit) and keeps them unique (#3).
* Added `short_names` to `build_data_dictionary()`. It adds a
  `Nome no Shapefile` column with each column's Shapefile name (#3).
* Added a `max_wait` timeout and checks on the polling settings to
  `mapbox_upload()` (#14).
* Added the CRS of each format to the `export_shapefile()` summary.
  GeoJSON uses EPSG:4326, and other formats keep the input CRS (#15).

## Bug fixes

* Fixed `export_shapefile()` failing and leaving an empty Shapefile when
  long column names collided after abbreviation. It now shortens names
  with `make_short_names()` and checks the feature and field counts after
  writing (#3).
* Fixed duplicate sheet names in `export_tables_to_excel()` after
  truncation, including case-insensitive collisions (#11).
* Fixed table, spatial, and Mapbox exports accepting names that become
  empty after sanitizing. They now stop before creating files or
  starting uploads (#13).
* Fixed infinite ranges and `NaN` percentages in
  `build_data_dictionary()` for empty date, datetime, and zero-row
  columns. It also rejects invalid or duplicate manual descriptions
  (#16, #17).
* Fixed `create_metadata_sheet()` saving the workbook before initial
  values were applied. It also clones the template's formatting (#9).
* Fixed `update_metadata()` leaving stale repeated values. It also
  rejects updates beyond the template's row capacity (#10).
* Fixed `write_dataset_readme()` writing the literal text `NA` for
  missing descriptions. It now writes `[TODO]` (#18).

## Dependencies

* Removed `readr` and `writexl`. `export_table()` now writes RDS with
  base R and XLSX with `openxlsx`, with the same output as before (#21).

# utilscidados 0.0.2

## New features

* Added `build_readme()`, which generates a bilingual
  (English/Portuguese) `README.txt` skeleton for a set of dataset files
  and their join keys.
* Added `read_metadata()`, `update_metadata()`, `create_metadata_sheet()`,
  and `validate_metadata()` to manage the Dataverse metadata workbook.
  They read and write fields by their Portuguese labels, clone a
  template sheet for a new dataset, and flag missing required fields,
  too few keywords, or leftover placeholders.
* Added support for logical columns in `build_documentation()`.

## Documentation

* Fixed an unresolved roxygen link to `write_with_check()`.
* Updated the package description, README, and package docs to cover
  the README and metadata workbook helpers.
* Added the maintainer's ORCID and pointed URLs at the `portalcidados`
  repository.
