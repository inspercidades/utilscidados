
<!-- README.md is generated from README.Rmd. Please edit that file -->

# utilscidados <img src="man/figures/logo.png" align="right" height="139" alt="utilscidados logo" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/inspercidades/utilscidados/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/inspercidades/utilscidados/actions/workflows/R-CMD-check.yaml)
[![Lint](https://github.com/inspercidades/utilscidados/actions/workflows/lint.yaml/badge.svg)](https://github.com/inspercidades/utilscidados/actions/workflows/lint.yaml)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

Prepares datasets for publication on Insper’s Dataverse and spatial
layers for upload to Mapbox Studio (GeoPortal).

## Installation

``` r
# install.packages("remotes")
remotes::install_github("inspercidades/utilscidados")
```

## What it does

`utilscidados` writes, checks, and documents data files for Insper
Cidades. Each project decides which formats it delivers and lists them
in its own scripts.

## Functions

| Function | Purpose |
|----|----|
| `export_table()` | Write a data frame to csv, xlsx, parquet, rds and/or feather |
| `export_shapefile()` | Write an `sf` object to geojson, gpkg, shp and/or geoparquet |
| `export_geopackage()` | Write a named list of `sf` objects as layers of one gpkg |
| `zip_shapefile()` | Zip an exported Shapefile, test it, and remove the loose files |
| `export_tables_to_excel()` | Write a named list of data frames to a multi-sheet xlsx file |
| `export_point_table()` | Write a point layer to csv and xlsx with longitude and latitude |
| `mapbox_upload()` | Upload an `sf` object to Mapbox Studio (GeoPortal) as a tileset |
| `build_data_dictionary()` | Build a column-level data dictionary for one or more tables |
| `build_file_index()` | Build an index mapping file names to table/sheet names |
| `write_dataset_readme()` | Generate a bilingual (EN/PT) README.txt skeleton |
| `read_metadata()` | Read field values from a Dataverse metadata workbook |
| `update_metadata()` | Write field values into a Dataverse metadata workbook |
| `create_metadata_workbook()` | Create a Dataverse metadata workbook with blank sheets |
| `create_metadata_sheet()` | Add a blank metadata sheet for a new dataset to a workbook |
| `validate_metadata()` | Check a metadata sheet for missing fields or placeholders |
| `check_spatial_crs()` | Check that spatial files use the EPSG code in the metadata |

The exporters share a few rules.

- `export_table()`, `export_shapefile()`, `export_geopackage()`, and
  `mapbox_upload()` sanitize the file name.
- Table and spatial exporters create `out_dir` if needed and skip
  existing files unless `overwrite = TRUE`. The Excel workbook and
  README writers stop instead.
- `extension` takes the formats to write. In `export_table()`,
  `"dataverse"` is a preset for csv, xlsx, and parquet. In
  `export_shapefile()`, it is a legacy preset for geojson, gpkg, shp,
  and geoparquet; list the formats in new code.

## Examples

### Dataverse export

``` r
library(utilscidados)

# 1. Export the data in the formats the project delivers
export_table(
  my_table,
  "indicadores municipais 2024", # sanitized to "indicadores_municipais_2024"
  out_dir = "dataverse-out",
  extension = c("csv", "xlsx", "parquet")
)

# 2. Build the column-level data dictionary
descs <- tibble::tibble(
  col_names = c("cod_mun", "nome_mun", "pop_2022"),
  description = c(
    "Código IBGE do município",
    "Nome do município",
    "População residente no Censo 2022"
  )
)
doc <- build_data_dictionary(my_table, tbl_description = descs)

# 3. Bundle the index + per-table docs into a single workbook
index <- build_file_index(
  name_file = "indicadores_municipais_2024.csv",
  name_table = "indicadores_municipais_2024"
)
export_tables_to_excel(
  tables = list(indice = index, indicadores_municipais_2024 = doc),
  file_name = "dataverse-out/metadados.xlsx"
)
```

### Spatial export with a zipped Shapefile

``` r
export_shapefile(
  my_layer,
  "bairros",
  out_dir = "dataverse-out",
  extension = c("gpkg", "geojson", "geoparquet", "shp")
)
zip_shapefile("dataverse-out", "bairros") # writes dataverse-out/bairros.zip
```

### GeoPortal upload

``` r
camadas <- sf::st_read("source/camada_zoneamento.shp")

# Option A: write WGS84 GeoJSON and an input-CRS GeoPackage locally
export_shapefile(
  camadas,
  "zoneamento_municipal",
  out_dir = "mapbox-upload",
  extension = c("geojson", "gpkg"),
  overwrite = TRUE
)

# Option B: upload directly to Mapbox Studio in one call.
# Requires the suggested mapboxapi package and MAPBOX_SECRET_TOKEN in env.
mapbox_upload(
  camadas,
  username = "insper_cidados",
  tileset_id = "zoneamento_municipal",
  simplify = 0.1, # rmapshaper::ms_simplify(keep = 0.1)
  wait = TRUE
)
```
