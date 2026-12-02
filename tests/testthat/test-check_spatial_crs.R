# Fixtures ----

local_points_sf <- function() {
  return(sf::st_sf(
    id = 1:2,
    geometry = sf::st_sfc(
      sf::st_point(c(-46.63, -23.55)),
      sf::st_point(c(-46.70, -23.60)),
      crs = 4326
    )
  ))
}

local_spatial_dir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  pts <- local_points_sf()
  sf::st_write(pts, file.path(dir, "pontos.geojson"), quiet = TRUE)
  sf::st_write(pts, file.path(dir, "pontos.gpkg"), quiet = TRUE)
  return(dir)
}

# check_spatial_crs() ----

test_that("check_spatial_crs() returns one row per layer when all match", {
  dir <- local_spatial_dir()
  writeLines("leia-me", file.path(dir, "README.txt"))

  expect_message(out <- check_spatial_crs(dir, 4326), "2 spatial files")
  expect_s3_class(out, "tbl_df")
  expect_named(out, c("file", "layer", "crs", "match"))
  expect_setequal(out$file, c("pontos.geojson", "pontos.gpkg"))
  expect_equal(out$crs, c("EPSG:4326", "EPSG:4326"))
  expect_true(all(out$match))
})

test_that("check_spatial_crs() names the file whose CRS differs", {
  dir <- local_spatial_dir()
  sub <- file.path(dir, "utm")
  dir.create(sub)
  sf::st_write(
    sf::st_transform(local_points_sf(), 31983),
    file.path(sub, "pontos_utm.gpkg"),
    quiet = TRUE
  )

  expect_error(check_spatial_crs(dir, 4326), "utm/pontos_utm.gpkg")
  expect_error(check_spatial_crs(dir, 4326), "EPSG:31983")
})

test_that("check_spatial_crs() checks every layer of a GeoPackage", {
  dir <- withr::local_tempdir()
  gpkg <- file.path(dir, "camadas.gpkg")
  sf::st_write(local_points_sf(), gpkg, layer = "wgs", quiet = TRUE)
  sf::st_write(
    sf::st_transform(local_points_sf(), 31983),
    gpkg,
    layer = "utm",
    quiet = TRUE
  )

  expect_error(check_spatial_crs(dir, 4326), "camadas.gpkg.*utm")
  expect_error(check_spatial_crs(gpkg, 31983), "camadas.gpkg.*wgs")
})

test_that("check_spatial_crs() reads GeoParquet and Shapefile CRS", {
  dir <- withr::local_tempdir()
  utm <- sf::st_transform(local_points_sf(), 31983)
  suppressWarnings(
    sfarrow::st_write_parquet(utm, file.path(dir, "pontos.parquet"))
  )
  sf::st_write(utm, file.path(dir, "pontos.shp"), quiet = TRUE)

  expect_message(out <- check_spatial_crs(dir, 31983), "2 spatial files")
  expect_setequal(out$file, c("pontos.parquet", "pontos.shp"))
  expect_equal(out$crs, c("EPSG:31983", "EPSG:31983"))

  expect_error(check_spatial_crs(dir, 4326), "pontos.parquet")
  expect_error(check_spatial_crs(dir, 4326), "pontos.shp")
})

test_that("check_spatial_crs() accepts a vector of files", {
  dir <- local_spatial_dir()
  files <- file.path(dir, c("pontos.geojson", "pontos.gpkg"))

  expect_message(out <- check_spatial_crs(files, 4326), "2 spatial files")
  expect_equal(nrow(out), 2)
})

test_that("check_spatial_crs() rejects a description stating another EPSG", {
  dir <- local_spatial_dir()

  expect_error(
    check_spatial_crs(
      dir,
      4326,
      description = "Projecao SIRGAS 2000 (EPSG:31983)."
    ),
    "31983"
  )
  expect_error(
    check_spatial_crs(dir, 4326, description = "epsg: 4326 e EPSG:31983"),
    "31983"
  )
  expect_message(
    check_spatial_crs(dir, 4326, description = "Coordenadas em EPSG: 4326."),
    "2 spatial files"
  )
})

test_that("check_spatial_crs() errors when there is nothing to check", {
  dir <- withr::local_tempdir()
  writeLines("a,b", file.path(dir, "tabela.csv"))

  expect_error(check_spatial_crs(dir, 4326), "No spatial files")
  expect_error(
    check_spatial_crs(file.path(dir, "nada"), 4326),
    "does not exist"
  )
})

test_that("check_spatial_crs() validates epsg", {
  dir <- local_spatial_dir()

  expect_error(check_spatial_crs(dir, "4326"), "epsg")
  expect_error(check_spatial_crs(dir, c(4326, 31983)), "epsg")
  expect_error(check_spatial_crs(dir, 4326.5), "epsg")
  expect_error(check_spatial_crs(dir, NA_real_), "epsg")
})

# Review fixes ----

local_geoparquet <- function(path, crs_member) {
  src <- withr::local_tempfile(fileext = ".parquet")
  suppressWarnings(sfarrow::st_write_parquet(local_points_sf(), src))
  tab <- arrow::read_parquet(src, as_data_frame = FALSE)
  tab$metadata$geo <- paste0(
    '{"version":"1.0.0","primary_column":"geometry","columns":{',
    '"geometry":{"encoding":"WKB","geometry_types":["Point"]',
    crs_member,
    "}}}"
  )
  arrow::write_parquet(tab, path)
  return(invisible(path))
}

test_that("check_spatial_crs() skips a plain tabular parquet", {
  dir <- local_spatial_dir()
  arrow::write_parquet(data.frame(a = 1:2), file.path(dir, "tabela.parquet"))

  expect_message(out <- check_spatial_crs(dir, 4326), "2 spatial files")
  expect_false("tabela.parquet" %in% out$file)
})

test_that("check_spatial_crs() reads GeoParquet crs variants", {
  dir <- withr::local_tempdir()
  projjson <- sf::st_crs(31983)$ProjJson
  local_geoparquet(
    file.path(dir, "projjson.parquet"),
    paste0(',"crs":', projjson)
  )
  local_geoparquet(file.path(dir, "absent.parquet"), "")
  local_geoparquet(file.path(dir, "null.parquet"), ',"crs":null')

  expect_message(
    out <- check_spatial_crs(file.path(dir, "projjson.parquet"), 31983),
    "1 spatial file"
  )
  expect_equal(out$crs, "EPSG:31983")
  expect_message(check_spatial_crs(file.path(dir, "absent.parquet"), 4326))
  expect_error(
    check_spatial_crs(file.path(dir, "null.parquet"), 4326),
    "null.parquet.*none"
  )
})

test_that("check_spatial_crs() uses the primary geometry column's crs", {
  path <- withr::local_tempfile(fileext = ".parquet")
  src <- withr::local_tempfile(fileext = ".parquet")
  suppressWarnings(sfarrow::st_write_parquet(local_points_sf(), src))
  tab <- arrow::read_parquet(src, as_data_frame = FALSE)
  tab$metadata$geo <- paste0(
    '{"primary_column":"geometry","columns":{',
    '"outra":{"encoding":"WKB","crs":null},',
    '"geometry":{"encoding":"WKB","crs":"EPSG:31983"}}}'
  )
  arrow::write_parquet(tab, path)

  expect_message(out <- check_spatial_crs(path, 31983))
  expect_equal(out$crs, "EPSG:31983")
})

test_that("check_spatial_crs() skips attribute-only GeoPackage layers", {
  dir <- withr::local_tempdir()
  gpkg <- file.path(dir, "camadas.gpkg")
  sf::st_write(local_points_sf(), gpkg, layer = "pontos", quiet = TRUE)
  sf::st_write(data.frame(x = 1), gpkg, layer = "atributos", quiet = TRUE)

  expect_message(out <- check_spatial_crs(gpkg, 4326), "1 spatial file")
  expect_equal(out$layer, "pontos")
})

test_that("check_spatial_crs() reports names containing braces", {
  dir <- withr::local_tempdir()
  sf::st_write(
    sf::st_transform(local_points_sf(), 31983),
    file.path(dir, "pontos{1}.geojson"),
    quiet = TRUE
  )

  expect_error(
    check_spatial_crs(dir, 4326),
    "pontos\\{1\\}",
    class = "rlang_error"
  )
})

test_that("check_spatial_crs() reads EPSG codes in several description styles", {
  dir <- local_spatial_dir()

  for (desc in c("EPSG 31983", "EPSG::31983", "EPSG-31983", "epsg=31983")) {
    expect_error(check_spatial_crs(dir, 4326, description = desc), "31983")
  }
  expect_error(check_spatial_crs(dir, 4326, description = NA), "description")
  expect_no_warning(
    expect_error(
      check_spatial_crs(dir, 4326, description = "EPSG:99999999999"),
      "99999999999"
    )
  )
})

test_that("check_spatial_crs() rejects epsg codes it cannot use", {
  dir <- local_spatial_dir()

  expect_error(check_spatial_crs(dir, Inf), "epsg")
  expect_error(check_spatial_crs(dir, 999999), "999999")
})

test_that("check_spatial_crs() expands folders inside a path vector", {
  dir <- local_spatial_dir()
  other <- withr::local_tempdir()
  sf::st_write(
    local_points_sf(),
    file.path(other, "extra.geojson"),
    quiet = TRUE
  )
  extra <- file.path(other, "extra.geojson")

  expect_message(
    out <- check_spatial_crs(c(dir, extra, extra), 4326),
    "3 spatial files"
  )
  expect_equal(nrow(out), 3)
})

test_that("check_spatial_crs() names a file it cannot open", {
  dir <- withr::local_tempdir()
  writeLines("lixo", file.path(dir, "quebrado.gpkg"))

  expect_error(check_spatial_crs(dir, 4326), "quebrado.gpkg")
})

test_that("check_spatial_crs() handles Shapefile .prj edge cases", {
  dir <- withr::local_tempdir()
  utm <- sf::st_transform(local_points_sf(), 31983)
  sf::st_write(utm, file.path(dir, "sem_prj.shp"), quiet = TRUE)
  file.remove(file.path(dir, "sem_prj.prj"))

  expect_error(check_spatial_crs(dir, 31983), "sem_prj.shp.*none")

  file.remove(list.files(dir, full.names = TRUE))
  sf::st_write(utm, file.path(dir, "sem_id.shp"), quiet = TRUE)
  prj <- file.path(dir, "sem_id.prj")
  wkt <- readLines(prj, warn = FALSE)
  writeLines(gsub("SIRGAS_2000_UTM_Zone_23S", "Minha_Projecao", wkt), prj)

  expect_message(out <- check_spatial_crs(dir, 31983), "1 spatial file")
  expect_equal(out$crs, "Minha_Projecao")
})

test_that("check_spatial_crs() accepts upper-case extensions", {
  dir <- withr::local_tempdir()
  sf::st_write(
    local_points_sf(),
    file.path(dir, "PONTOS.GEOJSON"),
    quiet = TRUE
  )

  expect_message(out <- check_spatial_crs(dir, 4326), "1 spatial file")
  expect_equal(out$file, "PONTOS.GEOJSON")
})

test_that("check_spatial_crs() reads geo metadata stored only in the footer", {
  # Written by pyarrow: `geo` added to the footer after an ARROW:schema
  # without it, so the Arrow schema metadata does not carry `geo`.
  path <- test_path("fixtures", "geo_footer_only.parquet")

  expect_error(check_spatial_crs(path, 4326), "geo_footer_only.*31983")
  expect_message(out <- check_spatial_crs(path, 31983), "1 spatial file")
  expect_equal(out$crs, "EPSG:31983")
})

test_that("check_spatial_crs() aborts when the primary column has no entry", {
  path <- withr::local_tempfile(fileext = ".parquet")
  src <- withr::local_tempfile(fileext = ".parquet")
  suppressWarnings(sfarrow::st_write_parquet(local_points_sf(), src))
  tab <- arrow::read_parquet(src, as_data_frame = FALSE)
  tab$metadata$geo <- paste0(
    '{"primary_column":"geom","columns":{',
    '"geometry":{"encoding":"WKB","crs":"EPSG:31983"}}}'
  )
  arrow::write_parquet(tab, path)

  expect_error(check_spatial_crs(path, 4326), basename(path))
  expect_error(check_spatial_crs(path, 4326), "geom")
})

test_that("check_spatial_crs() matches CRS84 to 4326 whatever the axis order", {
  path <- withr::local_tempfile(fileext = ".parquet")
  local_geoparquet(path, "")
  old <- sf::st_axis_order(TRUE)
  withr::defer(sf::st_axis_order(old))

  expect_message(check_spatial_crs(path, 4326), "1 spatial file")
  expect_true(sf::st_axis_order())
})

test_that("check_spatial_crs() rejects epsg outside the integer range", {
  dir <- local_spatial_dir()

  expect_error(check_spatial_crs(dir, 2^32 + 4326), "epsg")
})

test_that("check_spatial_crs() lists a file once when given twice", {
  dir <- local_spatial_dir()
  again <- file.path(dir, ".", "pontos.geojson")

  expect_message(
    out <- check_spatial_crs(c(dir, again), 4326),
    "2 spatial files"
  )
  expect_equal(nrow(out), 2)
  expect_false(again %in% out$file)
})
