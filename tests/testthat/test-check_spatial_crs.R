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
