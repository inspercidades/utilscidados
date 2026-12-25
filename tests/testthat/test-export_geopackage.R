local_network <- function() {
  parking <- sf::st_sf(
    id = 1:3,
    geometry = sf::st_sfc(
      sf::st_point(c(-38.5, -3.7)),
      sf::st_point(c(-38.4, -3.6)),
      sf::st_point(c(-38.3, -3.5)),
      crs = 4326
    )
  )
  segments <- sf::st_sf(
    nome = c("A", "B"),
    geometry = sf::st_sfc(
      sf::st_linestring(rbind(c(0, 0), c(1, 1))),
      sf::st_linestring(rbind(c(1, 1), c(2, 2))),
      crs = 31984
    )
  )
  return(list(paraciclos = parking, `Trechos de via` = segments))
}

test_that("export_geopackage() writes each list element as a layer", {
  out_dir <- withr::local_tempdir()
  layers <- local_network()

  path <- suppressMessages(
    export_geopackage(layers, "Rede Cicloviária", out_dir)
  )

  expect_identical(path, file.path(out_dir, "rede_ciclovi_ria.gpkg"))
  expect_identical(list.files(out_dir), "rede_ciclovi_ria.gpkg")
  expect_identical(sf::st_layers(path)$name, names(layers))

  parking <- sf::st_read(path, "paraciclos", quiet = TRUE)
  segments <- sf::st_read(path, "Trechos de via", quiet = TRUE)
  expect_equal(parking$id, 1:3)
  expect_equal(
    sf::st_coordinates(parking),
    sf::st_coordinates(layers$paraciclos)
  )
  expect_equal(segments$nome, c("A", "B"))
  expect_equal(sf::st_crs(parking)$epsg, 4326)
  expect_equal(sf::st_crs(segments)$epsg, 31984)
})

test_that("export_geopackage() reports the CRS of each layer", {
  messages <- capture.output(
    export_geopackage(local_network(), "rede", withr::local_tempdir()),
    type = "message"
  )

  expect_true(any(grepl("paraciclos.*EPSG:4326", messages)))
  expect_true(any(grepl("Trechos de via.*EPSG:31984", messages)))
})

test_that("export_geopackage() keeps an existing file unless overwrite = TRUE", {
  out_dir <- withr::local_tempdir()
  layers <- local_network()
  path <- suppressMessages(export_geopackage(layers, "rede", out_dir))

  expect_warning(
    skipped <- suppressMessages(
      export_geopackage(layers["paraciclos"], "rede", out_dir)
    ),
    "already exists"
  )
  expect_length(skipped, 0)
  expect_length(sf::st_layers(path)$name, 2)

  # Overwriting replaces the whole file, so old layers do not linger.
  suppressMessages(
    export_geopackage(layers["paraciclos"], "rede", out_dir, overwrite = TRUE)
  )
  expect_identical(sf::st_layers(path)$name, "paraciclos")
  expect_equal(sf::st_layers(path)$features, 3)
})

test_that("export_geopackage() keeps a source column named fid", {
  layers <- local_network()
  layers$paraciclos$fid <- c(7L, 7L, 1L)

  path <- suppressMessages(
    export_geopackage(layers, "rede", withr::local_tempdir())
  )
  parking <- sf::st_read(path, "paraciclos", quiet = TRUE)
  expect_equal(parking$fid, c(7L, 7L, 1L))
})

test_that("export_geopackage() aborts and removes the file when a layer fails", {
  out_dir <- withr::local_tempdir()
  layers <- local_network()
  suppressMessages(export_geopackage(layers, "rede", out_dir))
  # GeoPackage names its geometry column `geom` and would drop this attribute.
  layers[[2]]$geom <- c("x", "y")

  expect_error(
    suppressMessages(
      export_geopackage(layers, "rede", out_dir, overwrite = TRUE)
    ),
    "Failed to export GeoPackage"
  )
  expect_length(list.files(out_dir), 0)
})

test_that("export_geopackage() validates its input before writing", {
  out_dir <- file.path(withr::local_tempdir(), "new-output")
  layers <- local_network()
  bad_layers <- list(
    layers[[1]],
    list(),
    unname(layers),
    stats::setNames(layers, c("a", "")),
    list(a = layers[[1]], b = data.frame(id = 1))
  )

  for (bad in bad_layers) {
    expect_error(export_geopackage(bad, "rede", out_dir), "layers")
  }
  # GeoPackage layer names ignore case, so these would share one layer.
  expect_error(
    export_geopackage(stats::setNames(layers, c("a", "A")), "rede", out_dir),
    "unique"
  )
  expect_error(export_geopackage(layers, "...", out_dir), "file_name")
  expect_error(export_geopackage(layers, out_dir = out_dir), "file_name")
  expect_false(dir.exists(out_dir))
})

test_that("check_gpkg_layers() names layers with missing rows or columns", {
  layers <- local_network()
  path <- suppressMessages(
    export_geopackage(layers, "rede", withr::local_tempdir())
  )
  expect_no_error(utilscidados:::check_gpkg_layers(path, layers))

  longer <- layers
  longer[[1]] <- rbind(layers[[1]], layers[[1]])
  expect_error(utilscidados:::check_gpkg_layers(path, longer), "paraciclos")

  wider <- layers
  wider[[2]]$extra <- 1
  expect_error(utilscidados:::check_gpkg_layers(path, wider), "Trechos de via")

  absent <- c(layers, list(ausente = layers[[1]]))
  expect_error(utilscidados:::check_gpkg_layers(path, absent), "ausente")
})
