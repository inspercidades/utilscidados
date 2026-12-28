local_points <- function(crs = 4326) {
  points <- sf::st_sf(
    id = 1:3,
    nome = c("Praça", "Estação", "Terminal"),
    geometry = sf::st_sfc(
      sf::st_point(c(-38.5, -3.7)),
      sf::st_point(c(-38.4, -3.6)),
      sf::st_point(),
      crs = 4326
    )
  )
  return(sf::st_transform(points, crs))
}

test_that("export_point_table() writes csv and xlsx with coordinates", {
  out_dir <- withr::local_tempdir()

  paths <- suppressMessages(
    export_point_table(local_points(31984), "Pontos", out_dir)
  )

  expect_identical(
    paths,
    file.path(out_dir, c("pontos.csv", "pontos.xlsx"))
  )
  expected <- data.frame(
    id = 1:3,
    nome = c("Praça", "Estação", "Terminal"),
    longitude = c(-38.5, -38.4, NA),
    latitude = c(-3.7, -3.6, NA)
  )
  csv <- utils::read.csv(paths[1], encoding = "UTF-8")
  expect_equal(csv, expected, tolerance = 1e-6)
  xlsx <- openxlsx2::read_xlsx(paths[2])
  expect_equal(xlsx, expected, tolerance = 1e-6, ignore_attr = TRUE)
  # NaN would show as an error in Excel; an empty point is a blank cell.
  raw <- openxlsx2::read_xlsx(paths[2], na = "")
  expect_true(is.na(raw$longitude[3]))
})

test_that("export_point_table() writes only the formats requested by name", {
  out_dir <- withr::local_tempdir()

  suppressMessages(
    export_point_table(local_points(), "pontos", out_dir, extension = "csv")
  )
  expect_identical(list.files(out_dir), "pontos.csv")

  # A plain Parquet table would replace the layer's GeoParquet. The
  # "dataverse" preset includes Parquet in export_table().
  for (extension in c("parquet", "dataverse")) {
    expect_error(
      export_point_table(local_points(), "pontos", out_dir, extension),
      "extension"
    )
  }
})

test_that("export_point_table() keeps existing files unless overwrite = TRUE", {
  out_dir <- withr::local_tempdir()
  points <- local_points()
  path <- suppressMessages(export_point_table(points, "p", out_dir, "csv"))

  expect_warning(
    skipped <- suppressMessages(
      export_point_table(points[1, ], "p", out_dir, "csv")
    ),
    "already exists"
  )
  expect_length(skipped, 0)
  expect_equal(nrow(utils::read.csv(path)), 3)

  suppressMessages(
    export_point_table(points[1, ], "p", out_dir, "csv", overwrite = TRUE)
  )
  expect_equal(nrow(utils::read.csv(path)), 1)
})

test_that("export_point_table() aborts above Excel's limits before writing", {
  out_dir <- withr::local_tempdir()
  wide <- cbind(
    local_points(),
    as.data.frame(matrix(1L, nrow = 3, ncol = 16381))
  )

  expect_error(
    suppressMessages(export_point_table(wide, "wide", out_dir)),
    "Cannot write xlsx"
  )
  expect_length(list.files(out_dir), 0)

  paths <- suppressMessages(export_point_table(wide, "wide", out_dir, "csv"))
  expect_identical(basename(paths), "wide.csv")
})

test_that("export_point_table() accepts empty geometries of any type", {
  points <- local_points()
  sf::st_geometry(points)[3] <- sf::st_geometrycollection()

  path <- suppressMessages(
    export_point_table(points, "p", withr::local_tempdir(), "csv")
  )
  expect_equal(utils::read.csv(path)$latitude, c(-3.7, -3.6, NA))
})

test_that("export_point_table() writes longitude first for any axis order", {
  # SIRGAS 2000 (4674) and WGS84 (4326) define latitude first; UTM does not.
  layers <- lapply(c(4326, 4674, 31984), function(crs) local_points(crs)[1, ])

  for (axis_order in c(FALSE, TRUE)) {
    old <- sf::st_axis_order(axis_order)
    withr::defer(sf::st_axis_order(old))
    for (points in layers) {
      path <- suppressMessages(
        export_point_table(points, "p", withr::local_tempdir(), "csv")
      )
      csv <- utils::read.csv(path)
      expect_equal(csv$longitude, -38.5, tolerance = 1e-6)
      expect_equal(csv$latitude, -3.7, tolerance = 1e-6)
    }
    expect_identical(sf::st_axis_order(), axis_order)
  }
})

test_that("export_point_table() exports a layer without rows", {
  path <- suppressMessages(
    export_point_table(local_points()[0, ], "p", withr::local_tempdir(), "csv")
  )
  csv <- utils::read.csv(path)
  expect_equal(nrow(csv), 0)
  expect_identical(names(csv), c("id", "nome", "longitude", "latitude"))
})

test_that("export_point_table() accepts a point on the antimeridian", {
  # PROJ returns -180.00000000000003 for this point.
  edge <- sf::st_sfc(sf::st_point(c(180, 0)), crs = 4326)
  points <- sf::st_sf(id = 1, geometry = sf::st_transform(edge, 32601))

  path <- suppressMessages(
    export_point_table(points, "p", withr::local_tempdir(), "csv")
  )
  expect_equal(abs(utils::read.csv(path)$longitude), 180)
})

test_that("export_point_table() aborts on impossible coordinates", {
  out_dir <- withr::local_tempdir()
  bad_points <- list(c(Inf, -3.7), c(-38.5, 97), c(500, -3.7))

  for (xy in bad_points) {
    points <- local_points()[1, ]
    sf::st_geometry(points) <- sf::st_sfc(sf::st_point(xy), crs = 4326)
    expect_error(export_point_table(points, "p", out_dir, "csv"), "EPSG:4326")
  }
  expect_length(list.files(out_dir), 0)
})

test_that("export_point_table() aborts on layers it cannot convert", {
  out_dir <- file.path(withr::local_tempdir(), "new-output")
  points <- local_points()
  expect_aborts <- function(shp, regexp) {
    expect_error(export_point_table(shp, "p", out_dir), regexp)
  }

  expect_aborts(sf::st_drop_geometry(points), "sf")
  expect_aborts(sf::st_cast(points[1:2, ], "MULTIPOINT"), "POINT")
  expect_aborts(
    suppressWarnings(sf::st_buffer(sf::st_transform(points, 31984), 10)),
    "POINT"
  )
  expect_aborts(sf::st_set_crs(points, NA), "CRS")
  expect_aborts(transform(points, longitude = 1), "longitude")
  two_geometries <- points
  two_geometries$area <- sf::st_buffer(sf::st_geometry(points), 1)
  expect_aborts(two_geometries, "area")

  # This point has no location in WGS84, so it must not become a blank row.
  far <- sf::st_sf(
    id = 1,
    geometry = sf::st_sfc(sf::st_point(c(1e12, 1e12)), crs = 31983)
  )
  expect_aborts(far, "EPSG:4326")
  expect_false(dir.exists(out_dir))
})
