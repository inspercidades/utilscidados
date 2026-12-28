local_shapefile <- function(out_dir, file_name = "pontos") {
  points <- sf::st_sf(
    nome = c("Praça", "Estação"),
    geometry = sf::st_sfc(
      sf::st_point(c(-46.6, -23.5)),
      sf::st_point(c(-46.7, -23.6)),
      crs = 4326
    )
  )
  suppressMessages(export_shapefile(points, file_name, out_dir, "shp"))
  return(points)
}

test_that("zip_shapefile() replaces the loose folder with a readable archive", {
  out_dir <- withr::local_tempdir()
  points <- local_shapefile(out_dir, "Pontos 2024")
  parts <- list.files(file.path(out_dir, "pontos_2024"))
  expect_true("pontos_2024.cpg" %in% parts)

  # The name is sanitized as in export_shapefile().
  path <- suppressMessages(zip_shapefile(out_dir, "Pontos 2024"))

  expect_identical(path, file.path(out_dir, "pontos_2024.zip"))
  expect_identical(list.files(out_dir), "pontos_2024.zip")
  # The files sit at the root of the archive, without a folder.
  expect_setequal(utils::unzip(path, list = TRUE)$Name, parts)
  zipped <- sf::st_read(paste0("/vsizip/", path), quiet = TRUE)
  expect_identical(zipped$nome, points$nome)
  expect_equal(sf::st_coordinates(zipped), sf::st_coordinates(points))
  expect_identical(sf::st_crs(zipped)$epsg, 4326L)
})

test_that("zip_shapefile() keeps files that are not part of the Shapefile", {
  out_dir <- withr::local_tempdir()
  local_shapefile(out_dir)
  shp_dir <- file.path(out_dir, "pontos")
  others <- c("nomes_colunas.csv", "pontos.csv", "outra.dbf", ".hidden")
  file.create(file.path(shp_dir, others))
  dir.create(file.path(shp_dir, "pontos.idm"))

  expect_message(path <- zip_shapefile(out_dir, "pontos"), "other files")

  expect_setequal(
    list.files(shp_dir, all.files = TRUE, no.. = TRUE),
    c(others, "pontos.idm")
  )
  expect_false(any(
    c(others, "pontos.idm") %in% utils::unzip(path, list = TRUE)$Name
  ))
})

test_that("zip_shapefile() replaces an archive from an earlier run", {
  out_dir <- withr::local_tempdir()
  writeLines("old", file.path(out_dir, "pontos.zip"))
  local_shapefile(out_dir)

  path <- suppressMessages(zip_shapefile(out_dir, "pontos"))

  expect_equal(nrow(sf::st_read(paste0("/vsizip/", path), quiet = TRUE)), 2)
})

test_that("zip_shapefile() replaces a link without touching its target", {
  skip_on_os("windows")
  out_dir <- withr::local_tempdir()
  target <- withr::local_tempfile(lines = "a,b")
  file.symlink(target, file.path(out_dir, "pontos.zip"))
  local_shapefile(out_dir)

  suppressMessages(zip_shapefile(out_dir, "pontos"))

  expect_identical(readLines(target), "a,b")
  expect_identical(list.files(out_dir), "pontos.zip")
})

test_that("zip_shapefile() ignores a layer whose name differs in case", {
  out_dir <- withr::local_tempdir()
  local_shapefile(out_dir)
  shp_dir <- file.path(out_dir, "pontos")
  skip_if(file.exists(file.path(shp_dir, "PONTOS.shp")), "Case-insensitive")
  other <- c("Pontos.shp", "Pontos.shx", "Pontos.dbf")
  file.create(file.path(shp_dir, other))

  path <- suppressMessages(zip_shapefile(out_dir, "pontos"))

  expect_setequal(list.files(shp_dir), other)
  expect_false(any(other %in% utils::unzip(path, list = TRUE)$Name))
})

test_that("zip_shapefile() keeps the old files when the archive is bad", {
  out_dir <- withr::local_tempdir()
  old_zip <- file.path(out_dir, "pontos.zip")
  writeLines("old", old_zip)
  local_shapefile(out_dir)
  shp_dir <- file.path(out_dir, "pontos")
  parts <- list.files(shp_dir)

  real_zip <- zip::zip
  bad_zips <- list(
    incomplete = function(zipfile, files, ...) {
      real_zip(zipfile, files[-1], ...)
    },
    changed = function(zipfile, files, ...) {
      copies <- file.path(withr::local_tempdir(), basename(files))
      file.copy(files, copies)
      cat("x", file = copies[1], append = TRUE)
      real_zip(zipfile, copies, ...)
    },
    corrupted = function(zipfile, ...) writeLines("not a zip", zipfile)
  )
  for (bad_zip in bad_zips) {
    local_mocked_bindings(zip = bad_zip, .package = "zip")
    error <- expect_error(
      suppressMessages(zip_shapefile(out_dir, "pontos")),
      "Failed to zip"
    )
    expect_identical(as.character(conditionCall(error))[1], "zip_shapefile")
    expect_identical(list.files(out_dir), c("pontos", "pontos.zip"))
    expect_identical(readLines(old_zip), "old")
    expect_identical(list.files(shp_dir), parts)
  }
})

test_that("zip_shapefile() works with relative paths and special characters", {
  withr::local_dir(withr::local_tempdir())
  dir.create("saida [1]")
  local_shapefile("saida [1]")

  suppressMessages(zip_shapefile("saida [1]", "pontos"))

  expect_identical(list.files("saida [1]"), "pontos.zip")
})

test_that("zip_shapefile() aborts without a complete Shapefile", {
  out_dir <- withr::local_tempdir()
  expect_error(zip_shapefile(out_dir, "pontos"), "No Shapefile")

  local_shapefile(out_dir)
  file.remove(file.path(out_dir, "pontos", "pontos.dbf"))
  expect_error(zip_shapefile(out_dir, "pontos"), "dbf")
  expect_identical(list.files(out_dir), "pontos")

  expect_error(zip_shapefile(c("a", "b"), "pontos"), "out_dir")
  expect_error(zip_shapefile(out_dir, 1), "file_name")
  expect_error(zip_shapefile(out_dir, "---"), "letter or number")
})
