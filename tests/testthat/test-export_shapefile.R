local_long_names_sf <- function() {
  dat <- data.frame(
    id = 1:3,
    n_unidades_his_por_bloco = c(10, 20, 30),
    n_unidades_hmp_por_bloco = c(1, 2, 3)
  )
  dat$geometry <- sf::st_sfc(
    sf::st_point(c(0, 0)),
    sf::st_point(c(1, 1)),
    sf::st_point(c(2, 2)),
    crs = 4326
  )
  return(sf::st_as_sf(dat))
}

# make_short_names() ----

test_that("make_short_names() keeps names that already fit", {
  expect_equal(
    make_short_names(c("id", "ano", "abcdefghij")),
    c("id", "ano", "abcdefghij")
  )
})

test_that("make_short_names() returns unique names within the limit", {
  x <- c("n_unidades_his_por_bloco", "n_unidades_hmp_por_bloco", "id")
  short <- make_short_names(x)

  expect_length(short, length(x))
  expect_true(all(nchar(short, type = "bytes") <= 10))
  expect_false(anyDuplicated(tolower(short)) > 0)
  expect_equal(short[3], "id")
})

test_that("make_short_names() resolves truncation collisions with a suffix", {
  x <- c("valor_venal_2020", "valor_venal_2021", "valor_venal_2022")
  short <- make_short_names(x)

  expect_false(anyDuplicated(tolower(short)) > 0)
  expect_true(all(nchar(short, type = "bytes") <= 10))
})

test_that("make_short_names() uses all available suffixes within the limit", {
  short <- make_short_names(rep("a", 10), max_length = 2)

  expect_length(unique(tolower(short)), 10)
  expect_lte(max(nchar(short, type = "bytes")), 2)
})

test_that("make_short_names() errors when the namespace is exhausted", {
  expect_snapshot(
    make_short_names(rep("a", 11), max_length = 2),
    error = TRUE
  )
})

test_that("make_short_names() never renames a name that already fits", {
  x <- c("area_terreno_total", "ar_trrn_tt")
  short <- make_short_names(x)

  expect_equal(short[2], "ar_trrn_tt")
  expect_false(tolower(short[1]) == tolower(short[2]))
})

test_that("make_short_names() counts bytes, not characters", {
  short <- make_short_names(c("área_construída", "situação"))

  expect_true(all(nchar(short, type = "bytes") <= 10))
})

test_that("make_short_names() is deterministic", {
  x <- c("n_unidades_his_por_bloco", "n_unidades_hmp_por_bloco")
  expect_identical(make_short_names(x), make_short_names(x))
})

test_that("make_short_names() validates its arguments", {
  expect_error(make_short_names(1:3), class = "rlang_error")
  expect_error(make_short_names("abc", max_length = 0), class = "rlang_error")
  expect_error(make_short_names("abc", max_length = 2.5), class = "rlang_error")
  expect_error(make_short_names("abc", max_length = Inf), class = "rlang_error")
  expect_error(make_short_names(c("a", NA)), class = "rlang_error")
})

# export_shapefile() shapefile output ----

test_that("shapefile export keeps every row when long names collide", {
  out_dir <- withr::local_tempdir()
  dat <- local_long_names_sf()

  suppressMessages(
    export_shapefile(dat, "pontos", out_dir = out_dir, extension = "shp")
  )

  shp <- sf::st_read(file.path(out_dir, "pontos", "pontos.shp"), quiet = TRUE)
  shp_names <- setdiff(names(shp), attr(shp, "sf_column"))

  expect_equal(nrow(shp), nrow(dat))
  expect_equal(shp_names, make_short_names(names(sf::st_drop_geometry(dat))))
  expect_equal(shp[[shp_names[2]]], dat$n_unidades_his_por_bloco)
  expect_equal(shp[[shp_names[3]]], dat$n_unidades_hmp_por_bloco)
})

test_that("shapefile export does not rename columns in other formats", {
  out_dir <- withr::local_tempdir()
  dat <- local_long_names_sf()

  suppressMessages(
    export_shapefile(
      dat,
      "pontos",
      out_dir = out_dir,
      extension = c("shp", "gpkg")
    )
  )

  gpkg <- sf::st_read(file.path(out_dir, "pontos.gpkg"), quiet = TRUE)
  expect_true(all(
    c("n_unidades_his_por_bloco", "n_unidades_hmp_por_bloco") %in% names(gpkg)
  ))
})

test_that("spatial formats report and retain their actual CRS", {
  out_dir <- withr::local_tempdir()
  dat <- sf::st_transform(local_long_names_sf(), 3857)
  messages <- capture.output(
    suppressWarnings(export_shapefile(
      dat,
      "pontos",
      out_dir = out_dir,
      extension = c("geojson", "gpkg", "shp", "geoparquet")
    )),
    type = "message"
  )

  expect_equal(
    sf::st_crs(sf::st_read(
      file.path(out_dir, "pontos.geojson"),
      quiet = TRUE
    ))$epsg,
    4326
  )
  expect_equal(
    sf::st_crs(sf::st_read(
      file.path(out_dir, "pontos.gpkg"),
      quiet = TRUE
    ))$epsg,
    3857
  )
  expect_equal(
    sf::st_crs(sf::st_read(
      file.path(out_dir, "pontos", "pontos.shp"),
      quiet = TRUE
    ))$epsg,
    3857
  )
  expect_equal(
    sf::st_crs(sfarrow::st_read_parquet(file.path(
      out_dir,
      "pontos.parquet"
    )))$epsg,
    3857
  )
  expect_true(any(grepl("GeoJSON.*EPSG:4326", messages)))
  expect_true(any(grepl("GeoPackage.*EPSG:3857", messages)))
})

test_that("a CRS without an EPSG code is reported by its definition", {
  out_dir <- withr::local_tempdir()
  dat <- sf::st_transform(
    local_long_names_sf(),
    "+proj=laea +lat_0=-15 +lon_0=-50"
  )
  messages <- capture.output(
    suppressWarnings(export_shapefile(
      dat,
      "pontos",
      out_dir = out_dir,
      extension = "gpkg"
    )),
    type = "message"
  )

  expect_true(any(grepl("GeoPackage.*\\+proj=laea", messages)))
  expect_false(any(grepl("unknown CRS", messages)))
})

test_that("shapefile export keeps text outside Latin-1", {
  out_dir <- withr::local_tempdir()
  dat <- local_long_names_sf()
  dat$nome <- c("Ecolơgica", "São João", "5 €")

  expect_no_warning(suppressMessages(
    export_shapefile(dat, "pontos", out_dir, extension = "shp")
  ))

  shp <- sf::st_read(file.path(out_dir, "pontos", "pontos.shp"), quiet = TRUE)
  expect_identical(shp$nome, dat$nome)
  # The .cpg file tells other programs which encoding to use.
  cpg <- file.path(out_dir, "pontos", "pontos.cpg")
  expect_identical(readLines(cpg, warn = FALSE), "UTF-8")
})

test_that("shapefile export warns when it cuts long text", {
  dat <- local_long_names_sf()
  dat$nome <- strrep("ã", 128) # 256 bytes; a field holds 254

  expect_warning(
    suppressMessages(
      export_shapefile(dat, "pontos", withr::local_tempdir(), "shp")
    ),
    "truncated"
  )
})

test_that('the "dataverse" preset keeps its four spatial formats', {
  out_dir <- withr::local_tempdir()

  suppressWarnings(suppressMessages(
    export_shapefile(local_long_names_sf(), "pontos", out_dir, "dataverse")
  ))

  expect_setequal(
    list.files(out_dir),
    c("pontos", "pontos.geojson", "pontos.gpkg", "pontos.parquet")
  )
})

test_that("a failed shapefile write removes only shapefile components", {
  out_dir <- withr::local_tempdir()
  shp_dir <- file.path(out_dir, "pontos")
  dir.create(shp_dir)
  unrelated <- file.path(shp_dir, c("pontos.csv", "pontos.md"))
  file.create(unrelated)
  local_mocked_bindings(
    st_write = function(obj, dsn, ...) {
      stem <- tools::file_path_sans_ext(dsn)
      file.create(paste0(stem, c(".shp", ".shx", ".dbf")))
      stop("Write error")
    },
    .package = "sf"
  )

  expect_error(
    suppressMessages(
      export_shapefile(
        local_long_names_sf(),
        "pontos",
        out_dir = out_dir,
        extension = "shp"
      )
    ),
    "Shapefile"
  )
  expect_setequal(list.files(shp_dir), basename(unrelated))
})

test_that("export_shapefile() aborts when a requested format fails to write", {
  out_dir <- withr::local_tempdir()
  # GeoJSON needs a reprojection, which fails without a CRS.
  no_crs <- sf::st_set_crs(local_long_names_sf(), NA)

  error <- expect_error(
    suppressMessages(
      export_shapefile(no_crs, "pontos", out_dir, extension = "geojson")
    ),
    "Failed to export GeoJSON"
  )
  expect_identical(as.character(conditionCall(error))[1], "export_shapefile")
  expect_match(conditionMessage(error$parent), "crs")
  expect_length(list.files(out_dir), 0)
})

test_that("a failed write leaves no partial or stale file behind", {
  out_dir <- withr::local_tempdir()
  dat <- local_long_names_sf()
  path <- suppressMessages(export_shapefile(dat, "pontos", out_dir, "gpkg"))
  expect_true(file.exists(path))

  # GeoPackage uses `fid` as the primary key, so repeated values fail.
  dat$fid <- 7L
  expect_error(
    suppressWarnings(suppressMessages(
      export_shapefile(dat, "pontos", out_dir, "gpkg", overwrite = TRUE)
    )),
    "Failed to export GeoPackage"
  )
  expect_false(file.exists(path))
})

test_that("check_shapefile() flags a shapefile with missing rows", {
  out_dir <- withr::local_tempdir()
  dat <- local_long_names_sf()
  names(dat)[2:3] <- c("n_his", "n_hmp")
  path <- file.path(out_dir, "vazio.shp")
  sf::st_write(dat[0, ], path, quiet = TRUE)

  expect_error(
    utilscidados:::check_shapefile(path, n_rows = 3, n_fields = 3),
    "0 features"
  )
})

test_that("check_shapefile() passes a complete shapefile", {
  out_dir <- withr::local_tempdir()
  dat <- local_long_names_sf()
  names(dat)[2:3] <- c("n_his", "n_hmp")
  path <- file.path(out_dir, "pontos.shp")
  sf::st_write(dat, path, quiet = TRUE)

  expect_no_error(utilscidados:::check_shapefile(
    path,
    n_rows = 3,
    n_fields = 3
  ))
})
