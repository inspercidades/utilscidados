test_that("glimpse_text_values handles a first value of exactly 50 characters", {
  # Regression test: a column whose first unique value has cumulative
  # nchar() of exactly 50 used to crash `build_data_dictionary()` end-to-end
  # (seen in production against pemob_2020.csv, column "1.1.1"). The old
  # boundary check (`min(tsl) > 50` to early-return, `tsl < 50` to select)
  # left a gap at exactly 50: neither branch handled it, `which()` returned
  # `integer(0)`, `max(integer(0))` produced `-Inf`, and `seq_len(-Inf)`
  # errored.
  x50 <- strrep("a", 50)

  expect_no_error(utilscidados:::glimpse_text_values(x50))
  expect_match(
    utilscidados:::glimpse_text_values(x50),
    "^Primeiros valores: a{50}, \\.\\.\\.$"
  )
})

test_that("glimpse_text_values handles values just below/above the 50-char boundary", {
  expect_no_error(utilscidados:::glimpse_text_values(strrep("a", 49)))
  expect_no_error(utilscidados:::glimpse_text_values(strrep("a", 51)))
})

test_that("glimpse_text_values handles an all-NA character vector", {
  expect_equal(
    utilscidados:::glimpse_text_values(c(NA_character_, NA_character_)),
    "Primeiros valores: -"
  )
})

test_that("build_data_dictionary() does not error on a 50-character text column", {
  dat <- data.frame(
    id = 1:2,
    label = c(strrep("a", 50), "b"),
    stringsAsFactors = FALSE
  )

  expect_no_error(doc <- build_data_dictionary(dat))
  expect_equal(nrow(doc), 2)
  expect_true("Nome da Coluna" %in% names(doc))
})

test_that("format_documentation appends trailing period to descriptions missing one", {
  dat <- data.frame(
    col_names = c("x", "y"),
    tipo_coluna = c("Num\u00e9rico", "Texto"),
    valores = c("Cont\u00ednua", "a, b"),
    description = c("no period", "has period."),
    missing_percent = c(0, 0),
    non_na_percent = c(100, 100),
    stringsAsFactors = FALSE
  )
  out <- utilscidados:::format_documentation(dat)
  expect_match(out[[4]][1], "\\.$")
  expect_match(out[[4]][2], "\\.$")
})

test_that("format_documentation keeps NA descriptions as NA", {
  dat <- data.frame(
    col_names = "x",
    tipo_coluna = "Num\u00e9rico",
    valores = "Cont\u00ednua",
    description = NA_character_,
    missing_percent = 0,
    non_na_percent = 100,
    stringsAsFactors = FALSE
  )
  out <- utilscidados:::format_documentation(dat)
  expect_true(is.na(out[[4]][1]))
})

test_that("get_unique_values handles all-NA logical column", {
  dat <- data.frame(
    id = 1:3,
    flag = c(NA, NA, NA)
  )
  dat$flag <- as.logical(dat$flag)
  out <- utilscidados:::get_unique_values(dat)
  expect_equal(out$flag, "Primeiros valores: -")
})

test_that("get_unique_values handles mixed logical column", {
  dat <- data.frame(
    id = 1:3,
    flag = c(TRUE, FALSE, TRUE)
  )
  out <- utilscidados:::get_unique_values(dat)
  expect_equal(out$flag, "Primeiros valores: TRUE, FALSE")
})

test_that("build_data_dictionary() adds shapefile names when asked", {
  dat <- data.frame(
    id = 1:2,
    n_unidades_his_por_bloco = c(1, 2),
    n_unidades_hmp_por_bloco = c(3, 4)
  )

  doc <- build_data_dictionary(dat, short_names = TRUE)

  expect_equal(names(doc)[1:2], c("Nome da Coluna", "Nome no Shapefile"))
  expect_equal(doc[["Nome no Shapefile"]], make_short_names(names(dat)))
})

test_that("build_data_dictionary() omits shapefile names by default", {
  doc <- build_data_dictionary(data.frame(id = 1:2))
  expect_false("Nome no Shapefile" %in% names(doc))
})

test_that("build_data_dictionary validates description schema and keys", {
  dat <- data.frame(a = 1:2, b = c("x", "y"))

  expect_error(
    build_data_dictionary(dat, tbl_description = 1),
    "tbl_description"
  )
  expect_error(
    build_data_dictionary(dat, tbl_description = data.frame(col_names = "a")),
    "tbl_description"
  )
  expect_error(
    build_data_dictionary(
      dat,
      tbl_description = data.frame(col_names = 1, description = "A")
    ),
    "col_names"
  )
  expect_error(
    build_data_dictionary(
      dat,
      tbl_description = data.frame(col_names = "a", description = 1)
    ),
    "description"
  )
  expect_error(
    build_data_dictionary(
      dat,
      tbl_description = data.frame(
        col_names = c("a", "a"),
        description = c("First", "Second")
      )
    ),
    "col_names"
  )

  doc <- build_data_dictionary(
    dat,
    tbl_description = data.frame(col_names = "a", description = "First")
  )
  expect_equal(nrow(doc), ncol(dat))
  expect_equal(doc[["Nome da Coluna"]], names(dat))
  expect_equal(doc[["Descrição"]][1], "First.")
  expect_true(is.na(doc[["Descrição"]][2]))
})

test_that("build_data_dictionary handles missing and date-time ranges", {
  dat <- data.frame(
    date = as.Date(c(NA, NA)),
    timestamp = as.POSIXct(
      c("2024-01-01 12:34:56", "2024-01-02 14:00:00"),
      tz = "UTC"
    )
  )

  expect_no_warning(doc <- build_data_dictionary(dat))
  expect_equal(doc[["Valores"]][1], "-")
  expect_match(doc[["Valores"]][2], "2024-01-01 12:34:56")
  expect_match(doc[["Valores"]][2], "2024-01-02 14:00:00")
})

test_that("build_data_dictionary handles zero-row columns", {
  dat <- data.frame(
    date = as.Date(character()),
    timestamp = as.POSIXct(character(), tz = "UTC"),
    amount = numeric()
  )

  expect_no_warning(doc <- build_data_dictionary(dat))
  expect_equal(nrow(doc), ncol(dat))
  expect_equal(doc[["Valores"]][1:2], c("-", "-"))
  expect_type(doc[["Percentual de Obs. Ausentes"]], "double")
  expect_true(all(is.na(doc[["Percentual de Obs. Ausentes"]])))
  expect_true(all(is.na(doc[["Percentual de Preenchimento"]])))
  expect_false(any(is.nan(doc[["Percentual de Obs. Ausentes"]])))
})

# sf inputs ----

make_sf_fixture <- function() {
  sf::st_sf(
    id = 1:2,
    nome = c("a", "b"),
    geometry = sf::st_sfc(
      sf::st_point(c(-46.6, -23.5)),
      sf::st_point(c(-46.7, -23.6)),
      crs = 4326
    )
  )
}

test_that("build_data_dictionary() documents the geometry column of sf input", {
  doc <- build_data_dictionary(make_sf_fixture())

  expect_equal(nrow(doc), 3)
  expect_equal(doc[["Nome da Coluna"]], c("id", "nome", "geometry"))
  expect_equal(doc[["Tipo da Coluna"]][3], "Geometria")
  expect_equal(doc[["Valores"]][3], "POINT \u00b7 EPSG:4326")
  expect_equal(doc[["Percentual de Obs. Ausentes"]][3], 0)
  expect_equal(doc[["Percentual de Preenchimento"]][3], 100)
})

test_that("build_data_dictionary() reports a custom geometry column name", {
  dat <- make_sf_fixture()
  sf::st_geometry(dat) <- "geom"

  doc <- build_data_dictionary(dat)

  expect_equal(doc[["Nome da Coluna"]], c("id", "nome", "geom"))
  expect_equal(doc[["Tipo da Coluna"]][3], "Geometria")
})

test_that("build_data_dictionary() places the geometry row where the column sits", {
  dat <- make_sf_fixture()[, c("geometry", "id", "nome")]

  doc <- build_data_dictionary(dat)

  expect_equal(doc[["Nome da Coluna"]], c("geometry", "id", "nome"))
})

test_that("build_data_dictionary() lists the types of mixed geometries", {
  dat <- sf::st_sf(
    id = 1:2,
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_linestring(rbind(c(0, 0), c(1, 1))),
      crs = 4326
    )
  )

  doc <- build_data_dictionary(dat)

  expect_match(doc[["Valores"]][2], "POINT")
  expect_match(doc[["Valores"]][2], "LINESTRING")
})

test_that("build_data_dictionary() reports a missing CRS", {
  dat <- make_sf_fixture()
  sf::st_crs(dat) <- NA

  doc <- build_data_dictionary(dat)

  expect_match(doc[["Valores"]][3], "sem CRS")
})

test_that("build_data_dictionary() counts empty geometries as missing", {
  dat <- sf::st_sf(
    id = 1:4,
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(),
      sf::st_point(c(1, 1)),
      sf::st_point(c(2, 2)),
      crs = 4326
    )
  )

  doc <- build_data_dictionary(dat)

  expect_equal(doc[["Percentual de Obs. Ausentes"]][2], 25)
  expect_equal(doc[["Percentual de Preenchimento"]][2], 75)
})

test_that("build_data_dictionary() uses tbl_description for the geometry", {
  descs <- data.frame(col_names = "geometry", description = "Localização")

  doc <- build_data_dictionary(make_sf_fixture(), tbl_description = descs)

  expect_equal(doc[["Descrição"]][3], "Localização.")
  expect_true(is.na(doc[["Descrição"]][1]))
})

test_that("build_data_dictionary() gives no shapefile name to the geometry", {
  dat <- sf::st_sf(
    n_unidades_his_por_bloco = c(1, 2),
    n_unidades_hmp_por_bloco = c(3, 4),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      crs = 4326
    )
  )

  doc <- build_data_dictionary(dat, short_names = TRUE)

  expect_equal(
    doc[["Nome no Shapefile"]],
    c(
      make_short_names(c(
        "n_unidades_his_por_bloco",
        "n_unidades_hmp_por_bloco"
      )),
      "-"
    )
  )
})

test_that("build_data_dictionary() output for data frames is unchanged", {
  dat <- data.frame(
    id = 1:3,
    nome = c("a", NA, "c"),
    data = as.Date(c("2024-01-01", "2024-02-01", NA))
  )

  expected <- tibble::tibble(
    `Nome da Coluna` = c("id", "nome", "data"),
    `Nome no Shapefile` = c("id", "nome", "data"),
    `Tipo da Coluna` = c("Num\u00e9rico", "Texto", "Data"),
    Valores = c(
      "Cont\u00ednua",
      "Primeiros valores: a, c",
      "2024-01-01 / 2024-02-01"
    ),
    description = NA_character_,
    `Percentual de Obs. Ausentes` = c(0, 33.33, 33.33),
    `Percentual de Preenchimento` = c(100, 66.67, 66.67)
  )
  names(expected)[5] <- "Descri\u00e7\u00e3o"

  expect_equal(build_data_dictionary(dat, short_names = TRUE), expected)
})

test_that("build_data_dictionary() names a CRS without an EPSG code", {
  dat <- sf::st_transform(make_sf_fixture(), "ESRI:54009")

  doc <- build_data_dictionary(dat)
  expect_equal(doc[["Valores"]][3], "POINT \u00b7 World_Mollweide")
})

test_that("build_data_dictionary() labels a custom CRS", {
  dat <- sf::st_transform(
    make_sf_fixture(),
    "+proj=laea +lat_0=-15 +lon_0=-50 +datum=WGS84 +units=m"
  )

  doc <- build_data_dictionary(dat)
  expect_equal(doc[["Valores"]][3], "POINT \u00b7 CRS personalizado")
})

test_that("build_data_dictionary() describes a zero-row sf without a type", {
  dat <- sf::st_sf(id = integer(0), geometry = sf::st_sfc(crs = 4326))

  doc <- build_data_dictionary(dat)
  expect_equal(doc[["Valores"]][2], "GEOMETRY \u00b7 EPSG:4326")
})

test_that("build_data_dictionary() keeps extra description columns in place", {
  dat <- data.frame(a = 1:2, b = c("x", "y"))
  descs <- data.frame(
    col_names = c("a", "b"),
    description = c("A", "B"),
    source = c("s1", "s2")
  )

  doc <- build_data_dictionary(dat, descs)
  expect_equal(
    names(doc),
    c(
      "Nome da Coluna",
      "Tipo da Coluna",
      "Valores",
      "Descrição",
      "source",
      "Percentual de Obs. Ausentes",
      "Percentual de Preenchimento"
    )
  )

  names(descs)[3] <- "valores"
  expect_no_error(build_data_dictionary(dat, descs))
})

test_that("build_data_dictionary() labels a custom CRS with a blank name", {
  dat <- make_sf_fixture()
  crs <- sf::st_crs('LOCAL_CS["",LOCAL_DATUM["unknown",0],UNIT["metre",1]]')
  dat <- suppressWarnings(sf::st_set_crs(dat, crs))

  doc <- build_data_dictionary(dat)
  expect_equal(doc[["Valores"]][3], "POINT · CRS personalizado")
})

test_that("build_data_dictionary() documents a geometry-only sf", {
  dat <- make_sf_fixture()[, attr(make_sf_fixture(), "sf_column")]

  doc <- build_data_dictionary(dat, short_names = TRUE)
  expect_equal(doc[["Nome da Coluna"]], "geometry")
  expect_equal(doc[["Nome no Shapefile"]], "-")
  expect_equal(doc[["Valores"]], "POINT · EPSG:4326")
  expect_equal(doc[["Percentual de Preenchimento"]], 100)
})

# several tables ----

local_tables <- function() {
  stations <- sf::st_sf(
    id = 1:2,
    nome = c("Sé", "Luz"),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      crs = 4326
    )
  )
  return(list(estacoes = stations, viagens = data.frame(id = c(1, NA))))
}

test_that("build_data_dictionary() stacks a named list of tables", {
  tables <- local_tables()
  descs <- data.frame(
    table_name = c("estacoes", "estacoes", "viagens", "outra"),
    col_names = c("id", "nome", "id", "id"),
    description = c("Código da estação", "Nome", "Código da viagem", "Outro")
  )

  doc <- build_data_dictionary(tables, tbl_description = descs)

  expect_identical(names(doc)[1:2], c("tabela", "Nome da Coluna"))
  expect_identical(
    doc$tabela,
    c("estacoes", "estacoes", "estacoes", "viagens")
  )
  expect_identical(
    doc[["Nome da Coluna"]],
    c("id", "nome", "geometry", "id")
  )
  expect_identical(
    doc[["Descrição"]],
    c("Código da estação.", "Nome.", NA, "Código da viagem.")
  )
  expect_equal(doc[["Percentual de Obs. Ausentes"]], c(0, 0, 0, 50))

  # Each block matches the dictionary of that table alone.
  alone <- build_data_dictionary(tables$estacoes, descs[1:2, -1])
  expect_equal(doc[doc$tabela == "estacoes", -1], alone)

  from_dt <- build_data_dictionary(tables, data.table::as.data.table(descs))
  expect_equal(from_dt, doc)
})

test_that("descriptions without table_name apply to every table", {
  descs <- data.frame(col_names = "id", description = "Código")
  doc <- build_data_dictionary(local_tables(), descs)

  is_id <- doc[["Nome da Coluna"]] == "id"
  expect_identical(doc[["Descrição"]][is_id], c("Código.", "Código."))
})

test_that("extra description columns do not change a stacked dictionary", {
  tables <- local_tables()
  descs <- data.frame(
    table_name = "viagens",
    col_names = "id",
    description = "Código da viagem"
  )
  extra <- cbind(descs, tabela = "outra", valores = "x", nota = "y")

  expect_equal(
    build_data_dictionary(tables, extra),
    build_data_dictionary(tables, descs)
  )
  # The same holds for descriptions shared by every table.
  expect_equal(
    build_data_dictionary(tables, extra[-1]),
    build_data_dictionary(tables, descs[-1])
  )
})

test_that("short_names applies to each table in a list", {
  tables <- list(
    a = data.frame(valor_venal_2020 = 1, valor_venal_2021 = 2),
    b = data.frame(valor_venal_2021 = 1)
  )
  doc <- build_data_dictionary(tables, short_names = TRUE)

  expect_identical(
    doc[["Nome no Shapefile"]],
    c(make_short_names(names(tables$a)), make_short_names(names(tables$b)))
  )
})

test_that("a dictionary of several tables exports to csv and xlsx", {
  out_dir <- withr::local_tempdir()
  doc <- build_data_dictionary(local_tables())
  paths <- suppressMessages(
    export_table(doc, "dicionario", out_dir, c("csv", "xlsx"))
  )

  csv <- utils::read.csv(paths[1], encoding = "UTF-8", check.names = FALSE)
  xlsx <- openxlsx2::read_xlsx(paths[2])
  expect_identical(csv$tabela, doc$tabela)
  expect_identical(xlsx$tabela, doc$tabela)
  expect_identical(names(csv), names(doc))
  expect_identical(names(xlsx), names(doc))
})

test_that("build_data_dictionary() rejects lists it cannot label", {
  tables <- local_tables()

  expect_error(build_data_dictionary("x"), "named list")
  expect_error(build_data_dictionary(list()), "named list")
  expect_error(build_data_dictionary(unname(tables)), "named list")
  expect_error(
    build_data_dictionary(stats::setNames(tables, c("a", "a"))),
    "unique"
  )
  expect_error(build_data_dictionary(list(a = iris, b = 1:3)), "\"b\"")
  expect_error(
    build_data_dictionary(tables, tbl_description = "x"),
    "tbl_description"
  )
})
