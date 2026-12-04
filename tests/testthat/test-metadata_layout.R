read_cells <- function(path, sheet) {
  openxlsx2::wb_to_df(
    path,
    sheet = sheet,
    col_names = FALSE,
    skip_empty_rows = FALSE,
    start_col = 1
  )
}

new_metadata_workbook <- function(sheets = "Metadados") {
  path <- withr::local_tempfile(
    fileext = ".xlsx",
    .local_envir = parent.frame()
  )
  create_metadata_workbook(path, sheets)
  path
}

row_of <- function(cells, label) {
  which(cells[[2]] == label)
}

# Labels from the 0.1.0 template, which existing sheets still carry.
legacy_labels <- c(
  title = "Título",
  subtitle = "Subtítulo",
  alternative_title = "Título Alternativo",
  alternative_url = "URL alternativo",
  doi = "DOI",
  author = "Autor",
  contact = "Contato Autor/Responsável",
  publisher = "Publicador",
  description = "Descrição",
  subject = "Assunto",
  language = "Idioma",
  producer = "Produtor - se se aplica",
  contributor = "Contribuição - se se aplica",
  distributor = "Distribuidor - se se aplica",
  date_start = "Data inicio",
  date_end = "Data fim",
  type = "Tipo de dado/informação",
  related_material = "Materiais relacionados",
  source = "Fonte",
  geographic_coverage = "Cobertura geográfica",
  typology = "Tipologia - se se aplica",
  temporal_coverage = "Cobertura temporal"
)

# Layout ----

test_that("create_metadata_workbook writes one blank sheet per name", {
  path <- new_metadata_workbook(c("1-onibus", "2-metro"))

  expect_identical(sheet_names(path), c("1-onibus", "2-metro"))
  cells <- read_cells(path, "2-metro")
  expect_identical(
    unlist(cells[2, ], use.names = FALSE),
    c("Termo", "Campo", "Valor", "Preenchimento")
  )
  expect_true(all(is.na(cells[-(1:2), 3])))
})

test_that("new sheets carry every legacy label and the new fields", {
  cells <- read_cells(new_metadata_workbook(), "Metadados")

  expect_true(all(legacy_labels %in% cells[[2]]))
  new_labels <- c(
    "Classificação",
    "Conjuntos de dados relacionados",
    "Citação da publicação",
    "URL da publicação",
    "Tipo de identificador",
    "Identificador da publicação"
  )
  expect_true(all(new_labels %in% cells[[2]]))
  expect_length(row_of(cells, "Assunto"), 9)
  expect_length(row_of(cells, "Contato Autor/Responsável"), 2)
  expect_length(row_of(cells, "Cobertura geográfica"), 3)
  expect_length(row_of(cells, "Classificação"), 2)
})

test_that("section rows hold text in column A only", {
  cells <- read_cells(new_metadata_workbook(), "Metadados")
  section <- which(cells[[1]] == "Publicações relacionadas")

  expect_length(section, 1)
  expect_true(all(is.na(unlist(cells[section, 2:4]))))
  expect_identical(
    cells[[2]][section + 1],
    "Conjuntos de dados relacionados"
  )
})

test_that("Preenchimento describes each field on its first row only", {
  cells <- read_cells(new_metadata_workbook(), "Metadados")
  subject <- row_of(cells, "Assunto")

  expect_identical(
    cells[[4]][subject[1]],
    "Obrigatório · até 9, um por linha"
  )
  expect_true(all(is.na(cells[[4]][subject[-1]])))
  expect_identical(cells[[4]][row_of(cells, "Subtítulo")], "Opcional")
  expect_identical(cells[[4]][row_of(cells, "Título")], "Obrigatório")
})

test_that("new sheets use the agreed formatting", {
  path <- new_metadata_workbook()
  cells <- read_cells(path, "Metadados")
  wb <- openxlsx2::wb_load(path)
  ws <- wb$worksheets[[1]]
  style <- function(row, col) {
    cell_style_xml(wb, 1, openxlsx2::wb_dims(rows = row, cols = col))
  }
  subject <- row_of(cells, "Assunto")
  subtitle <- row_of(cells, "Subtítulo")

  expect_match(style(subject[1], 2)$font, "<b ", fixed = TRUE)
  expect_no_match(style(subtitle, 2)$font, "<b ", fixed = TRUE)
  expect_match(style(subject[2], 2)$font, "FF767676", fixed = TRUE)
  expect_match(style(subtitle, 3)$xf, 'numFmtId="49"', fixed = TRUE)
  expect_match(style(subtitle, 3)$border, 'bottom style="thin"', fixed = TRUE)

  expect_match(ws$freezePane, 'topLeftCell="C3"', fixed = TRUE)
  expect_match(ws$freezePane, 'state="frozen"', fixed = TRUE)
  expect_match(ws$pageSetup, 'orientation="landscape"', fixed = TRUE)
  expect_match(ws$pageSetup, 'paperSize="9"', fixed = TRUE)
  expect_length(ws$mergeCells, 0)
  expect_length(ws$conditionalFormatting, 0)
  border_styles <- unlist(
    regmatches(
      wb$styles_mgr$styles$borders,
      gregexpr('style="[a-zA-Z]+"', wb$styles_mgr$styles$borders)
    )
  )
  expect_true(all(border_styles == 'style="thin"'))
})

test_that("create_metadata_workbook keeps an existing file by default", {
  path <- new_metadata_workbook("A")

  expect_error(create_metadata_workbook(path, "B"), "overwrite")
  expect_identical(sheet_names(path), "A")

  create_metadata_workbook(path, "B", overwrite = TRUE)
  expect_identical(sheet_names(path), "B")
})

test_that("create_metadata_workbook rejects missing or duplicate names", {
  path <- withr::local_tempfile(fileext = ".xlsx")

  expect_error(create_metadata_workbook(path, character(0)), "sheets")
  expect_error(create_metadata_workbook(path, c("a", "a")), "sheets")
  expect_false(file.exists(path))
})

# Round trip ----

test_that("a new sheet round-trips through update, read, and validate", {
  path <- new_metadata_workbook()
  values <- list(
    title = "Bilhetagem",
    author = "Fulano",
    producer = "Insper",
    contact = c("Fulano", "Ciclano"),
    description = "Viagens por cartão.",
    subject = c("Mobilidade", "Ônibus", "Transporte"),
    topic_classification = "Transporte",
    publication_citation = "Fulano (2025). Um artigo.",
    publication_url = "https://example.org/artigo",
    publication_id_type = "doi",
    publication_id = "10.1234/abcd",
    date_start = "2024",
    date_end = "2025"
  )

  update_metadata(path, "Metadados", values)

  expect_identical(read_metadata(path, "Metadados", names(values)), values)
  expect_true(validate_metadata(path, "Metadados"))
  expect_false("Campo" %in% names(read_metadata(path, "Metadados")))
})

test_that("update_metadata keeps the formatting of a new sheet", {
  path <- new_metadata_workbook()
  before <- openxlsx2::wb_load(path)

  update_metadata(path, "Metadados", list(subject = c("A", "B")))

  after <- openxlsx2::wb_load(path)
  cells <- read_cells(path, "Metadados")
  dims <- openxlsx2::wb_dims(rows = row_of(cells, "Assunto"), cols = 2:3)
  expect_identical(
    openxlsx2::wb_get_cell_style(after, 1, dims),
    openxlsx2::wb_get_cell_style(before, 1, dims)
  )
  expect_identical(
    after$worksheets[[1]]$freezePane,
    before$worksheets[[1]]$freezePane
  )
})

test_that("update_metadata rejects values beyond a field's rows", {
  path <- new_metadata_workbook()
  original <- unname(tools::md5sum(path))

  expect_error(
    update_metadata(path, "Metadados", list(subject = letters[1:10])),
    "subject"
  )
  expect_identical(unname(tools::md5sum(path)), original)
})

# Errors ----

test_that("update_metadata errors on an unknown field key", {
  path <- new_metadata_workbook()
  original <- unname(tools::md5sum(path))

  expect_error(
    update_metadata(path, "Metadados", list(title = "x", bogus_key = "v")),
    "bogus_key"
  )
  expect_identical(unname(tools::md5sum(path)), original)
})

test_that("update_metadata errors when an old sheet lacks a known field", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  write_metadata_xlsx(
    path,
    "Antiga",
    data.frame(V1 = "", V2 = "Título", V3 = "old")
  )
  original <- unname(tools::md5sum(path))

  expect_snapshot(
    update_metadata(
      path,
      "Antiga",
      list(title = "new", publication_url = "https://example.org")
    ),
    error = TRUE
  )
  expect_identical(unname(tools::md5sum(path)), original)
})

# create_metadata_sheet ----

test_that("create_metadata_sheet adds a formatted sheet to an old workbook", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  write_metadata_xlsx(
    path,
    "Antiga",
    data.frame(V1 = "", V2 = "Título", V3 = "old")
  )

  create_metadata_sheet(
    path,
    "Nova",
    initial_values = list(title = "GPS", publication_id = "10.1/x")
  )

  expect_identical(sheet_names(path), c("Antiga", "Nova"))
  expect_identical(read_metadata(path, "Antiga", "title")$title, "old")
  expect_identical(
    read_metadata(path, "Nova", c("title", "publication_id")),
    list(title = "GPS", publication_id = "10.1/x")
  )
  expect_identical(
    read_cells(path, "Nova")[2, 4],
    "Preenchimento"
  )
})

test_that("create_metadata_sheet does not save a failed initial update", {
  path <- new_metadata_workbook("Antiga")
  original <- unname(tools::md5sum(path))

  expect_error(
    create_metadata_sheet(path, "Nova", initial_values = list(bogus = "x")),
    "bogus"
  )
  expect_identical(unname(tools::md5sum(path)), original)
})

# validate_metadata ----

test_that("validate_metadata flags each empty required field", {
  path <- new_metadata_workbook()
  update_metadata(
    path,
    "Metadados",
    list(
      title = "T",
      author = "A",
      producer = "P",
      contact = "C",
      subject = c("x", "y", "z")
    )
  )

  expect_warning(
    expect_false(validate_metadata(path, "Metadados")),
    "Descrição"
  )
})

# Argument checks ----

test_that("create_metadata_sheet rejects a positional template sheet", {
  path <- new_metadata_workbook("Antiga")
  original <- unname(tools::md5sum(path))

  expect_error(
    create_metadata_sheet(path, "Nova", "Antiga"),
    "template_sheet"
  )
  expect_identical(unname(tools::md5sum(path)), original)
})

test_that("update_metadata rejects updates without unique names", {
  path <- new_metadata_workbook()
  original <- unname(tools::md5sum(path))

  bad <- list(
    list("x"),
    list(title = "x", "y"),
    stats::setNames(list("x"), ""),
    list(title = "x", title = "y")
  )
  for (updates in bad) {
    expect_error(update_metadata(path, "Metadados", updates), "updates")
  }
  expect_identical(unname(tools::md5sum(path)), original)
})

test_that("create_metadata_workbook rejects names Excel cannot use", {
  path <- withr::local_tempfile(fileext = ".xlsx")

  expect_error(
    create_metadata_workbook(path, c("ok", "Bad?")),
    "Bad?",
    fixed = TRUE
  )
  expect_error(
    create_metadata_workbook(path, strrep("a", 32)),
    strrep("a", 32)
  )
  expect_error(create_metadata_workbook(path, ""), "sheets")
  expect_error(create_metadata_workbook(path, c("Old", "old")), "old")
  expect_false(file.exists(path))
})

test_that("create_metadata_sheet rejects names Excel cannot use", {
  path <- new_metadata_workbook("Old")
  original <- unname(tools::md5sum(path))

  expect_error(create_metadata_sheet(path, "Bad?"), "Bad?", fixed = TRUE)
  expect_error(create_metadata_sheet(path, strrep("a", 32)), strrep("a", 32))
  expect_error(create_metadata_sheet(path, "old"), "old")
  expect_identical(unname(tools::md5sum(path)), original)
})
