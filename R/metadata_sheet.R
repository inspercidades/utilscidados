# metadata_sheet ----

# Fields of a metadata sheet, in sheet order. `key` names the field in
# R code, `term` is the Dataverse or Dublin Core term, `label` is the
# Portuguese text in column B, and `n_rows` is how many values it holds.
# nolint start: commas_linter. AIR aligns tribble columns.
metadata_fields <- tibble::tribble(
  ~key                   , ~term                         , ~label                                      , ~section                             , ~n_rows , ~required ,
  "title"                , "dcterms:title"               , "T\u00edtulo"                               , "Identifica\u00e7\u00e3o"            ,       1 , TRUE      ,
  "subtitle"             , "Subtitle"                    , "Subt\u00edtulo"                            , "Identifica\u00e7\u00e3o"            ,       1 , FALSE     ,
  "alternative_title"    , "Alternative Title"           , "T\u00edtulo Alternativo"                   , "Identifica\u00e7\u00e3o"            ,       1 , FALSE     ,
  "alternative_url"      , "Alternative URL"             , "URL alternativo"                           , "Identifica\u00e7\u00e3o"            ,       1 , FALSE     ,
  "doi"                  , "dcterms:DOI identifier"      , "DOI"                                       , "Identifica\u00e7\u00e3o"            ,       1 , FALSE     ,
  "author"               , "dcterms:creator"             , "Autor"                                     , "Autoria"                            ,       1 , TRUE      ,
  "contact"              , "Contact"                     , "Contato Autor/Respons\u00e1vel"            , "Autoria"                            ,       2 , TRUE      ,
  "publisher"            , "dcterms:publisher"           , "Publicador"                                , "Autoria"                            ,       1 , FALSE     ,
  "producer"             , "Producer"                    , "Produtor - se se aplica"                   , "Autoria"                            ,       1 , TRUE      ,
  "contributor"          , "dcterms:contributor"         , "Contribui\u00e7\u00e3o - se se aplica"     , "Autoria"                            ,       1 , FALSE     ,
  "distributor"          , "Distributor"                 , "Distribuidor - se se aplica"               , "Autoria"                            ,       2 , FALSE     ,
  "description"          , "dcterms:description"         , "Descri\u00e7\u00e3o"                       , "Conte\u00fado"                      ,       1 , TRUE      ,
  "subject"              , "dcterms:subject"             , "Assunto"                                   , "Conte\u00fado"                      ,       9 , TRUE      ,
  "topic_classification" , "Topic Classification"        , "Classifica\u00e7\u00e3o"                   , "Conte\u00fado"                      ,       2 , FALSE     ,
  "language"             , "dcterms:language"            , "Idioma"                                    , "Conte\u00fado"                      ,       1 , FALSE     ,
  "type"                 , "dcterms:type/Kind of data"   , "Tipo de dado/informa\u00e7\u00e3o"         , "Conte\u00fado"                      ,       1 , FALSE     ,
  "typology"             , "Type"                        , "Tipologia - se se aplica"                  , "Conte\u00fado"                      ,       1 , FALSE     ,
  "source"               , "dcterms:source"              , "Fonte"                                     , "Conte\u00fado"                      ,       1 , FALSE     ,
  "related_material"     , "Related Material"            , "Materiais relacionados"                    , "Conte\u00fado"                      ,       1 , FALSE     ,
  "date_start"           , "dcterms:temporal"            , "Data inicio"                               , "Cobertura"                          ,       1 , FALSE     ,
  "date_end"             , "dcterms:temporal"            , "Data fim"                                  , "Cobertura"                          ,       1 , FALSE     ,
  "temporal_coverage"    , "Dataset Date Range"          , "Cobertura temporal"                        , "Cobertura"                          ,       1 , FALSE     ,
  "geographic_coverage"  , "dcterms:spatial"             , "Cobertura geogr\u00e1fica"                 , "Cobertura"                          ,       3 , FALSE     ,
  "related_datasets"     , "Related Datasets"            , "Conjuntos de dados relacionados"           , "Publica\u00e7\u00f5es relacionadas" ,       1 , FALSE     ,
  "publication_citation" , "dcterms:isReferencedBy"      , "Cita\u00e7\u00e3o da publica\u00e7\u00e3o" , "Publica\u00e7\u00f5es relacionadas" ,       1 , FALSE     ,
  "publication_url"      , "Related Publication URL"     , "URL da publica\u00e7\u00e3o"               , "Publica\u00e7\u00f5es relacionadas" ,       1 , FALSE     ,
  "publication_id_type"  , "Related Publication ID Type" , "Tipo de identificador"                     , "Publica\u00e7\u00f5es relacionadas" ,       1 , FALSE     ,
  "publication_id"       , "Related Publication ID"      , "Identificador da publica\u00e7\u00e3o"     , "Publica\u00e7\u00f5es relacionadas" ,       1 , FALSE
)
# nolint end

field_labels <- stats::setNames(metadata_fields$label, metadata_fields$key)

metadata_header <- c("Termo", "Campo", "Valor", "Preenchimento")

# Text and error cells read as missing, as openxlsx did.
metadata_na <- c("#N/A", "NA")

#' Update metadata values in an existing metadata sheet
#'
#' Writes values (title, author, keywords, etc.) into column 3 of a
#' Dataverse metadata sheet, looking up the correct row by the field
#' label in column 2.
#'
#' Fields that span several rows, such as \code{subject} or
#' \code{contact}, take a character vector with one value per row.
#'
#' @param file_path Path to the \code{.xlsx} workbook.
#' @param sheet_name Sheet name within the workbook.
#' @param updates A named list of values. Names are field keys such as
#'   \code{"title"}, \code{"author"}, or \code{"publication_url"}; an
#'   unknown key is an error that lists the valid ones.
#'
#' @return Invisibly returns the modified data frame.
#' @export
#'
#' @examples
#' \dontrun{
#' update_metadata(
#'   "Dataverse_-_Metadados.xlsx",
#'   "1-bilhetagem",
#'   list(title = "Novo T\u00edtulo", author = "Reginatto, Vinicius")
#' )
#' }
update_metadata <- function(file_path, sheet_name, updates) {
  check_updates(updates)
  wb <- openxlsx2::wb_load(file_path)
  df <- update_metadata_workbook(wb, sheet_name, updates)
  openxlsx2::wb_save(wb, file_path, overwrite = TRUE)

  cli::cli_inform("Updated {.val {sheet_name}} in {.file {file_path}}.")
  return(invisible(df))
}

# Modifies `wb` in place through its R6 methods and returns the sheet as read.
update_metadata_workbook <- function(
  wb,
  sheet_name,
  updates,
  call = rlang::caller_env()
) {
  check_updates(updates, call = call)
  check_field_keys(names(updates), call = call)
  # shortcut: templates must start on row 1; parse cell coordinates if leading blank rows are needed.
  df <- openxlsx2::wb_to_df(
    wb,
    sheet = sheet_name,
    col_names = FALSE,
    skip_empty_rows = FALSE,
    skip_empty_cols = FALSE,
    start_col = 1,
    detect_dates = FALSE,
    na = metadata_na
  )
  changes <- list()

  for (field_key in names(updates)) {
    label <- field_labels[[field_key]]
    new_value <- updates[[field_key]]
    row_idx <- which(df[, 2] == label)

    if (length(row_idx) == 0) {
      cli::cli_abort(
        c(
          "Sheet {.val {sheet_name}} has no {.val {label}} row for {.arg {field_key}}.",
          "i" = "The sheet predates this field. Recreate it with {.fn create_metadata_sheet}."
        ),
        call = call
      )
    }
    if (metadata_fields$n_rows[metadata_fields$key == field_key] == 1) {
      row_idx <- row_idx[1]
    }
    if (length(new_value) > length(row_idx)) {
      cli::cli_abort(
        "{.arg {field_key}} has {length(new_value)} value{?s}, but sheet {.val {sheet_name}} has only {length(row_idx)} row{?s} for it.",
        call = call
      )
    }

    df[row_idx, 3] <- NA_character_
    df[row_idx[seq_along(new_value)], 3] <- new_value
    changes[[length(changes) + 1]] <- list(rows = row_idx, values = new_value)
  }

  for (change in changes) {
    for (row in change$rows) {
      # Clear the value only; merges, tables, and hyperlinks stay.
      wb$clean_sheet(
        sheet = sheet_name,
        dims = openxlsx2::wb_dims(rows = row, cols = 3),
        styles = FALSE,
        merged_cells = FALSE,
        hyperlinks = FALSE,
        tables = FALSE
      )
    }
    for (i in seq_along(change$values)) {
      if (!is.na(change$values[i])) {
        wb$add_data(
          sheet = sheet_name,
          x = change$values[i],
          dims = openxlsx2::wb_dims(rows = change$rows[i], cols = 3),
          col_names = FALSE,
          inline_strings = FALSE
        )
      }
    }
  }

  return(df)
}

#' Read metadata values from a metadata sheet
#'
#' Returns the current values stored in column 3 of a Dataverse
#' metadata sheet, optionally filtered to a subset of fields.
#'
#' @param file_path Path to the \code{.xlsx} workbook.
#' @param sheet_name Sheet name or index within the workbook. May be
#'   omitted only when the workbook has a single sheet.
#' @param fields Optional character vector of field keys, such as
#'   \code{"title"} (see \code{\link{update_metadata}}). When
#'   \code{NULL} (default), all fields are returned.
#'
#' @return A named list of values. Multi-row fields return character
#'   vectors.
#' @export
#'
#' @examples
#' \dontrun{
#' read_metadata("Dataverse_-_Metadados.xlsx", "1-bilhetagem")
#' read_metadata("Dataverse_-_Metadados.xlsx", "1-bilhetagem",
#'               fields = c("title", "author"))
#' }
read_metadata <- function(file_path, sheet_name, fields = NULL) {
  wb <- openxlsx2::wb_load(file_path)
  sheets <- unname(openxlsx2::wb_get_sheet_names(wb))
  sheet_list <- cli::cli_vec(sheets, list("vec-trunc" = Inf))

  if (missing(sheet_name)) {
    if (length(sheets) > 1) {
      cli::cli_abort(
        c(
          "{.arg sheet_name} is required for workbooks with more than one sheet.",
          "i" = "Sheets in {.file {file_path}}: {.val {sheet_list}}."
        )
      )
    }
    sheet_name <- 1L
  }

  if (
    !rlang::is_string(sheet_name) && !rlang::is_scalar_integerish(sheet_name)
  ) {
    cli::cli_abort(
      "{.arg sheet_name} must be a single sheet name or index, not {.obj_type_friendly {sheet_name}}."
    )
  }

  is_unknown <- if (is.character(sheet_name)) {
    !sheet_name %in% sheets
  } else {
    is.na(sheet_name) || !sheet_name %in% seq_along(sheets)
  }

  if (is_unknown) {
    cli::cli_abort(
      c(
        "Sheet {.val {sheet_name}} not found in {.file {file_path}}.",
        "i" = "Available sheets: {.val {sheet_list}}."
      )
    )
  }

  df <- openxlsx2::wb_to_df(
    wb,
    sheet = sheet_name,
    col_names = FALSE,
    start_col = 1,
    detect_dates = FALSE,
    na = metadata_na
  )

  if (is.null(fields)) {
    all_vals <- stats::setNames(df[, 3], df[, 2])
    is_field <- !is.na(names(all_vals)) & names(all_vals) != metadata_header[2]
    return(all_vals[is_field])
  }

  result <- list()
  for (field_key in fields) {
    if (!field_key %in% metadata_fields$key) {
      cli::cli_warn("Field {.val {field_key}} not found.")
      next
    }
    row_idx <- which(df[, 2] == field_labels[[field_key]])
    if (length(row_idx) > 0) {
      values <- df[row_idx, 3]
      values <- values[!is.na(values)]
      result[[field_key]] <- if (length(values) == 0) NA else values
    } else {
      result[[field_key]] <- NA
    }
  }
  return(result)
}

#' Create a metadata workbook
#'
#' Writes a new workbook with one blank metadata sheet per name. Each
#' sheet lists every Dataverse field in four columns: the Dataverse term,
#' the Portuguese label (Campo), the value to fill in (Valor), and whether
#' the field is required (Preenchimento). Fields that take several values
#' span several rows.
#'
#' @param file_path Path to the \code{.xlsx} workbook to create.
#' @param sheets Character vector of sheet names, one per dataset.
#' @param overwrite Logical. Replace \code{file_path} if it exists.
#'
#' @return Invisibly returns \code{TRUE} on success.
#' @seealso \code{\link{create_metadata_sheet}} to add a sheet to an
#'   existing workbook, and \code{\link{update_metadata}} to fill it.
#' @export
#'
#' @examples
#' path <- tempfile(fileext = ".xlsx")
#' create_metadata_workbook(path, c("1-onibus", "2-metro"))
#' update_metadata(path, "1-onibus", list(title = "Viagens de \u00f4nibus"))
#' read_metadata(path, "1-onibus", fields = "title")
create_metadata_workbook <- function(file_path, sheets, overwrite = FALSE) {
  check_sheet_names(sheets)
  if (file.exists(file_path) && !overwrite) {
    cli::cli_abort(
      c(
        "{.file {file_path}} already exists.",
        "i" = "Use {.code overwrite = TRUE} to replace it."
      )
    )
  }

  wb <- openxlsx2::wb_workbook()
  for (sheet in sheets) {
    add_metadata_sheet(wb, sheet)
  }
  openxlsx2::wb_save(wb, file_path, overwrite = TRUE)

  cli::cli_inform("Created {.file {file_path}}.")
  return(invisible(TRUE))
}

#' Add a metadata sheet to a workbook
#'
#' Adds a blank metadata sheet, laid out as in
#' \code{\link{create_metadata_workbook}}, to an existing workbook and
#' optionally sets initial field values.
#'
#' @param file_path Path to the \code{.xlsx} workbook.
#' @param new_sheet_name Name for the new sheet.
#' @param initial_values Optional named list of field values passed to
#'   \code{\link{update_metadata}}.
#'
#' @return Invisibly returns \code{TRUE} on success.
#' @export
#'
#' @examples
#' \dontrun{
#' create_metadata_sheet(
#'   "Dataverse_-_Metadados.xlsx",
#'   "3-gps-onibus",
#'   initial_values = list(
#'     title = "GPS \u00d4nibus",
#'     subject = c("Mobilidade", "GPS")
#'   )
#' )
#' }
create_metadata_sheet <- function(
  file_path,
  new_sheet_name,
  initial_values = NULL
) {
  if (
    !is.null(initial_values) &&
      (!is.list(initial_values) || is.null(names(initial_values)))
  ) {
    cli::cli_abort(
      c(
        "{.arg initial_values} must be a named list, not {.obj_type_friendly {initial_values}}.",
        "i" = "The {.arg template_sheet} argument was removed in utilscidados 0.2.0."
      )
    )
  }
  wb <- openxlsx2::wb_load(file_path)
  existing <- unname(openxlsx2::wb_get_sheet_names(wb))
  check_sheet_names(new_sheet_name, existing, arg = "new_sheet_name")

  add_metadata_sheet(wb, new_sheet_name)
  if (!is.null(initial_values)) {
    update_metadata_workbook(wb, new_sheet_name, initial_values)
  }
  openxlsx2::wb_save(wb, file_path, overwrite = TRUE)

  cli::cli_inform(
    "Created sheet {.val {new_sheet_name}} in {.file {file_path}}."
  )
  return(invisible(TRUE))
}

# Rows of a blank sheet: a section row before each group of fields, then
# one row per value a field can hold.
metadata_rows <- function() {
  fields <- metadata_fields[
    rep(seq_len(nrow(metadata_fields)), metadata_fields$n_rows),
  ]
  first <- !duplicated(fields$key)
  hint <- ifelse(fields$required, "Obrigat\u00f3rio", "Opcional")
  hint <- ifelse(
    fields$n_rows > 1,
    paste0(hint, " \u00b7 at\u00e9 ", fields$n_rows, ", um por linha"),
    hint
  )
  fields$hint <- ifelse(first, hint, NA_character_)
  fields$kind <- ifelse(
    first,
    ifelse(fields$required, "required", "optional"),
    "repeat"
  )
  sections <- unique(fields$section)
  heads <- tibble::tibble(section = sections, term = sections, kind = "section")

  rows <- dplyr::bind_rows(heads, fields)
  rows <- rows[order(match(rows$section, sections), rows$kind != "section"), ]
  rows$value <- NA_character_
  return(rows[c("term", "label", "value", "hint", "kind")])
}

# Modifies `wb` in place through its R6 methods.
add_metadata_sheet <- function(wb, sheet_name) {
  rows <- metadata_rows()
  body <- seq_len(nrow(rows)) + 2L
  dims_of <- function(kinds, cols) {
    openxlsx2::wb_dims(rows = body[rows$kind %in% kinds], cols = cols)
  }
  all_body <- openxlsx2::wb_dims(rows = body, cols = 1:4)
  fields <- c("required", "optional", "repeat")
  grey <- openxlsx2::wb_color("FF767676")
  line <- openxlsx2::wb_color("FFBFBFBF")

  wb$add_worksheet(
    sheet_name,
    grid_lines = FALSE,
    orientation = "landscape",
    paper_size = 9
  )
  wb$add_data(x = paste("Metadados -", sheet_name), dims = "A1")
  wb$add_data(x = t(metadata_header), dims = "A2", col_names = FALSE)
  wb$add_data(
    x = rows[1:4],
    dims = "A3",
    col_names = FALSE,
    na = NULL,
    inline_strings = FALSE
  )

  wb$add_font(dims = "A1", bold = TRUE, size = 13)
  wb$add_font(dims = "A2:D2", bold = TRUE)
  wb$add_border(
    dims = "A2:D2",
    top_border = NULL,
    left_border = NULL,
    right_border = NULL
  )
  wb$add_cell_style(dims = all_body, vertical = "top", wrap_text = TRUE)
  wb$add_border(
    dims = all_body,
    bottom_color = line,
    top_border = NULL,
    left_border = NULL,
    right_border = NULL,
    inner_hgrid = "thin",
    inner_hcolor = line
  )
  wb$add_cell_style(dims = dims_of(fields, 3), num_fmt_id = 49)
  wb$add_font(dims = dims_of(fields, c(1, 4)), color = grey, size = 9)
  wb$add_font(dims = dims_of("required", 2), bold = TRUE)
  wb$add_font(dims = dims_of("repeat", 2), color = grey)
  wb$add_font(dims = dims_of("section", 1), bold = TRUE)
  wb$add_cell_style(dims = dims_of("section", 1:4), vertical = "bottom")

  wb$set_col_widths(cols = 1:4, widths = c(24, 30, 70, 26))
  wb$set_row_heights(rows = body[rows$kind == "section"], heights = 24)
  wb$freeze_pane(first_active_row = 3, first_active_col = 3)
  wb$page_setup(fit_to_width = TRUE, print_title_rows = 1:2)
  return(invisible(wb))
}

check_updates <- function(updates, call = rlang::caller_env()) {
  keys <- names(updates)
  if (
    !is.list(updates) ||
      is.null(keys) ||
      any(is.na(keys) | keys == "") ||
      anyDuplicated(keys) > 0
  ) {
    cli::cli_abort(
      "{.arg updates} must be a list with unique, non-empty names.",
      call = call
    )
  }
}

# Excel sheet names: 1 to 31 characters, none of `[]:*?/\`, and unique
# ignoring case among themselves and the sheets already in the workbook.
check_sheet_names <- function(
  sheets,
  existing = character(),
  arg = "sheets",
  call = rlang::caller_env()
) {
  if (!is.character(sheets) || length(sheets) == 0 || anyNA(sheets)) {
    cli::cli_abort(
      "{.arg {arg}} must be a character vector of sheet names.",
      call = call
    )
  }
  bad <- sheets[
    !nzchar(sheets) |
      nchar(sheets) > 31 |
      grepl("[\\[\\]:*?/\\\\]", sheets, perl = TRUE)
  ]
  if (length(bad) > 0) {
    cli::cli_abort(
      c(
        "{.arg {arg}} has names Excel cannot use: {.val {bad}}.",
        "i" = "Sheet names need 1 to 31 characters and none of {.code [ ] : * ? / \\}."
      ),
      call = call
    )
  }
  lower <- tolower(c(existing, sheets))
  clash <- sheets[duplicated(lower)[length(existing) + seq_along(sheets)]]
  if (length(clash) > 0) {
    cli::cli_abort(
      c(
        "{.arg {arg}} has names already in use: {.val {clash}}.",
        "i" = "Excel compares sheet names ignoring case."
      ),
      call = call
    )
  }
}

check_field_keys <- function(keys, call = rlang::caller_env()) {
  unknown <- setdiff(keys, metadata_fields$key)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "Unknown metadata field{?s}: {.val {unknown}}.",
        "i" = "Known fields: {.val {metadata_fields$key}}."
      ),
      call = call
    )
  }
}

#' Validate a metadata sheet for completeness
#'
#' Checks a generated Metadados sheet for:
#' \itemize{
#'   \item Empty required fields, as listed in the sheet's
#'     Preenchimento column.
#'   \item Fewer than 3 keywords (Assunto).
#'   \item Leftover \code{[CONFIRMAR...]} / TODO-style placeholder markers.
#' }
#'
#' When \code{strict = FALSE} (the default), missing required fields
#' produce a warning and placeholder markers produce a message. When
#' \code{strict = TRUE}, missing required fields abort with an error.
#'
#' @param file_path Path to the \code{.xlsx} workbook.
#' @param sheet_name Sheet name within the workbook.
#' @param strict Logical. When \code{TRUE}, missing required fields
#'   trigger \code{cli_abort} instead of \code{cli_warn}.
#'
#' @return Invisibly returns \code{TRUE} if all checks pass, \code{FALSE}
#'   otherwise (invisibly).
#' @export
#'
#' @examples
#' \dontrun{
#' validate_metadata("Dataverse_-_Metadados.xlsx", "1-bilhetagem")
#' validate_metadata("Dataverse_-_Metadados.xlsx", "1-bilhetagem", strict = TRUE)
#' }
validate_metadata <- function(file_path, sheet_name, strict = FALSE) {
  all_keys <- metadata_fields$key
  meta <- read_metadata(file_path, sheet_name, fields = all_keys)

  signal <- if (strict) cli::cli_abort else cli::cli_warn
  ok <- TRUE

  # Assunto gets its own keyword check below.
  required_fields <- setdiff(
    metadata_fields$key[metadata_fields$required],
    "subject"
  )
  for (f in required_fields) {
    val <- meta[[f]]
    if (is.null(val) || all(is.na(val)) || all(grepl("^\\s*$", val))) {
      signal(
        "Required field {.field {field_labels[[f]]}} is empty in sheet {.val {sheet_name}}."
      )
      ok <- FALSE
    }
  }

  keywords <- meta[["subject"]]
  if (
    is.null(keywords) ||
      all(is.na(keywords)) ||
      sum(!is.na(keywords) & nzchar(keywords)) < 3
  ) {
    signal(
      "Field {.field Assunto} must have at least 3 keywords in sheet {.val {sheet_name}}."
    )
    ok <- FALSE
  }

  for (nm in all_keys) {
    vals <- meta[[nm]]
    if (all(is.na(vals))) {
      next
    }
    for (v in vals) {
      if (is.na(v)) {
        next
      }
      if (
        grepl("\\[CONFIRMAR", v, ignore.case = TRUE) ||
          grepl("TODO", v, ignore.case = TRUE)
      ) {
        cli::cli_warn(
          "Field {.field {field_labels[[nm]]}} contains a placeholder marker: {.val {v}}."
        )
        ok <- FALSE
      }
    }
  }

  if (ok) {
    cli::cli_inform("All checks passed for sheet {.val {sheet_name}}.")
  }
  return(invisible(ok))
}
