# build_data_dictionary ----

#' Build Column-level Documentation for a Dataset
#'
#' Produces a data dictionary (one row per column) with column name, R
#' type, sample values or range, optional manual description, and
#' missing-value statistics. Designed for datasets prepared for
#' publication (e.g. on Dataverse).
#'
#' @param dat A `data.frame`, `tibble`, or `sf` object. If `sf`, the
#'   geometry column gets one row describing its geometry type and CRS. For
#'   a dataset with several tables, a named list of these objects.
#' @param tbl_description Optional `data.frame` with columns
#'   `col_names` (character) and `description` (character) giving manual
#'   descriptions for each column. Columns not listed receive an `NA`
#'   description. When `dat` is a list, an optional `table_name` column says
#'   which table each row describes. Without it, the descriptions apply to
#'   every table. Any other column is ignored when `dat` is a list.
#' @param short_names Logical. If `TRUE`, adds a `Nome no Shapefile`
#'   column with the name each column gets in a Shapefile written by
#'   [export_shapefile()], as returned by [make_short_names()]. Defaults
#'   to `FALSE`.
#'
#' @return A tibble with columns:
#'   * `tabela` - table name, only when `dat` is a list
#'   * `Nome da Coluna` - column name
#'   * `Nome no Shapefile` - column name in the Shapefile, only when
#'     `short_names = TRUE`; `"-"` for the geometry column
#'   * `Tipo da Coluna` - Portuguese label of the column type
#'     (`"Geometria"` for the geometry column)
#'   * `Valores` - sample values (categorical), range (date),
#'     `"Cont\u00ednua"` (numeric), or geometry type and CRS (geometry,
#'     e.g. `"MULTIPOLYGON \u00b7 EPSG:4326"`)
#'   * `Descri\u00e7\u00e3o` - manual description (or `NA`)
#'   * `Percentual de Obs. Ausentes` - share of missing observations (%);
#'     empty geometries count as missing
#'   * `Percentual de Preenchimento` - share of non-missing observations (%)
#'
#' @examples
#' \dontrun{
#' descs <- tibble::tibble(
#'   col_names = c("Sepal.Length", "Species"),
#'   description = c("Sepal length in cm", "Iris species")
#' )
#' build_data_dictionary(iris, tbl_description = descs)
#'
#' # One dictionary for a dataset with several tables
#' descs <- tibble::tibble(
#'   table_name = c("flowers", "cars"),
#'   col_names = c("Species", "mpg"),
#'   description = c("Iris species", "Miles per gallon")
#' )
#' dictionary <- build_data_dictionary(
#'   list(flowers = iris, cars = mtcars),
#'   tbl_description = descs
#' )
#' export_table(
#'   dictionary,
#'   "dicionario",
#'   out_dir = tempdir(),
#'   extension = c("csv", "xlsx")
#' )
#' }
#' @export
build_data_dictionary <- function(
  dat,
  tbl_description = NULL,
  short_names = FALSE
) {
  if (is.list(dat) && !is.data.frame(dat)) {
    return(build_tables_dictionary(dat, tbl_description, short_names))
  }

  geom_doc <- NULL
  if (inherits(dat, "sf")) {
    all_names <- names(dat)
    geom_doc <- describe_geometry(dat)
    dat <- sf::st_drop_geometry(dat)
  }
  if (!is.data.frame(dat)) {
    cli::cli_abort(
      "Argument {.arg dat} must be a {.cls data.frame}, an {.cls sf} object, or a named list of them."
    )
  }
  if (!rlang::is_bool(short_names)) {
    cli::cli_abort(
      "Argument {.arg short_names} must be {.val TRUE} or {.val FALSE}."
    )
  }
  if (!is.null(tbl_description)) {
    if (!is.data.frame(tbl_description)) {
      cli::cli_abort("Argument {.arg tbl_description} must be a data frame.")
    }
    required_cols <- c("col_names", "description")
    if (!all(required_cols %in% names(tbl_description))) {
      cli::cli_abort(
        "Argument {.arg tbl_description} must contain {.val col_names} and {.val description} columns."
      )
    }
    if (!is.character(tbl_description$col_names)) {
      cli::cli_abort(
        "Column {.field col_names} in {.arg tbl_description} must be character."
      )
    }
    if (!is.character(tbl_description$description)) {
      cli::cli_abort(
        "Column {.field description} in {.arg tbl_description} must be character."
      )
    }
    if (anyDuplicated(tbl_description$col_names)) {
      cli::cli_abort(
        "Column {.field col_names} in {.arg tbl_description} must be unique."
      )
    }
  }

  col_names <- names(dat)
  coltypes <- vapply(
    lapply(dat, class),
    format_coltype,
    character(1),
    USE.NAMES = FALSE
  )
  unique_values <- get_unique_values(dat)
  tbl_na_values <- get_missing_values(dat)

  doc <- tibble::tibble(
    col_names = col_names,
    tipo_coluna = coltypes,
    valores = as.character(unlist(unique_values, use.names = FALSE))
  )

  if (short_names) {
    doc <- tibble::add_column(
      doc,
      short_name = make_short_names(col_names),
      .after = "col_names"
    )
  }

  if (!is.null(geom_doc)) {
    geom_row <- geom_doc[c("col_names", "tipo_coluna", "valores")]
    if (short_names) {
      geom_row <- tibble::add_column(geom_row, short_name = "-", .after = 1)
    }
    doc <- dplyr::bind_rows(doc, geom_row)
    doc <- doc[match(all_names, doc$col_names), ]
    tbl_na_values <- dplyr::bind_rows(
      tbl_na_values,
      geom_doc[c("col_names", "missing_percent", "non_na_percent")]
    )
  }

  if (is.null(tbl_description)) {
    tbl_description <- tibble::tibble(
      col_names = doc$col_names,
      description = NA_character_
    )
  }

  doc <- dplyr::left_join(doc, tbl_description, by = "col_names")
  doc <- dplyr::left_join(doc, tbl_na_values, by = "col_names")
  return(format_documentation(doc))
}

#' Create an Index of Dataset Files
#'
#' Builds a small lookup tibble mapping original file names to the table
#' names used in published documentation.
#'
#' @param name_file Character vector of original file names (e.g. CSV or
#'   XLSX file names).
#' @param name_table Character vector of corresponding table / sheet
#'   names. Must be the same length as `name_file`.
#'
#' @return A tibble with two columns:
#'   `Nome da aba/tabela` and `Nome original do arquivo (csv/xlsx)`.
#'
#' @examples
#' \dontrun{
#' build_file_index(
#'   name_file = c("dados_2023.csv", "dados_2024.csv"),
#'   name_table = c("dados_2023", "dados_2024")
#' )
#' }
#' @export
build_file_index <- function(name_file, name_table) {
  if (length(name_file) != length(name_table)) {
    cli::cli_abort(
      "{.arg name_file} and {.arg name_table} must have the same length."
    )
  }
  if (length(name_file) < 1) {
    cli::cli_abort("{.arg name_file} must have at least one element.")
  }

  tbl_index_docs <- tibble::tibble(
    `Nome da aba/tabela` = name_table,
    `Nome original do arquivo (csv/xlsx)` = name_file
  )
  return(tbl_index_docs)
}

# Internal helpers ----

#' Stack the dictionaries of several tables
#'
#' @param tables A named list of data frames or `sf` objects.
#' @param tbl_description,short_names See [build_data_dictionary()].
#' @param call Environment reported in error messages.
#' @return A tibble with the dictionary rows of every table and their table
#'   name in `tabela`.
#' @keywords internal
#' @noRd
build_tables_dictionary <- function(
  tables,
  tbl_description,
  short_names,
  call = rlang::caller_env()
) {
  if (length(tables) == 0 || !rlang::is_named(tables)) {
    cli::cli_abort(
      "Argument {.arg dat} must be a data frame or a non-empty named list of tables.",
      call = call
    )
  }
  if (anyDuplicated(names(tables))) {
    cli::cli_abort("Table names in {.arg dat} must be unique.", call = call)
  }
  is_table <- vapply(tables, is.data.frame, logical(1))
  if (!all(is_table)) {
    cli::cli_abort(
      "Every element of {.arg dat} must be a data frame. Check {.val {names(tables)[!is_table]}}.",
      call = call
    )
  }

  docs <- lapply(names(tables), function(name) {
    descriptions <- tbl_description
    if (is.data.frame(descriptions)) {
      descriptions <- as.data.frame(descriptions)
      if ("table_name" %in% names(descriptions)) {
        is_current <- descriptions$table_name %in% name
        descriptions <- descriptions[is_current, , drop = FALSE]
      }
      # Other columns could clash with the names of the dictionary columns.
      keep <- intersect(c("col_names", "description"), names(descriptions))
      descriptions <- descriptions[keep]
    }
    return(build_data_dictionary(tables[[name]], descriptions, short_names))
  })
  names(docs) <- names(tables)
  return(dplyr::bind_rows(docs, .id = "tabela"))
}

#' Summarise sample values for each column of a data frame
#'
#' For character columns, lists the first few unique values (up to ~50
#' characters total). For Date columns, gives a min/max range. For
#' numeric columns, returns `"Cont\u00ednua"`.
#'
#' @param dat A data frame.
#' @return A one-row tibble whose names match `names(dat)`.
#' @keywords internal
#' @noRd
get_unique_values <- function(dat) {
  col_names <- names(dat)
  is_text <- vapply(dat, \(x) is.character(x) || is.factor(x), logical(1))
  txt_cols <- col_names[is_text]
  lgl_cols <- col_names[vapply(dat, is.logical, logical(1))]
  date_cols <- col_names[vapply(
    dat,
    \(x) inherits(x, "Date") || inherits(x, "POSIXt"),
    logical(1)
  )]
  num_cols <- col_names[vapply(dat, is.numeric, logical(1))]

  result <- character(ncol(dat))
  result <- stats::setNames(result, col_names)

  if (length(txt_cols) > 0) {
    txt_unique_values <- vapply(
      dat[txt_cols],
      \(x) glimpse_text_values(as.character(x)),
      character(1)
    )
    result[txt_cols] <- txt_unique_values
  }
  if (length(lgl_cols) > 0) {
    lgl_unique_values <- vapply(
      dat[lgl_cols],
      \(x) glimpse_text_values(as.character(x)),
      character(1)
    )
    result[lgl_cols] <- lgl_unique_values
  }
  if (length(num_cols) > 0) {
    result[num_cols] <- "Cont\u00ednua"
  }
  if (length(date_cols) > 0) {
    date_range <- vapply(
      dat[date_cols],
      \(x) {
        valid <- x[!is.na(x)]
        if (length(valid) == 0) {
          return("-")
        }
        return(stringr::str_c(min(valid), " / ", max(valid)))
      },
      character(1)
    )
    result[date_cols] <- date_range
  }

  out <- tibble::as_tibble(as.list(result))
  return(out)
}

#' Describe the geometry column of an sf object
#'
#' Returns one dictionary row with the geometry type and CRS. Empty
#' geometries count as missing.
#'
#' @param x An `sf` object.
#' @return A one-row tibble with the columns of a dictionary row, except
#'   `short_name` and `description`.
#' @keywords internal
#' @noRd
describe_geometry <- function(x) {
  geom <- sf::st_geometry(x)

  geom_type <- as.character(sf::st_geometry_type(geom, by_geometry = FALSE))
  if (geom_type == "GEOMETRY") {
    types <- unique(as.character(sf::st_geometry_type(geom)))
    if (length(types) > 0) {
      geom_type <- paste(types, collapse = ", ")
    }
  }

  crs <- sf::st_crs(geom)
  crs_label <- if (!is.na(crs$epsg)) {
    paste0("EPSG:", crs$epsg)
  } else if (is.na(crs)) {
    "sem CRS"
  } else if (!is.na(crs$Name) && !trimws(crs$Name) %in% c("", "unknown")) {
    crs$Name
  } else {
    "CRS personalizado"
  }

  n_obs <- length(geom)
  n_empty <- sum(sf::st_is_empty(geom))
  missing_percent <- NA_real_
  non_na_percent <- NA_real_
  if (n_obs > 0) {
    missing_percent <- round(100 * n_empty / n_obs, 2)
    non_na_percent <- round(100 * (n_obs - n_empty) / n_obs, 2)
  }

  out <- tibble::tibble(
    col_names = attr(x, "sf_column"),
    tipo_coluna = "Geometria",
    valores = paste(geom_type, crs_label, sep = " \u00b7 "),
    missing_percent = missing_percent,
    non_na_percent = non_na_percent
  )
  return(out)
}

#' Build a short comma-separated preview of unique text values
#'
#' @param x A character vector.
#' @keywords internal
#' @noRd
glimpse_text_values <- function(x) {
  x10 <- utils::head(unique(stats::na.omit(x)), 10)
  if (length(x10) == 0) {
    return("Primeiros valores: -")
  }
  tsl <- cumsum(nchar(x10))
  if (min(tsl) >= 50) {
    label_text <- substr(x10[1], 1, 50)
    return(stringr::str_c("Primeiros valores: ", label_text, ", ..."))
  }
  indmax <- max(which(tsl < 50))
  label_text <- paste(x10[seq_len(indmax)], collapse = ", ")
  if (max(tsl) < 50) {
    return(stringr::str_c("Primeiros valores: ", label_text))
  } else {
    return(stringr::str_c("Primeiros valores: ", label_text, ", ..."))
  }
}

#' Translate an R class label to a Portuguese display name
#' @keywords internal
#' @noRd
format_coltype <- function(x) {
  y <- c(
    "numeric" = "Num\u00e9rico",
    "integer" = "Num\u00e9rico",
    "double" = "Num\u00e9rico",
    "character" = "Texto",
    "factor" = "Texto",
    "logical" = "L\u00f3gico",
    "Date" = "Data",
    "POSIXct" = "Data",
    "POSIXt" = "Data"
  )
  matched <- as.character(stats::na.omit(y[x]))
  if (length(matched) == 0) {
    return(NA_character_)
  } else {
    return(matched[1])
  }
}

#' Compute missing-value statistics for each column
#' @keywords internal
#' @noRd
get_missing_values <- function(dat) {
  if (ncol(dat) == 0) {
    return(tibble::tibble(
      col_names = character(0),
      missing_percent = numeric(0),
      non_na_percent = numeric(0)
    ))
  }
  return(
    dat |>
      dplyr::summarise(dplyr::across(
        dplyr::everything(),
        list(
          total_obs = ~ length(.x),
          missing_count = ~ sum(is.na(.x)),
          missing_percent = ~ if (length(.x) == 0) {
            NA_real_
          } else {
            round(100 * sum(is.na(.x)) / length(.x), 2)
          },
          non_na_percent = ~ if (length(.x) == 0) {
            NA_real_
          } else {
            round(100 * sum(!is.na(.x)) / length(.x), 2)
          }
        )
      )) |>
      tidyr::pivot_longer(
        cols = dplyr::everything(),
        names_to = c("col_names", "metric"),
        names_sep = "_(?=total_obs|missing_count|missing_percent|non_na_percent)",
        values_to = "value"
      ) |>
      tidyr::pivot_wider(names_from = "metric", values_from = "value") |>
      dplyr::select(
        dplyr::all_of(c("col_names", "missing_percent", "non_na_percent"))
      )
  )
}

#' Rename the technical documentation columns to user-facing labels
#' @keywords internal
#' @noRd
format_documentation <- function(dat) {
  rename_cols <- c(
    "Nome da Coluna" = "col_names",
    "Nome no Shapefile" = "short_name",
    "Tipo da Coluna" = "tipo_coluna",
    "Valores" = "valores",
    "Descri\u00e7\u00e3o" = "description",
    "Percentual de Obs. Ausentes" = "missing_percent",
    "Percentual de Preenchimento" = "non_na_percent"
  )

  dat <- dplyr::mutate(
    dat,
    description = dplyr::case_when(
      is.na(description) ~ NA_character_,
      stringr::str_detect(description, "\\.$") ~ description,
      TRUE ~ paste0(description, ".")
    )
  )
  return(dplyr::rename(dat, dplyr::any_of(rename_cols)))
}

# Quiet R CMD check about NSE column references
utils::globalVariables(c("description"))
