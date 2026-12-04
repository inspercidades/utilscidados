# update_metadata errors when an old sheet lacks a known field

    Code
      update_metadata(path, "Antiga", list(title = "new", publication_url = "https://example.org"))
    Condition
      Error in `update_metadata()`:
      ! Sheet "Antiga" has no "URL da publicação" row for `publication_url`.
      i The sheet predates this field. Recreate it with `create_metadata_sheet()`.

