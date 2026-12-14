#' Write dummy tables as files ehrQL can read
#'
#' Writes one file per table into a folder, named after the table (e.g.
#' `patients.csv`). Pass the folder to ehrQL with `--dummy-tables`:
#'
#' ```
#' opensafely exec ehrql:v1 generate-dataset analysis/dataset_definition.py \
#'   --dummy-tables dummy_tables/ --output output/dataset.csv
#' ```
#'
#' Files are written the way ehrQL reads them: dates as `YYYY-MM-DD`, missing
#' values as empty cells, and `TRUE`/`FALSE` as `T`/`F`. Existing files are
#' replaced.
#'
#' @param tables A named list of tables, e.g.
#'   `list(patients = patients, medications = medications)`. Names must be
#'   table names from [schema_tables()].
#' @param dir The folder to write to. It is created if it doesn't exist.
#' @param format `"csv"`, or `"csv.gz"` for gzip-compressed files, which are
#'   smaller.
#' @return The paths of the files written, invisibly.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(100)
#' dir <- file.path(tempdir(), "dummy_tables")
#' write_dummy_tables(list(patients = patients), dir)
#' list.files(dir)
#' readLines(file.path(dir, "patients.csv"), n = 3)
write_dummy_tables <- function(tables, dir, format = c("csv", "csv.gz")) {
  format <- match.arg(format)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  paths <- file.path(dir, paste0(names(tables), ".", format))

  for (table_number in seq_along(tables)) {
    # A copy, so writing T/F doesn't change the caller's table.
    dummy_data <- copy(tables[[table_number]])
    # ehrQL reads booleans only as T and F; fwrite() would write TRUE and FALSE.
    for (column_name in names(dummy_data)) {
      if (is.logical(dummy_data[[column_name]])) {
        set(dummy_data, j = column_name, value = ifelse(dummy_data[[column_name]], "T", "F"))
      }
    }
    # fwrite() writes dates as YYYY-MM-DD; na = "" writes missing values as
    # empty cells; compress = "auto" gzips files whose names end in ".gz".
    fwrite(dummy_data, paths[table_number], na = "", compress = "auto")
  }
  invisible(paths)
}
