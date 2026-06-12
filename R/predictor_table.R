#' Validate an investigator-supplied predictor table
#'
#' The recommended way to supply a custom predictor is a single table with the
#' CLIF join key and exactly one predictor column. This checks that contract:
#' the key column for `unit` is present and correctly formatted (CLIF
#' identifiers are character strings), there is exactly one other column (the
#' predictor), keys are non-missing, and there is one row per unit. The key is
#' coerced to character and trimmed so it joins cleanly against a cohort.
#'
#' @param predictor_tbl A data frame with a CLIF key column and one predictor
#'   column.
#' @param unit Analysis unit the table is keyed for: `"patient"` (key
#'   `patient_id`) or `"hospitalization"` (key `hospitalization_id`).
#' @return The validated predictor table (a tibble), with the key coerced to a
#'   trimmed character vector. The predictor column name is attached as the
#'   `"predictor_name"` attribute.
#' @seealso [read_predictor()] to read and validate from a file, and
#'   [add_predictor()] to attach the result to a cohort.
#' @export
validate_predictor <- function(predictor_tbl, unit = c("patient", "hospitalization")) {
  unit <- rlang::arg_match(unit)
  key <- unit_key(unit)
  predictor_tbl <- tibble::as_tibble(predictor_tbl)
  require_columns(predictor_tbl, key)

  others <- setdiff(names(predictor_tbl), key)
  if (length(others) != 1) {
    cli::cli_abort(c(
      "A predictor table must have exactly one column besides the key {.field {key}}.",
      i = "Found {length(others)} other column{?s}: {.field {others}}.",
      i = "Keep only the key and a single predictor column."
    ))
  }

  if (!is.character(predictor_tbl[[key]])) {
    cli::cli_alert_info(
      "Coercing {.field {key}} to character (CLIF identifiers are character strings)."
    )
    predictor_tbl[[key]] <- as.character(predictor_tbl[[key]])
  }
  predictor_tbl[[key]] <- trimws(predictor_tbl[[key]])

  if (any(is.na(predictor_tbl[[key]]) | predictor_tbl[[key]] == "")) {
    cli::cli_abort("Predictor table has missing or empty {.field {key}} values.")
  }
  n_dup <- sum(duplicated(predictor_tbl[[key]]))
  if (n_dup > 0) {
    cli::cli_abort(c(
      "Predictor table has {n_dup} duplicate {.field {key}} value{?s}; expected one row per {unit}.",
      i = "Aggregate to one row per {unit} before using it as a predictor."
    ))
  }

  cli::cli_alert_success(
    "Validated predictor {.field {others}}: {nrow(predictor_tbl)} {unit}{?s}, keyed by {.field {key}}."
  )
  attr(predictor_tbl, "predictor_name") <- others
  predictor_tbl
}

#' Read and validate a predictor table from a file
#'
#' Reads a single-predictor table (parquet or csv) and validates it with
#' [validate_predictor()]. This is the recommended workflow for a custom
#' predictor: an investigator generates one file with the CLIF join key and one
#' predictor column, and this reads it ready to hand to [add_predictor()].
#'
#' @param path Path to a `.parquet` or `.csv` file.
#' @param unit Analysis unit the table is keyed for: `"patient"` or
#'   `"hospitalization"`.
#' @param file_type Optional override for the file type (`"parquet"` or
#'   `"csv"`); inferred from the file extension when `NULL`.
#' @return The validated predictor table (see [validate_predictor()]).
#' @export
#' @examples
#' \dontrun{
#' pred <- read_predictor("phenotype_labels.parquet", unit = "hospitalization")
#' cohort <- add_predictor(cohort, pred)
#' # the predictor column name, if you need it downstream:
#' attr(pred, "predictor_name")
#' }
read_predictor <- function(path, unit = c("patient", "hospitalization"),
                           file_type = NULL) {
  unit <- rlang::arg_match(unit)
  if (!file.exists(path)) {
    cli::cli_abort("Predictor file not found: {.path {path}}.")
  }
  ft <- tolower(file_type %||% tools::file_ext(path))
  tbl <- switch(ft,
    parquet = tibble::as_tibble(arrow::read_parquet(path)),
    csv = tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE)),
    cli::cli_abort("Unsupported predictor file type {.val {ft}}; use {.val parquet} or {.val csv}.")
  )
  validate_predictor(tbl, unit = unit)
}
