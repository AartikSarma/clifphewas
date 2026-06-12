#' Open CLIF tables from a site's data directory
#'
#' Opens the requested CLIF tables (parquet or csv) from the directory named in
#' `config$tables_path`. Files are expected to follow the CLIF naming
#' convention `clif_<table>.<ext>`. By default tables are opened lazily as
#' Arrow datasets so that large tables (vitals, labs) are not pulled into
#' memory until a downstream verb calls [dplyr::collect()].
#'
#' @param config A `phewas_config` (see [phewas_config()]) or a path to one.
#' @param tables Character vector of CLIF table names (without the `clif_`
#'   prefix). Defaults to the tables PheWAS needs: patient, hospitalization,
#'   and the two diagnosis tables.
#' @param lazy If `TRUE` (default) return lazily-opened Arrow objects; if
#'   `FALSE` collect each table into a tibble immediately.
#' @return A named list (class `clif_tables`) with one element per requested
#'   table. The originating `config` is stored as an attribute.
#' @export
read_clif_tables <- function(config,
                             tables = c("patient", "hospitalization",
                                        "patient_diagnosis", "hospital_diagnosis"),
                             lazy = TRUE) {
  config <- phewas_config(config)
  ext <- switch(config$file_type,
    parquet = "parquet",
    csv = "csv",
    cli::cli_abort("Unsupported file_type {.val {config$file_type}}; use {.val parquet} or {.val csv}.")
  )

  out <- lapply(tables, function(tbl) {
    path <- file.path(config$tables_path, paste0("clif_", tbl, ".", ext))
    if (!file.exists(path)) {
      cli::cli_abort(c(
        "CLIF table {.val {tbl}} not found.",
        i = "Expected file {.path {path}}."
      ))
    }
    obj <- if (ext == "parquet") {
      arrow::open_dataset(path, format = "parquet")
    } else {
      arrow::open_dataset(path, format = "csv")
    }
    if (lazy) obj else collect_if_arrow(obj)
  })
  names(out) <- tables
  structure(out, class = "clif_tables", config = config)
}

#' @export
print.clif_tables <- function(x, ...) {
  cfg <- attr(x, "config")
  cli::cli_h2("CLIF tables")
  if (!is.null(cfg)) cli::cli_text("site: {.val {cfg$site_name}}")
  for (nm in names(x)) {
    cli::cli_li("{.field {nm}}")
  }
  invisible(x)
}
