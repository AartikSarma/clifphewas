#' Read and validate a CLIF project configuration
#'
#' Reads a CLIF-style `config.json` that points at a site's CLIF tables. The
#' reader tolerates the key spellings used across CLIF projects
#' (`site_name`/`site`, `tables_path`/`data_directory`, `file_type`/`filetype`).
#'
#' @param path Path to a JSON config file, or a named list/`phewas_config`
#'   already in memory.
#' @return An object of class `phewas_config`: a list with at least
#'   `site_name`, `tables_path`, and `file_type`, plus any other keys present
#'   in the file (e.g. `timezone`, `date_range`).
#' @export
#' @examples
#' \dontrun{
#' config <- phewas_config("config/config.json")
#' }
phewas_config <- function(path) {
  if (inherits(path, "phewas_config")) {
    return(path)
  }
  raw <- if (is.list(path)) {
    path
  } else {
    if (!file.exists(path)) {
      cli::cli_abort("Config file not found: {.path {path}}.")
    }
    jsonlite::read_json(path, simplifyVector = TRUE)
  }

  pick <- function(...) {
    keys <- c(...)
    hit <- keys[keys %in% names(raw)]
    if (length(hit) == 0) NULL else raw[[hit[[1]]]]
  }

  site_name   <- pick("site_name", "site", "site_id")
  tables_path <- pick("tables_path", "data_directory", "data_path", "path")
  file_type   <- pick("file_type", "filetype", "file_format")

  if (is.null(tables_path)) {
    cli::cli_abort(c(
      "Config must provide a CLIF tables path.",
      i = "Expected one of {.field tables_path}, {.field data_directory}, {.field data_path}."
    ))
  }
  if (is.null(file_type)) {
    file_type <- "parquet"
    cli::cli_alert_info("No {.field file_type} in config; defaulting to {.val parquet}.")
  }
  if (is.null(site_name)) {
    site_name <- "site"
    cli::cli_alert_warning("No {.field site_name} in config; using {.val site}.")
  }

  config <- raw
  config$site_name   <- as.character(site_name)
  config$tables_path <- as.character(tables_path)
  config$file_type   <- tolower(as.character(file_type))
  structure(config, class = "phewas_config")
}

#' @export
print.phewas_config <- function(x, ...) {
  cli::cli_h2("CLIF PheWAS config")
  cli::cli_li(c(
    "site_name: {.val {x$site_name}}",
    "tables_path: {.path {x$tables_path}}",
    "file_type: {.val {x$file_type}}"
  ))
  invisible(x)
}
