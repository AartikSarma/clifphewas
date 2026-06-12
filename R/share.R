#' Summarize PheWAS results into a shareable aggregate
#'
#' Reduces a `phewas_results` tibble to the per-phecode summary statistics that
#' may safely leave a site under the CLIF federated model. The output contains
#' **only** model estimates and counts — never a unit identifier or any
#' individual-level row.
#'
#' Small-cell suppression: any phecode whose case **or** control count is below
#' `min_cell` is suppressed (its estimates and exact counts set to `NA`, with
#' `suppressed = TRUE`), as are non-converged models. Suppressed phecodes are
#' retained as rows so a central analyst knows they were tested, but their
#' numbers are withheld.
#'
#' @param results A `phewas_results` tibble (after [correct_pvalues()] ideally).
#' @param config Optional `phewas_config`; its `site_name` is recorded.
#' @param site_name Site label (overrides `config$site_name`).
#' @param min_cell Minimum case and control count to release a phecode's numbers
#'   (default `10`).
#' @return A tibble (`phewas_aggregate`) with `site_name`, `phecode`,
#'   `phecode_string`, `category`, `beta`, `se`, `or`, `or_lci`, `or_uci`,
#'   `p_value`, `n_cases`, `n_controls`, `n_total`, `converged`, `model_method`,
#'   `suppressed`.
#' @export
summarise_for_sharing <- function(results, config = NULL, site_name = NULL,
                                  min_cell = 10) {
  require_columns(results, c("phecode", "beta", "se", "n_cases", "n_controls"))
  if (is.null(site_name)) {
    site_name <- if (!is.null(config)) phewas_config(config)$site_name else "site"
  }

  agg <- results |>
    dplyr::mutate(
      suppressed = is.na(.data$n_cases) | is.na(.data$n_controls) |
        .data$n_cases < min_cell | .data$n_controls < min_cell |
        !isTRUE_vec(.data$converged),
      site_name = site_name,
      model_method = .data$method
    )

  # Blank out every shareable number for suppressed rows.
  num_cols <- c("beta", "se", "or", "or_lci", "or_uci", "p_value",
                "n_cases", "n_controls", "n_total")
  num_cols <- intersect(num_cols, names(agg))
  sup <- agg$suppressed
  for (col in num_cols) agg[[col]][sup] <- NA_real_

  keep <- intersect(
    c("site_name", "phecode", "phecode_string", "category", "beta", "se",
      "or", "or_lci", "or_uci", "p_value", "n_cases", "n_controls",
      "n_total", "converged", "model_method", "suppressed"),
    names(agg)
  )
  out <- dplyr::select(agg, dplyr::all_of(keep))

  cli::cli_alert_success(
    "Prepared {nrow(out)} phecode{?s} for sharing; {sum(out$suppressed)} suppressed (min_cell = {min_cell})."
  )
  structure(out, class = c("phewas_aggregate", class(out)),
            min_cell = min_cell, site_name = site_name)
}

isTRUE_vec <- function(x) {
  if (is.null(x)) return(FALSE)
  vapply(x, isTRUE, logical(1))
}

#' Write a shareable aggregate plus its metadata sidecar
#'
#' Writes the aggregate result file and a JSON metadata sidecar to `dir`. These
#' two files are what a site contributes to the central repository — they carry
#' no individual-level data.
#'
#' @param aggregate A `phewas_aggregate` from [summarise_for_sharing()].
#' @param dir Output directory (created if needed).
#' @param config Optional `phewas_config` for site metadata.
#' @param predictor,covariates Optional strings recording the analysis spec in
#'   the metadata sidecar.
#' @param format `"parquet"` (default) or `"csv"`.
#' @return The path to the written aggregate file, invisibly.
#' @export
write_phewas_aggregate <- function(aggregate, dir, config = NULL,
                                   predictor = NULL, covariates = NULL,
                                   format = c("parquet", "csv")) {
  format <- rlang::arg_match(format)
  site <- attr(aggregate, "site_name") %||% "site"
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)

  data_path <- file.path(dir, glue::glue("{site}_phewas_aggregate.{format}"))
  if (format == "parquet") {
    arrow::write_parquet(aggregate, data_path)
  } else {
    utils::write.csv(aggregate, data_path, row.names = FALSE)
  }

  meta <- list(
    site_name = site,
    clifphewas_version = as.character(utils::packageVersion("clifphewas")),
    r_version = as.character(getRversion()),
    phecode_map_version = "X",
    min_cell = attr(aggregate, "min_cell"),
    predictor = predictor,
    covariates = covariates,
    n_phecodes = nrow(aggregate),
    n_suppressed = sum(aggregate$suppressed, na.rm = TRUE),
    generated = format(Sys.time(), tz = "UTC", usetz = TRUE)
  )
  if (!is.null(config)) {
    config <- phewas_config(config)
    meta$timezone <- config$timezone
    meta$date_range <- config$date_range
  }
  meta_path <- file.path(dir, glue::glue("{site}_phewas_metadata.json"))
  jsonlite::write_json(meta, meta_path, auto_unbox = TRUE, pretty = TRUE, null = "null")

  cli::cli_alert_success("Wrote {.path {data_path}} and {.path {meta_path}}.")
  invisible(data_path)
}

`%||%` <- function(x, y) if (is.null(x)) y else x
