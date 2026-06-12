#' Build a case / control / exclude phenotype matrix
#'
#' Applies the PheWAS "rule of two" to per-unit phecode record counts. A unit is
#' a **case** for a phecode when its record count meets `min_code_count`. When
#' `apply_exclusions = TRUE`, a unit with at least one but fewer than
#' `min_code_count` records is **excluded** (set aside, neither case nor
#' control) for that phecode, so ambiguous/rule-out diagnoses do not pollute the
#' control group.
#'
#' The returned matrix is **sparse**: it stores only case and exclude rows.
#' Every other unit in the analysis cohort is an implicit control for a given
#' phecode. Control counts are resolved later against the cohort universe (see
#' [phenotype_counts()] and [run_phewas()]). This avoids materializing a dense
#' units x phecodes matrix.
#'
#' @param phecode_assignments A tibble from [map_phecodes()].
#' @param min_code_count Minimum number of contributing diagnosis records for a
#'   unit to be a case (default `2`, the PheWAS rule of two).
#' @param apply_exclusions If `TRUE` (default), units with `0 < n_codes <
#'   min_code_count` are marked `"exclude"`; if `FALSE` they fall back to
#'   controls.
#' @return A tibble (`pheno_matrix`) keyed by the same CLIF identifier as
#'   `phecode_assignments` (`patient_id` or `hospitalization_id`), plus
#'   `phecode`, `phecode_string`, `category`, `n_codes`, `status` (factor with
#'   levels `case`, `exclude`).
#' @export
build_phenotypes <- function(phecode_assignments,
                             min_code_count = 2,
                             apply_exclusions = TRUE) {
  require_columns(phecode_assignments, c("phecode", "n_codes"))
  key_of(phecode_assignments)  # validates a CLIF key is present
  if (min_code_count < 1) {
    cli::cli_abort("{.arg min_code_count} must be >= 1.")
  }

  pheno <- phecode_assignments |>
    dplyr::mutate(
      status = dplyr::case_when(
        .data$n_codes >= min_code_count ~ "case",
        apply_exclusions & .data$n_codes > 0 ~ "exclude",
        TRUE ~ NA_character_
      )
    ) |>
    dplyr::filter(!is.na(.data$status)) |>
    dplyr::mutate(status = factor(.data$status, levels = c("case", "exclude")))

  cli::cli_alert_success(
    "Built phenotypes for {dplyr::n_distinct(pheno$phecode)} phecode{?s}: {sum(pheno$status == 'case')} case assignment{?s}, {sum(pheno$status == 'exclude')} exclusion{?s}."
  )
  attr(pheno, "min_code_count") <- min_code_count
  attr(pheno, "unit") <- attr(phecode_assignments, "unit")
  pheno
}

#' Count cases, controls, and exclusions per phecode
#'
#' @param pheno_matrix A tibble from [build_phenotypes()].
#' @param n_total Optional size of the analysis cohort (number of units). When
#'   supplied, control counts are computed as
#'   `n_total - n_cases - n_exclude`.
#' @return A tibble with `phecode`, `phecode_string`, `category`, `n_cases`,
#'   `n_exclude`, and (if `n_total` given) `n_controls`.
#' @export
phenotype_counts <- function(pheno_matrix, n_total = NULL) {
  require_columns(pheno_matrix, c("phecode", "status"))
  label_cols <- intersect(c("phecode_string", "category"), names(pheno_matrix))

  counts <- pheno_matrix |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c("phecode", label_cols)))) |>
    dplyr::summarise(
      n_cases = sum(.data$status == "case"),
      n_exclude = sum(.data$status == "exclude"),
      .groups = "drop"
    )

  if (!is.null(n_total)) {
    counts <- counts |>
      dplyr::mutate(n_controls = n_total - .data$n_cases - .data$n_exclude)
  }
  counts
}
