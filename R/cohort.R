#' Build an analysis cohort with standard CLIF demographics
#'
#' Produces one row per analysis unit (patient or hospitalization) with the
#' demographic covariates most PheWAS models adjust for: age, sex, race, and
#' ethnicity. The cohort is keyed on the standard CLIF identifier — `patient_id`
#' or `hospitalization_id` — which is the column every other cohort table joins
#' on.
#'
#' @param clif_tables A `clif_tables` list including at least `patient` and
#'   `hospitalization`.
#' @param unit Analysis unit: `"patient"` (default) or `"hospitalization"`.
#' @return A tibble (class `phewas_cohort`) keyed by `patient_id` or
#'   `hospitalization_id`, with `age`, `sex_category`, `race_category`,
#'   `ethnicity_category`, and `deceased`.
#' @export
build_cohort <- function(clif_tables, unit = c("patient", "hospitalization")) {
  unit <- rlang::arg_match(unit)
  key <- unit_key(unit)
  if (is.null(clif_tables[["hospitalization"]])) {
    cli::cli_abort("{.fn build_cohort} needs the {.field hospitalization} table.")
  }
  patient <- if (!is.null(clif_tables[["patient"]])) collect_if_arrow(clif_tables[["patient"]]) else NULL
  hosp <- collect_if_arrow(clif_tables[["hospitalization"]])

  demo_cols <- c("patient_id", "sex_category", "race_category", "ethnicity_category",
                 "death_dttm")
  if (!is.null(patient)) {
    patient <- patient |>
      dplyr::select(dplyr::any_of(demo_cols)) |>
      dplyr::mutate(deceased = if ("death_dttm" %in% names(patient)) !is.na(.data$death_dttm) else NA)
    if ("death_dttm" %in% names(patient)) patient <- dplyr::select(patient, -"death_dttm")
  }

  if (unit == "hospitalization") {
    cohort <- hosp |>
      dplyr::transmute(
        hospitalization_id = .data$hospitalization_id,
        patient_id = .data$patient_id,
        age = if ("age_at_admission" %in% names(hosp)) as.numeric(.data$age_at_admission) else NA_real_
      )
    if (!is.null(patient)) cohort <- dplyr::left_join(cohort, patient, by = "patient_id")
    cohort <- dplyr::select(cohort, -"patient_id")
  } else {
    # Patient-level: age at the patient's first admission.
    cohort <- hosp |>
      dplyr::group_by(.data$patient_id) |>
      dplyr::summarise(
        age = if ("age_at_admission" %in% names(hosp)) {
          as.numeric(.data$age_at_admission[which.min(.data$admission_dttm)])
        } else {
          NA_real_
        },
        .groups = "drop"
      )
    if (!is.null(patient)) {
      cohort <- dplyr::left_join(cohort, patient, by = "patient_id")
    }
  }

  cohort <- dplyr::distinct(cohort, .data[[key]], .keep_all = TRUE)
  cli::cli_alert_success("Built cohort of {nrow(cohort)} {unit}{?s}.")
  structure(cohort, class = c("phewas_cohort", class(cohort)), unit = unit)
}

#' Derive a predictor (or covariate) from a CLIF table
#'
#' Convenience extractor for the common case where the predictor is a CLIF
#' schema variable: filter a CLIF table, then summarize a value column to one
#' value per analysis unit. The result plugs into [add_predictor()] exactly like
#' a custom user-built tibble, so CLIF-derived and project-derived predictors
#' share one downstream contract.
#'
#' @param clif_tables A `clif_tables` list.
#' @param table CLIF table name (without `clif_` prefix), e.g. `"labs"`.
#' @param value Bare column name to summarize, e.g. `lab_value_numeric`. Ignored
#'   when `summarise = "any"`.
#' @param summarise One of `"max"`, `"min"`, `"mean"`, `"median"`, `"sum"`,
#'   `"first"`, `"last"`, `"any"`. `"any"` yields a logical "did this unit have
#'   any (filtered) record" indicator.
#' @param filter Optional filtering expression evaluated in the table, e.g.
#'   `lab_category == "lactate"`.
#' @param unit Analysis unit: `"patient"` or `"hospitalization"`.
#' @param name Name for the resulting predictor column (default `"predictor"`).
#' @return A tibble keyed by the CLIF identifier for `unit` (`patient_id` or
#'   `hospitalization_id`) with one column named `name`.
#' @export
#' @examples
#' \dontrun{
#' peak_lactate <- predictor_from_clif(
#'   tables, table = "labs", value = lab_value_numeric,
#'   summarise = "max", filter = lab_category == "lactate", name = "peak_lactate"
#' )
#' }
predictor_from_clif <- function(clif_tables, table, value,
                                summarise = c("max", "min", "mean", "median",
                                              "sum", "first", "last", "any"),
                                filter = NULL, unit = c("patient", "hospitalization"),
                                name = "predictor") {
  summarise <- rlang::arg_match(summarise)
  unit <- rlang::arg_match(unit)
  key <- unit_key(unit)
  value <- rlang::enquo(value)
  filter <- rlang::enquo(filter)

  if (is.null(clif_tables[[table]])) {
    cli::cli_abort("Table {.val {table}} is not in the provided {.cls clif_tables}.")
  }
  dat <- collect_if_arrow(clif_tables[[table]])

  if (!rlang::quo_is_null(filter)) {
    dat <- dplyr::filter(dat, !!filter)
  }

  # Resolve the CLIF key column, mapping hospitalization -> patient if needed.
  if (unit == "hospitalization") {
    require_columns(dat, "hospitalization_id", table)
  } else {
    if ("patient_id" %in% names(dat)) {
      # already keyed by patient
    } else if ("hospitalization_id" %in% names(dat)) {
      if (is.null(clif_tables[["hospitalization"]])) {
        cli::cli_abort("Patient-level predictor from {.val {table}} needs the {.field hospitalization} table to map hospitalizations to patients.")
      }
      lookup <- collect_if_arrow(clif_tables[["hospitalization"]]) |>
        dplyr::select("hospitalization_id", "patient_id")
      dat <- dplyr::left_join(dat, lookup, by = "hospitalization_id")
    } else {
      cli::cli_abort("Table {.val {table}} has neither {.field patient_id} nor {.field hospitalization_id}.")
    }
  }

  if (summarise == "any") {
    out <- dat |>
      dplyr::filter(!is.na(.data[[key]])) |>
      dplyr::distinct(.data[[key]]) |>
      dplyr::mutate(!!name := TRUE)
  } else {
    fun <- switch(summarise,
      max = function(x) suppressWarnings(max(x, na.rm = TRUE)),
      min = function(x) suppressWarnings(min(x, na.rm = TRUE)),
      mean = function(x) mean(x, na.rm = TRUE),
      median = function(x) stats::median(x, na.rm = TRUE),
      sum = function(x) sum(x, na.rm = TRUE),
      first = function(x) x[which(!is.na(x))[1]],
      last = function(x) {
        idx <- which(!is.na(x))
        if (length(idx)) x[idx[length(idx)]] else NA
      }
    )
    out <- dat |>
      dplyr::filter(!is.na(.data[[key]])) |>
      dplyr::group_by(.data[[key]]) |>
      dplyr::summarise(!!name := fun(!!value), .groups = "drop") |>
      dplyr::mutate(dplyr::across(dplyr::all_of(name), ~ ifelse(is.finite(.x), .x, NA_real_)))
  }
  structure(out, unit = unit)
}

#' Attach a predictor to a cohort
#'
#' Left-joins a predictor tibble (keyed by the cohort's CLIF identifier,
#' `patient_id` or `hospitalization_id`) onto a cohort. The predictor tibble may
#' come from [predictor_from_clif()] (a CLIF-schema variable) or be any
#' user-built tibble (a custom project variable); the contract is identical.
#'
#' @param cohort A cohort tibble (see [build_cohort()]).
#' @param predictor_tbl A tibble keyed by the cohort's CLIF identifier with one
#'   or more predictor columns.
#' @param by Join key. Defaults to the cohort's CLIF identifier
#'   (`patient_id` or `hospitalization_id`).
#' @return The cohort with the predictor column(s) joined on; the added column
#'   names are recorded in the `"predictors"` attribute.
#' @export
add_predictor <- function(cohort, predictor_tbl, by = NULL) {
  if (is.null(by)) by <- key_of(cohort)
  require_columns(cohort, by)
  require_columns(predictor_tbl, by)
  added <- setdiff(names(predictor_tbl), by)
  out <- dplyr::left_join(cohort, predictor_tbl, by = by)
  report_match_rate(out, added, "Predictor", by)
  attr(out, "predictors") <- union(attr(cohort, "predictors"), added)
  attr(out, "unit") <- attr(cohort, "unit")
  class(out) <- class(cohort)
  out
}

# Report how many cohort units actually received a joined value, so a silent
# key mismatch (0% matched) surfaces at the join rather than far downstream.
report_match_rate <- function(joined, added, what, by) {
  if (length(added) == 0) return(invisible())
  has_value <- Reduce(`|`, lapply(added, function(col) !is.na(joined[[col]])))
  matched <- sum(has_value)
  n <- nrow(joined)
  pct <- if (n > 0) round(100 * matched / n) else 0
  if (matched == 0) {
    cli::cli_alert_warning("{what} attached to 0/{n} units after joining on {.field {by}}.")
    cli::cli_alert_info("The key matched by name but no values lined up - check the {.field {by}} types/values on both sides.")
  } else {
    cli::cli_alert_info("{what} attached to {matched}/{n} unit{?s} ({pct}%).")
  }
  invisible()
}

#' Attach additional covariates to a cohort
#'
#' Left-joins a covariate tibble (keyed by the cohort's CLIF identifier).
#' Covariates already produced by [build_cohort()] (age, sex, race) need no
#' join — reference them by name in [run_phewas()].
#'
#' @inheritParams add_predictor
#' @param covariate_tbl A tibble keyed by the cohort's CLIF identifier with
#'   covariate columns.
#' @return The cohort with covariates joined on.
#' @export
add_covariates <- function(cohort, covariate_tbl, by = NULL) {
  if (is.null(by)) by <- key_of(cohort)
  require_columns(cohort, by)
  require_columns(covariate_tbl, by)
  added <- setdiff(names(covariate_tbl), by)
  out <- dplyr::left_join(cohort, covariate_tbl, by = by)
  report_match_rate(out, added, "Covariates", by)
  attr(out, "unit") <- attr(cohort, "unit")
  class(out) <- class(cohort)
  out
}

# Internal: build the 0/1 outcome for one phecode over the cohort universe,
# dropping excluded units. Returns the cohort tibble plus an `outcome` column.
# `key` is the shared CLIF identifier column (patient_id or hospitalization_id).
assemble_one_phecode <- function(pheno_matrix, cohort, phecode_id, key = key_of(cohort)) {
  ph <- pheno_matrix[pheno_matrix$phecode == phecode_id, c(key, "status")]
  cases <- ph[[key]][ph$status == "case"]
  excluded <- ph[[key]][ph$status == "exclude"]
  cohort |>
    dplyr::filter(!.data[[key]] %in% excluded) |>
    dplyr::mutate(outcome = as.integer(.data[[key]] %in% cases))
}

#' Assemble model-ready data for a single phecode
#'
#' Builds the case/control modeling frame for one phecode: the cohort minus
#' excluded units, with a 0/1 `outcome`, the chosen predictor, and any
#' covariates. Useful for inspecting or debugging a specific hit; [run_phewas()]
#' performs the equivalent assembly internally for every phecode.
#'
#' @param pheno_matrix A tibble from [build_phenotypes()].
#' @param cohort A cohort with the predictor attached.
#' @param phecode The phecode to assemble (string).
#' @param predictor Bare name of the predictor column in `cohort`.
#' @param covariates Character vector of covariate column names in `cohort`.
#' @return A tibble with the cohort's CLIF identifier, `outcome`, the predictor,
#'   and covariates.
#' @export
assemble_analysis <- function(pheno_matrix, cohort, phecode, predictor,
                              covariates = NULL) {
  key <- key_of(cohort)
  pred_name <- resolve_predictor_name(rlang::enquo(predictor), cohort)
  df <- assemble_one_phecode(pheno_matrix, cohort, phecode, key = key)
  dplyr::select(df, dplyr::all_of(key), "outcome", dplyr::all_of(pred_name),
                dplyr::all_of(covariates))
}
