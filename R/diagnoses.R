#' Collect diagnoses into a tidy long table
#'
#' Unifies the CLIF `patient_diagnosis` and `hospital_diagnosis` tables onto a
#' single analysis unit (patient or hospitalization) and produces the
#' normalized `dx_long` table that downstream phecode mapping consumes.
#'
#' `hospital_diagnosis` carries only `hospitalization_id`; when the analysis
#' unit is the patient, it is rolled up to `patient_id` via the
#' `hospitalization` table.
#'
#' @param clif_tables A `clif_tables` list from [read_clif_tables()].
#' @param sources Which diagnosis tables to use. Any of `"patient_diagnosis"`
#'   and `"hospital_diagnosis"`.
#' @param unit Analysis unit: `"patient"` (default) or `"hospitalization"`.
#' @return A tibble (`dx_long`) keyed by the CLIF identifier for `unit`
#'   (`patient_id` or `hospitalization_id`), plus `diagnosis_code` (dotted, as
#'   stored in CLIF), `code_norm` (dot-less), `code_format`, `dttm`,
#'   `source_type`, `primary`, `poa`. The `unit` is also stored as an attribute.
#' @export
collect_diagnoses <- function(clif_tables,
                              sources = c("patient_diagnosis", "hospital_diagnosis"),
                              unit = c("patient", "hospitalization")) {
  unit <- rlang::arg_match(unit)
  sources <- rlang::arg_match(sources, multiple = TRUE)
  key <- unit_key(unit)

  hosp_lookup <- NULL
  if (unit == "patient") {
    if (is.null(clif_tables[["hospitalization"]])) {
      cli::cli_abort("unit = \"patient\" needs the {.field hospitalization} table to link hospitalizations to patients.")
    }
    hosp_lookup <- clif_tables[["hospitalization"]] |>
      dplyr::select("hospitalization_id", "patient_id") |>
      collect_if_arrow()
  }

  parts <- list()

  if ("patient_diagnosis" %in% sources && !is.null(clif_tables[["patient_diagnosis"]])) {
    pd <- collect_if_arrow(clif_tables[["patient_diagnosis"]])
    require_columns(pd, c("patient_id", "hospitalization_id", "diagnosis_code",
                          "diagnosis_code_format"), "patient_diagnosis")
    pd <- pd |>
      dplyr::transmute(
        !!key := if (unit == "patient") .data$patient_id else .data$hospitalization_id,
        diagnosis_code = .data$diagnosis_code,
        code_format = canonical_code_format(.data$diagnosis_code_format),
        dttm = if ("start_dttm" %in% names(pd)) .data$start_dttm else as.POSIXct(NA),
        source_type = if ("source_type" %in% names(pd)) .data$source_type else NA_character_,
        primary = NA_integer_,
        poa = NA_integer_
      )
    parts$patient_diagnosis <- pd
  }

  if ("hospital_diagnosis" %in% sources && !is.null(clif_tables[["hospital_diagnosis"]])) {
    hd <- collect_if_arrow(clif_tables[["hospital_diagnosis"]])
    require_columns(hd, c("hospitalization_id", "diagnosis_code",
                          "diagnosis_code_format"), "hospital_diagnosis")
    if (unit == "patient") {
      hd <- hd |> dplyr::left_join(hosp_lookup, by = "hospitalization_id")
    }
    hd <- hd |>
      dplyr::transmute(
        !!key := if (unit == "patient") .data$patient_id else .data$hospitalization_id,
        diagnosis_code = .data$diagnosis_code,
        code_format = canonical_code_format(.data$diagnosis_code_format),
        dttm = as.POSIXct(NA),
        source_type = "hospital_diagnosis",
        primary = if ("diagnosis_primary" %in% names(hd)) as.integer(.data$diagnosis_primary) else NA_integer_,
        poa = if ("poa_present" %in% names(hd)) as.integer(.data$poa_present) else NA_integer_
      )
    parts$hospital_diagnosis <- hd
  }

  if (length(parts) == 0) {
    cli::cli_abort("No diagnosis tables available among {.val {sources}}.")
  }

  dx <- dplyr::bind_rows(parts) |>
    dplyr::filter(!is.na(.data[[key]]), !is.na(.data$diagnosis_code)) |>
    dplyr::mutate(code_norm = strip_dot(.data$diagnosis_code), .after = "diagnosis_code")

  cli::cli_alert_success(
    "Collected {nrow(dx)} diagnosis record{?s} for {dplyr::n_distinct(dx[[key]])} {unit}{?s}."
  )
  structure(dx, unit = unit)
}

#' Validate a tidy diagnosis table
#'
#' Reports basic quality signals on a `dx_long` table: code-format mix,
#' presence of dotted codes, and missing units. Intended as a lightweight DQA
#' step before mapping.
#'
#' @param dx_long A tibble from [collect_diagnoses()].
#' @param expected_format Canonical code format expected (default `"ICD10CM"`).
#'   A warning is raised if other formats are present, since the bundled
#'   phecode map covers ICD-10-CM.
#' @return The input `dx_long`, invisibly.
#' @export
validate_diagnoses <- function(dx_long, expected_format = "ICD10CM") {
  require_columns(dx_long, c("diagnosis_code", "code_norm", "code_format"))
  key <- key_of(dx_long)
  fmt <- table(dx_long$code_format)
  cli::cli_h3("Diagnosis validation")
  cli::cli_li("{nrow(dx_long)} records, {dplyr::n_distinct(dx_long[[key]])} {key}s")
  cli::cli_li("Code formats: {paste(names(fmt), fmt, sep = '=', collapse = ', ')}")

  other <- setdiff(names(fmt), expected_format)
  if (length(other) > 0) {
    cli::cli_alert_warning(
      "Non-{expected_format} code format{?s} present ({.val {other}}); these will not map with the bundled phecodeX map."
    )
  }
  n_dotted <- sum(grepl(".", dx_long$diagnosis_code, fixed = TRUE))
  cli::cli_li("{n_dotted} of {nrow(dx_long)} codes are dotted (normalized on mapping)")
  invisible(dx_long)
}
