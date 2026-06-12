#' Strip the dot from ICD codes
#'
#' CLIF stores ICD-10-CM codes in dotted form (`E11.9`) while phecode reference
#' maps store them dot-less (`E119`). This removes the dot so the two join.
#'
#' @param code Character vector of ICD codes.
#' @return Character vector with dots removed and whitespace trimmed.
#' @keywords internal
strip_dot <- function(code) {
  trimws(gsub(".", "", code, fixed = TRUE))
}

#' Okabe-Ito qualitative palette, recycled to length `n`
#'
#' Per project convention, discrete/categorical scales use the colorblind-safe
#' Okabe-Ito palette (continuous scales use viridis). The base palette has eight
#' chromatic colors; with more categories the colors are recycled.
#'
#' @param n Number of colors required.
#' @return Character vector of `n` hex colors.
#' @keywords internal
okabe_ito_palette <- function(n) {
  # palette.colors() returns 9 colors with black first; drop black so
  # categories read as color, keeping the 8 chromatic + grey entries.
  base <- unname(grDevices::palette.colors(9, palette = "Okabe-Ito"))[-1]
  if (n <= length(base)) {
    base[seq_len(n)]
  } else {
    rep(base, length.out = n)
  }
}

#' Normalize an ICD code-format string to a canonical token
#'
#' CLIF tables use both `"ICD-10-CM"` and `"ICD10CM"`. Canonicalize to the
#' dot-less, dash-less uppercase token used by the bundled maps.
#'
#' @param format Character vector of code-format labels.
#' @return Character vector of canonical tokens, e.g. `"ICD10CM"`.
#' @keywords internal
canonical_code_format <- function(format) {
  toupper(gsub("[^A-Za-z0-9]", "", format))
}

#' The CLIF key column for an analysis unit
#'
#' Maps an analysis unit to its standard CLIF key column name. PheWAS objects
#' are keyed on the real CLIF identifier (`patient_id` or `hospitalization_id`),
#' not a synthetic name.
#'
#' @param unit `"patient"` or `"hospitalization"`.
#' @return `"patient_id"` or `"hospitalization_id"`.
#' @keywords internal
unit_key <- function(unit) {
  switch(unit,
    patient = "patient_id",
    hospitalization = "hospitalization_id",
    cli::cli_abort("Unknown analysis unit {.val {unit}}; use {.val patient} or {.val hospitalization}.")
  )
}

#' Detect the CLIF key column present on a PheWAS object
#'
#' Returns the standard CLIF key column (`patient_id` or `hospitalization_id`)
#' that a tidy PheWAS object is keyed on. Inference is by column presence, so it
#' survives dplyr operations that drop attributes; when both keys are present
#' the object's `"unit"` attribute disambiguates.
#'
#' @param x A tibble produced by the package (dx_long, cohort, pheno_matrix, ...).
#' @return The key column name as a string.
#' @keywords internal
key_of <- function(x) {
  has_pat <- "patient_id" %in% names(x)
  has_hosp <- "hospitalization_id" %in% names(x)
  if (has_pat && has_hosp) {
    unit <- attr(x, "unit")
    if (!is.null(unit)) return(unit_key(unit))
    cli::cli_abort(c(
      "Both {.field patient_id} and {.field hospitalization_id} are present.",
      i = "Cannot infer the analysis-unit key without a {.val unit} attribute."
    ))
  }
  if (has_pat) return("patient_id")
  if (has_hosp) return("hospitalization_id")
  cli::cli_abort("No {.field patient_id} or {.field hospitalization_id} column found.")
}

#' Abort if required columns are missing from a data frame
#' @keywords internal
require_columns <- function(data, columns, arg = deparse(substitute(data))) {
  missing <- setdiff(columns, names(data))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "{.arg {arg}} is missing required column{?s}: {.field {missing}}.",
      i = "Found columns: {.field {names(data)}}."
    ))
  }
  invisible(data)
}

#' Collect an Arrow object to a tibble, passing tibbles through unchanged
#' @keywords internal
collect_if_arrow <- function(x) {
  if (inherits(x, c("ArrowObject", "arrow_dplyr_query", "Dataset", "Table",
                     "RecordBatchReader"))) {
    tibble::as_tibble(dplyr::collect(x))
  } else {
    tibble::as_tibble(x)
  }
}
