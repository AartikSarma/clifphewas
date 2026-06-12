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
