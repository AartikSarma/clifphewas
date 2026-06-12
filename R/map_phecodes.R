#' Default bundled phecode reference tables
#'
#' Accessors for the phecode reference data shipped with the package. phecodeX
#' (`version = "X"`) is bundled and is the default. phecode v1.2 is supported
#' only by supplying your own tables (see `vignette("clifphewas")`); requesting
#' it here without bundled data raises an informative error.
#'
#' @param version Phecode system version. `"X"` (phecodeX, default).
#' @return A tibble of the requested reference data.
#' @name phecode_defaults
NULL

#' @rdname phecode_defaults
#' @export
phecode_map_default <- function(version = c("X", "1.2")) {
  version <- rlang::arg_match(version)
  check_version_available(version)
  dplyr::filter(clifphewas::phecode_map, version == .env$version)
}

#' @rdname phecode_defaults
#' @export
phecode_info_default <- function(version = c("X", "1.2")) {
  version <- rlang::arg_match(version)
  check_version_available(version)
  dplyr::filter(clifphewas::phecode_info, version == .env$version)
}

#' @rdname phecode_defaults
#' @export
phecode_rollup_default <- function(version = c("X", "1.2")) {
  version <- rlang::arg_match(version)
  check_version_available(version)
  dplyr::filter(clifphewas::phecode_rollup, version == .env$version)
}

#' @rdname phecode_defaults
#' @export
phecode_sex_default <- function(version = c("X", "1.2")) {
  version <- rlang::arg_match(version)
  check_version_available(version)
  dplyr::filter(clifphewas::phecode_sex, version == .env$version)
}

check_version_available <- function(version) {
  if (!version %in% clifphewas::phecode_map$version) {
    cli::cli_abort(c(
      "Phecode version {.val {version}} is not bundled with clifphewas.",
      i = "phecodeX ({.val X}) is bundled. For v1.2, supply your own map, info, and rollup tables to {.fn map_phecodes} and {.fn build_phenotypes}.",
      i = "See {.code vignette(\"clifphewas\")}."
    ))
  }
}

#' Map diagnosis codes to phecodes (with rollup)
#'
#' Joins normalized ICD-10-CM codes to phecodes, then applies the phecodeX
#' rollup so that each contributing diagnosis record also counts toward the
#' ancestor phecodes. The result is a per-unit, per-phecode record count used
#' downstream to define cases and controls.
#'
#' @param dx_long A tibble from [collect_diagnoses()].
#' @param map A phecode map with columns `code_norm` and `phecode`
#'   (default [phecode_map_default()]).
#' @param rollup A rollup map with columns `phecode` and `phecode_ancestor`
#'   (default [phecode_rollup_default()]). Pass `NULL` to skip rollup and count
#'   only the leaf phecode each code maps to.
#' @param info A phecode label table with `phecode`, `description`, `category`
#'   (default [phecode_info_default()]).
#' @param normalize_dots If `TRUE` (default) join on the dot-less `code_norm`
#'   column; if `FALSE` join on the raw dotted `diagnosis_code` (use only when
#'   you supply a dotted `map`).
#' @return A tibble (`phecode_assignments`) keyed by the same CLIF identifier as
#'   `dx_long` (`patient_id` or `hospitalization_id`), plus `phecode`,
#'   `phecode_string`, `category`, `n_codes`. A summary of unmapped codes is
#'   attached as the attribute `"unmapped"`.
#' @export
map_phecodes <- function(dx_long,
                         map = phecode_map_default(),
                         rollup = phecode_rollup_default(),
                         info = phecode_info_default(),
                         normalize_dots = TRUE) {
  require_columns(dx_long, c("diagnosis_code", "code_norm"))
  require_columns(map, c("code_norm", "phecode"))
  key <- key_of(dx_long)

  dx_key <- if (normalize_dots) "code_norm" else "diagnosis_code"
  map_key <- if (normalize_dots) "code_norm" else "code_norm"
  join_by <- stats::setNames(map_key, dx_key)

  mapped <- dx_long |>
    dplyr::select(dplyr::all_of(key), dplyr::all_of(dx_key)) |>
    dplyr::inner_join(map |> dplyr::select(dplyr::all_of(map_key), "phecode"),
                      by = join_by, relationship = "many-to-many")

  # Unmapped-code diagnostics (does not drop silently).
  mapped_codes <- unique(dx_long[[dx_key]][dx_long[[dx_key]] %in% map[[map_key]]])
  all_codes <- unique(dx_long[[dx_key]])
  unmapped_codes <- setdiff(all_codes, mapped_codes)
  unmapped <- tibble::tibble(
    n_unique_codes = length(all_codes),
    n_unmapped_codes = length(unmapped_codes),
    pct_unmapped = round(100 * length(unmapped_codes) / max(length(all_codes), 1), 1)
  )

  if (!is.null(rollup)) {
    require_columns(rollup, c("phecode", "phecode_ancestor"))
    mapped <- mapped |>
      dplyr::inner_join(rollup |> dplyr::select("phecode", "phecode_ancestor"),
                        by = "phecode", relationship = "many-to-many") |>
      dplyr::mutate(phecode = .data$phecode_ancestor) |>
      dplyr::select(-"phecode_ancestor")
  }

  assignments <- mapped |>
    dplyr::count(.data[[key]], .data$phecode, name = "n_codes")

  if (!is.null(info)) {
    require_columns(info, c("phecode", "description", "category"))
    assignments <- assignments |>
      dplyr::left_join(info |> dplyr::select("phecode", "description", "category"),
                       by = "phecode") |>
      dplyr::rename(phecode_string = "description")
  } else {
    assignments$phecode_string <- NA_character_
    assignments$category <- NA_character_
  }

  assignments <- assignments |>
    dplyr::select(dplyr::all_of(key), "phecode", "phecode_string", "category", "n_codes")

  cli::cli_alert_success(
    "Mapped to {dplyr::n_distinct(assignments$phecode)} phecode{?s}; {unmapped$pct_unmapped}% of unique codes unmapped."
  )
  attr(assignments, "unmapped") <- unmapped
  attr(assignments, "unit") <- attr(dx_long, "unit")
  assignments
}
