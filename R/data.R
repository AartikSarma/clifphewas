#' phecodeX ICD-10-CM to phecode map
#'
#' Mapping of ICD-10-CM diagnosis codes to phecodeX phenotypes, derived from the
#' upstream phecodeX resource (see `data-raw/SOURCES.md`). ICD codes are stored
#' in dot-less form (`E119`) because CLIF stores them dotted (`E11.9`) and
#' [map_phecodes()] strips the dot before joining.
#'
#' @format A tibble with one row per ICD-10-CM code / phecode pair:
#' \describe{
#'   \item{code_norm}{Dot-less ICD-10-CM code, e.g. `"E119"`.}
#'   \item{vocabulary}{Always `"ICD10CM"`.}
#'   \item{phecode}{phecodeX phenotype identifier, e.g. `"EM_202.2"`.}
#'   \item{version}{Phecode system version, `"X"`.}
#' }
#' @source <https://github.com/PheWAS/phecodeX>
"phecode_map"

#' phecodeX phenotype labels
#'
#' Human-readable descriptions and category groupings for phecodeX phenotypes.
#'
#' @format A tibble with one row per phecode:
#' \describe{
#'   \item{phecode}{phecodeX phenotype identifier.}
#'   \item{description}{Phenotype description, e.g. `"Type 2 diabetes"`.}
#'   \item{category}{Phenotype group, e.g. `"Endocrine/Metab"`.}
#'   \item{icd10_only}{Logical; phecode defined only from ICD-10 codes.}
#'   \item{color}{Upstream category color (hex). Not used by this package's
#'     plotting, which applies the Okabe-Ito palette.}
#'   \item{version}{Phecode system version, `"X"`.}
#' }
#' @source <https://github.com/PheWAS/phecodeX>
"phecode_info"

#' phecodeX rollup (hierarchy) map
#'
#' Each phecode rolls up to itself and to its ancestor phecodes. Used by
#' [map_phecodes()] so that a code mapping to a child phecode also contributes
#' to the counts of its parent phecodes.
#'
#' @format A tibble of child / ancestor edges:
#' \describe{
#'   \item{phecode}{A (possibly child) phecode.}
#'   \item{phecode_ancestor}{An ancestor the phecode rolls up to (includes
#'     itself).}
#'   \item{version}{Phecode system version, `"X"`.}
#' }
#' @source <https://github.com/PheWAS/phecodeX>
"phecode_rollup"

#' phecodeX sex restrictions
#'
#' Flags phecodes that are restricted to one sex (e.g. pregnancy, prostate).
#' Used optionally by [build_phenotypes()] to exclude opposite-sex units.
#'
#' @format A tibble with one row per phecode:
#' \describe{
#'   \item{phecode}{phecodeX phenotype identifier.}
#'   \item{male_only}{Logical; phenotype applies to males only.}
#'   \item{female_only}{Logical; phenotype applies to females only.}
#'   \item{version}{Phecode system version, `"X"`.}
#' }
#' @source <https://github.com/PheWAS/phecodeX>
"phecode_sex"
