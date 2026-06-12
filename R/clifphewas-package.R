#' @keywords internal
#' @importFrom rlang :=
"_PACKAGE"

## Tidy-evaluation column names referenced inside dplyr/ggplot2 verbs trip the
## R CMD check "no visible binding" NOTE. Declare them here.
utils::globalVariables(c(
  ".data", ".env",
  "code", "vocabulary_id", "phecode", "phenotype", "description", "icd10_only",
  "groupnum", "group", "color", "phecode_unrolled", "phecode_ancestor",
  "male_only", "female_only", "version", "vocabulary",
  "code_norm", "diagnosis_code", "diagnosis_code_format", "code_format",
  "start_dttm", "source_type", "diagnosis_primary", "poa_present",
  "patient_id", "hospitalization_id", "unit_id", "dttm", "primary", "poa",
  "n_codes", "status", "category", "phecode_string",
  "beta", "se", "or", "or_lci", "or_uci", "statistic", "p_value",
  "n_total", "n_cases", "n_controls", "n_exclude", "converged", "method",
  "warning", "term", "p_bonferroni", "p_fdr", "significant", "suppressed",
  "estimate", "std.error", "conf.low", "conf.high", "p.value",
  "neglog10p", "x_pos", "direction", "sex_category", "race_category",
  "ethnicity_category", "age_at_admission", "admission_dttm", "birth_date",
  "death_dttm", "predictor_value", "beta_pooled", "se_pooled", "i2",
  "model_method", "site_name", "value"
))
