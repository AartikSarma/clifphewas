# Script 03: Build the analysis cohort and attach the predictor + covariates.
#
# This script shows BOTH ways to supply a predictor:
#   (A) a CLIF-schema variable, derived with predictor_from_clif(); and
#   (B) a custom project variable, built as your own tibble.
# Use whichever fits your study. The downstream contract is identical.
.this <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))[1])
source(file.path(dirname(.this), "_common.R"))

unit <- get_opt("unit", "patient")

# Re-open the CLIF tables needed for the cohort and the predictor.
tables <- read_clif_tables(
  CONFIG,
  tables = c("patient", "hospitalization", "labs")
)

cohort <- build_cohort(tables, unit = unit)

# --- (A) CLIF-schema predictor: peak lactate -------------------------------
peak_lactate <- predictor_from_clif(
  tables, table = "labs", value = lab_value_numeric,
  summarise = "max", filter = lab_category == "lactate",
  unit = unit, name = "peak_lactate"
)
cohort <- add_predictor(cohort, peak_lactate)

# --- (B) Custom project predictor (template) -------------------------------
# A custom predictor is just a tibble keyed by the cohort's CLIF identifier
# (patient_id for unit = "patient"). For example, a study-specific exposure
# flag derived elsewhere:
#
#   my_exposure <- tibble::tibble(patient_id = ..., exposed = ...)
#   cohort <- add_predictor(cohort, my_exposure)
#
# It plugs in exactly like the CLIF-derived predictor above.

saveRDS(cohort, file.path(INTERMEDIATE, "cohort.rds"))
message("[03] Cohort + predictor complete.")
