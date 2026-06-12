# Script 01: Ingest CLIF tables and collect diagnoses.
.this <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))[1])
source(file.path(dirname(.this), "_common.R"))

unit <- get_opt("unit", "patient")

tables <- read_clif_tables(
  CONFIG,
  tables = c("patient", "hospitalization", "patient_diagnosis", "hospital_diagnosis")
)
dx <- collect_diagnoses(tables, unit = unit)
validate_diagnoses(dx)

saveRDS(dx, file.path(INTERMEDIATE, "dx_long.rds"))
message("[01] Ingest complete.")
