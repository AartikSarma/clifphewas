# Script 04: Run the phenome-wide association scan.
.this <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))[1])
source(file.path(dirname(.this), "_common.R"))

pheno <- readRDS(file.path(INTERMEDIATE, "pheno_matrix.rds"))
cohort <- readRDS(file.path(INTERMEDIATE, "cohort.rds"))

predictor_name <- get_opt("predictor_name", "peak_lactate")
covariates <- get_opt("covariates", c("age", "sex_category"))

results <- run_phewas(
  pheno, cohort,
  predictor = predictor_name,
  covariates = covariates,
  min_cases = get_opt("min_cases", 10),
  min_controls = get_opt("min_controls", 10),
  sex_table = phecode_sex_default()
)
results <- correct_pvalues(results)

saveRDS(results, file.path(INTERMEDIATE, "phewas_results.rds"))
utils::write.csv(results, file.path(FINAL, "phewas_results.csv"), row.names = FALSE)
message("[04] Associations complete.")
