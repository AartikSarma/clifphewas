# Script 05: Build the shareable aggregate for the central repository.
# Only suppressed aggregate statistics leave the site; no individual-level data.
.this <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))[1])
source(file.path(dirname(.this), "_common.R"))

results <- readRDS(file.path(INTERMEDIATE, "phewas_results.rds"))

aggregate <- summarise_for_sharing(
  results, config = CONFIG, min_cell = get_opt("min_cell", 10)
)

write_phewas_aggregate(
  aggregate, dir = FINAL, config = CONFIG,
  predictor = get_opt("predictor_name", "peak_lactate"),
  covariates = get_opt("covariates", c("age", "sex_category")),
  format = "parquet"
)
message("[05] Shareable aggregate written to ", FINAL)
message("     -> contribute the *_phewas_aggregate.parquet and ",
        "*_phewas_metadata.json files to the central repository.")
