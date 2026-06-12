# =============================================================================
# Draft test script: run clifphewas against a REAL CLIF dataset
# =============================================================================
# A single, standalone script to smoke-test the package end to end on your
# site's CLIF tables. It is deliberately chatty: each step prints diagnostics
# so you can sanity-check the data as it flows through (on a real dataset the
# diagnosis vocabulary is far richer than the synthetic test set, so you should
# see thousands of phecodes, not dozens).
#
# Usage:
#   1. Edit the CONFIG block below.
#   2. Rscript scripts/test_real_clif.R
#
# Nothing here writes anything that leaves your site except the files you
# explicitly choose to in the OUTPUT section (a results CSV and a suppressed
# aggregate). Review them before sharing.
#
# Tip: to verify the mechanics first, point TABLES_PATH at the synthetic
# dataset (~/Research/synthetic_clif/synth_clif_10k) and run as-is.
# =============================================================================

# ---- CONFIG: edit these ------------------------------------------------------

SITE_NAME   <- "UCSF"
TABLES_PATH <- "~/Research/current_clif_db"   # directory of clif_*.{parquet,csv}
FILE_TYPE   <- "parquet"                       # "parquet" or "csv"

# Analysis unit: "patient" (one row per patient, traditional PheWAS) or
# "hospitalization" (one row per encounter).
UNIT <- "hospitalization"

# Case definition: minimum number of phecode-contributing diagnosis records.
MIN_CODE_COUNT <- 2          # PheWAS "rule of two"

# Minimum cases/controls to TEST a phecode, and minimum cell size to SHARE it.
MIN_CASES    <- 20
MIN_CONTROLS <- 20
MIN_CELL     <- 20           # suppression threshold for the shareable aggregate

# Covariates (columns produced by build_cohort(): age, sex_category,
# race_category, ethnicity_category, deceased — or any you join on yourself).
COVARIATES <- c("age", "sex_category")

# Where to write local outputs (stays at your site).
OUTPUT_DIR <- file.path("output", paste0(SITE_NAME, "_test"))

# ---- PREDICTOR: a single table you supply -----------------------------------
#
# Generate one file with exactly two columns:
#   1. the CLIF join key -- `patient_id` (if UNIT == "patient") or
#      `hospitalization_id` (if UNIT == "hospitalization"), as character; and
#   2. your predictor, one row per unit.
#
# read_predictor() validates that contract (key present and correctly
# formatted, exactly one predictor column, one row per unit) and the predictor
# column name is taken from the file -- you do not name it here.
#
# To derive a predictor from a CLIF table instead of a separate file, see
# ?predictor_from_clif; save its output to a file and point PREDICTOR_PATH at it.

PREDICTOR_PATH <- "~/Research/id_phenotype.parquet"   # .parquet or .csv

# =============================================================================
# ---- From here down you should not need to edit -----------------------------
# =============================================================================

t0 <- Sys.time()

if (!requireNamespace("clifphewas", quietly = TRUE)) {
  stop("Package 'clifphewas' is not installed. Install it first, e.g.\n",
       "  R CMD INSTALL .    (from the package root)\n",
       "or devtools::install().")
}
library(clifphewas)
suppressPackageStartupMessages(library(dplyr))

cli::cli_h1("clifphewas test run: {SITE_NAME}")

# --- 0. Config + table availability ------------------------------------------
config <- phewas_config(list(
  site_name   = SITE_NAME,
  tables_path = TABLES_PATH,
  file_type   = FILE_TYPE
))
print(config)

ext <- FILE_TYPE
needed <- c("patient", 
"hospitalization", 
#"patient_diagnosis", 
"hospital_diagnosis")

missing_files <- needed[!file.exists(
  file.path(TABLES_PATH, paste0("clif_", needed, ".", ext))
)]
if (length(missing_files)) {
  cli::cli_alert_warning(
    "Missing expected table file{?s}: {.val {missing_files}}. At least one diagnosis table is required."
  )
}

# --- 1. Ingest + validate diagnoses ------------------------------------------
cli::cli_h2("1. Ingest diagnoses")
tables <- read_clif_tables(config, tables = needed)
dx <- collect_diagnoses(tables, unit = UNIT)
validate_diagnoses(dx)

# --- 2. Map to phecodes (watch the unmapped %) -------------------------------
cli::cli_h2("2. Map to phecodes")
assignments <- map_phecodes(dx)
unmapped <- attr(assignments, "unmapped")
cli::cli_alert_info(
  "{unmapped$n_unique_codes} unique code{?s}; {unmapped$n_unmapped_codes} unmapped ({unmapped$pct_unmapped}%). A high unmapped % suggests non-ICD-10-CM codes or a formatting issue."
)
cli::cli_text("Most frequent phecodes:")
assignments |>
  count(phecode, phecode_string, category, wt = n_codes, name = "records", sort = TRUE) |>
  head(10) |>
  as.data.frame() |>
  print(row.names = FALSE)

# --- 3. Build phenotypes -----------------------------------------------------
cli::cli_h2("3. Build phenotypes")
pheno <- build_phenotypes(assignments, min_code_count = MIN_CODE_COUNT)

# --- 4. Cohort + predictor ---------------------------------------------------
cli::cli_h2("4. Cohort + predictor")
cohort <- build_cohort(tables, unit = UNIT)
cli::cli_text("Cohort columns: {.field {names(cohort)}}")
if ("sex_category" %in% names(cohort)) {
  cli::cli_text("sex_category values: {.val {sort(unique(as.character(cohort$sex_category)))}}")
}

# Read + validate the investigator's predictor table (key + one predictor col).
predictor_tbl <- read_predictor(PREDICTOR_PATH, unit = UNIT)
PRED_NAME <- attr(predictor_tbl, "predictor_name")   # taken from the file

# add_predictor() reports how many units matched on the join key.
cohort <- add_predictor(cohort, predictor_tbl)
if (is.numeric(cohort[[PRED_NAME]])) {
  print(summary(cohort[[PRED_NAME]]))
}

# --- 5. Run the PheWAS -------------------------------------------------------
cli::cli_h2("5. Association scan")
cli::cli_alert_info("Fitting one model per phecode; on a full ICD vocabulary this can take a few minutes.")
results <- run_phewas(
  pheno, cohort,
  predictor    = PRED_NAME,         # string is fine (config-driven)
  covariates   = COVARIATES,
  min_cases    = MIN_CASES,
  min_controls = MIN_CONTROLS,
  sex_table    = phecode_sex_default()
)
results <- correct_pvalues(results)

# --- 6. Inspect top hits -----------------------------------------------------
cli::cli_h2("6. Top hits")
top <- top_hits(results, n = 20)
print(as.data.frame(top), row.names = FALSE)

# --- 7. Save local outputs + a shareable aggregate ---------------------------
cli::cli_h2("7. Outputs")
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

utils::write.csv(results, file.path(OUTPUT_DIR, "phewas_results.csv"), row.names = FALSE)

ok_plot <- tryCatch({
  ggplot2::ggsave(file.path(OUTPUT_DIR, "phewas_manhattan.png"),
                  plot_manhattan(results), width = 12, height = 6, dpi = 150)
  ggplot2::ggsave(file.path(OUTPUT_DIR, "phewas_volcano.png"),
                  plot_volcano(results), width = 8, height = 6, dpi = 150)
  TRUE
}, error = function(e) { cli::cli_alert_warning("Plotting failed: {conditionMessage(e)}"); FALSE })

aggregate <- summarise_for_sharing(results, config = config, min_cell = MIN_CELL)
write_phewas_aggregate(
  aggregate, dir = OUTPUT_DIR, config = config,
  predictor = PRED_NAME, covariates = COVARIATES, format = "parquet"
)

# --- 8. Sanity checks --------------------------------------------------------
cli::cli_h2("8. Sanity checks")
leak_cols <- intersect(c("patient_id", "hospitalization_id", "unit_id"), names(aggregate))
if (length(leak_cols)) {
  cli::cli_alert_danger("Aggregate contains an individual-level column: {.field {leak_cols}}. DO NOT SHARE.")
} else {
  cli::cli_alert_success("Aggregate carries no individual-level identifier - safe to share.")
}
cli::cli_alert_info("Tested {dplyr::n_distinct(results$phecode)} phecode{?s}; {sum(results$significant, na.rm = TRUE)} significant after Bonferroni.")
non_conv <- sum(!results$converged, na.rm = TRUE)
if (non_conv > 0) cli::cli_alert_warning("{non_conv} model{?s} did not converge (check the 'warning' column in phewas_results.csv).")

cli::cli_h1("Done in {round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min")
cli::cli_text("Outputs in {.path {OUTPUT_DIR}}:")
cli::cli_ul(c(
  "phewas_results.csv  (full results, local only)",
  if (ok_plot) "phewas_manhattan.png / phewas_volcano.png",
  glue::glue("{SITE_NAME}_phewas_aggregate.parquet + {SITE_NAME}_phewas_metadata.json  (shareable)")
))
