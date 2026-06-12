# CLIF PheWAS site pipeline

A runnable template for running a Phenome-Wide Association Study at a CLIF
consortium site with the `clifphewas` package. Copy this `pipeline/` directory
into your project, point it at your CLIF tables, and run it.

## Quick start

1. Install `clifphewas` (and its dependencies).
2. Copy the config and edit it for your site:

   ```sh
   cp config/config.example.json config/config.json
   # edit config/config.json: site_name, tables_path, file_type, and the
   # analysis block (predictor, covariates, thresholds)
   ```

3. Run the whole pipeline:

   ```sh
   Rscript code/00_run_pipeline.R
   ```

## What each script does

| Script | Purpose | Reads | Writes |
|--------|---------|-------|--------|
| `00_run_pipeline.R` | Runs 01–06 in order, each as a clean subprocess | — | — |
| `01_ingest.R` | Read CLIF tables, collect + validate diagnoses | CLIF tables | `dx_long.rds` |
| `02_phenotypes.R` | Map to phecodes, build case/control matrix | `dx_long.rds` | `pheno_matrix.rds` |
| `03_predictor.R` | Build cohort, attach predictor + covariates | CLIF tables | `cohort.rds` |
| `04_associations.R` | Per-phecode regression + multiple-testing correction | matrix, cohort | `phewas_results.{rds,csv}` |
| `05_share.R` | Suppressed aggregate + metadata for central pooling | results | `*_phewas_aggregate.parquet`, `*_phewas_metadata.json` |
| `06_visualize.R` | Manhattan, volcano, top-hits, optional HTML report | results | PNGs, CSV, HTML |

Outputs land in `output/<site_name>_output/` (`intermediate/` for working
files, `final/` for deliverables).

## Choosing a predictor

`03_predictor.R` demonstrates two interchangeable paths:

- **CLIF-schema variable** — derive it with `predictor_from_clif()` (the example
  uses peak lactate from the `labs` table).
- **Custom project variable** — build your own tibble keyed by the cohort's
  CLIF identifier (`patient_id` or `hospitalization_id`) and attach it with
  `add_predictor()`.

Both produce the same cohort contract, so the rest of the pipeline is unchanged.
Set `analysis.predictor_name` in the config to the resulting column name.

## What gets shared

Only the files written by `05_share.R` leave the site. They contain per-phecode
effect estimates, standard errors, and counts — **never** individual-level
rows — and any phecode with fewer than `min_cell` cases or controls is
suppressed. The central analyst pools sites with `read_phewas_aggregates()` and
`pool_phewas()`.
