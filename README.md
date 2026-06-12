# clifphewas

> Federated Phenome-Wide Association Studies (PheWAS) on CLIF ICU data, the tidy way.

`clifphewas` runs a PheWAS on data formatted to the
[CLIF](https://clif-icu.com) specification. It maps ICD-10-CM diagnoses to
[phecodes](https://github.com/PheWAS/phecodeX), builds case/control phenotype
matrices, fits one association model per phecode against a predictor of your
choosing, and produces interpretable outputs — Manhattan and volcano plots,
ranked hit tables, and a meta-analysis-ready aggregate.

It is built for the CLIF **federated** model: individual-level data never leaves
a site. Each site runs the analysis locally and shares only a *suppressed
aggregate* of per-phecode statistics, which a central analyst pools by
meta-analysis.

## Install

```r
# install.packages("devtools")
devtools::install_github("AartikSarma/clifphewas")
```

## Quick example

```r
library(clifphewas)

config <- phewas_config(list(
  site_name = "my_site",
  tables_path = "/path/to/clif_tables",
  file_type = "parquet"
))

tables <- read_clif_tables(
  config,
  tables = c("patient", "hospitalization",
             "patient_diagnosis", "hospital_diagnosis", "labs")
)

# Phenotypes: ICD-10-CM -> phecodes -> case/control matrix
dx    <- collect_diagnoses(tables, unit = "patient")
pheno <- build_phenotypes(map_phecodes(dx), min_code_count = 2)

# Predictor: a CLIF schema variable (peak lactate) — or any custom tibble
cohort <- build_cohort(tables, unit = "patient")
peak_lactate <- predictor_from_clif(
  tables, table = "labs", value = lab_value_numeric,
  summarise = "max", filter = lab_category == "lactate", name = "peak_lactate"
)
cohort <- add_predictor(cohort, peak_lactate)

# Scan + correct + visualize
results <- run_phewas(pheno, cohort, predictor = peak_lactate,
                      covariates = c("age", "sex_category")) |>
  correct_pvalues()

plot_manhattan(results)
top_hits(results)
```

## Federated workflow

```r
# At each site: write the suppressed aggregate (no individual-level data leaves)
agg <- summarise_for_sharing(results, config = config, min_cell = 10)
write_phewas_aggregate(agg, dir = "output", config = config)

# At the center: pool the sites
aggregates <- read_phewas_aggregates(c("site_A_phewas_aggregate.parquet",
                                        "site_B_phewas_aggregate.parquet"))
pooled <- pool_phewas(aggregates, method = "REML")
```

A single-file example and a ready-to-run multi-step site pipeline ship with the
package:

```r
system.file("examples/phewas_example.R", package = "clifphewas")  # end-to-end example
system.file("pipeline", package = "clifphewas")                   # federated site pipeline
```

Copy either into your project, edit the config block, and run.

## Design notes

- **Tidy throughout** — first-argument-is-data verbs, tibble in / tibble out,
  tidy-eval predictors.
- **Predictors are pluggable** — a CLIF schema variable (`predictor_from_clif()`)
  and a custom project variable share one contract.
- **phecodeX by default** — bundled and ICD-10-CM-native; phecode v1.2 supported
  by supplying your own map.
- **Privacy by construction** — small-cell suppression and aggregate-only
  sharing; pooling is plain inverse-variance meta-analysis ([metafor](https://wviechtb.github.io/metafor/)).

See `vignette("clifphewas")` and `vignette("federated-site-pipeline")`.

## License

Apache License 2.0. Bundled phecodeX reference data is from the
[phecodeX project](https://github.com/PheWAS/phecodeX); see `data-raw/SOURCES.md`.
