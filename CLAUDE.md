# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

`clifphewas` is a tidy R package for running **federated Phenome-Wide
Association Studies (PheWAS)** on CLIF (Common Longitudinal ICU data Format)
data. It maps ICD-10-CM diagnoses to phecodes, builds case/control phenotype
matrices, fits one logistic model per phecode against a chosen predictor, and
produces both local outputs and a suppressed aggregate file for central
meta-analysis. The repo root *is* the package root.

## Common commands

```r
devtools::load_all()            # load package for interactive work
devtools::document()            # regenerate NAMESPACE + man/ from roxygen (run after ANY signature/export change)
devtools::test()                # run the full testthat suite
testthat::test_file("tests/testthat/test-run-phewas.R")  # one test file
devtools::check()               # full R CMD check
Rscript data-raw/phecode_map.R  # rebuild bundled phecode data from data-raw/phecodeX_source/
```

```sh
R CMD INSTALL --no-multiarch --no-docs .   # install from source
# run the example site pipeline against the synthetic data:
cp inst/pipeline/config/config.example.json /tmp/run/config/config.json  # then edit
Rscript inst/pipeline/code/00_run_pipeline.R
```

Tests run against a committed fixture (`tests/testthat/fixtures/clif/`, a small
real subset of the synthetic CLIF data), so they need no external dataset. The
full synthetic dataset lives at `~/Research/synthetic_clif/synth_clif_10k`
(27 parquet tables) and is what the example pipeline config points at.

## Architecture (the verb chain)

Data flows one direction, tibble in / tibble out. Each stage is a file in `R/`:

```
read_clif_tables (read.R)      open CLIF parquet/csv lazily via arrow
  -> collect_diagnoses (diagnoses.R)   unify patient_diagnosis + hospital_diagnosis -> dx_long
  -> map_phecodes (map_phecodes.R)     ICD-10-CM -> phecode, then rollup to ancestors
  -> build_phenotypes (phenotypes.R)   rule-of-two case/exclude matrix (SPARSE: controls implicit)
build_cohort + predictor_from_clif + add_predictor (cohort.R)
  -> run_phewas (run_phewas.R)         one glm() per phecode via purrr + broom
  -> correct_pvalues (run_phewas.R)    Bonferroni / FDR
  -> plot_manhattan/plot_volcano (plots.R)
  -> summarise_for_sharing + write_phewas_aggregate (share.R)   the privacy boundary
  -> read_phewas_aggregates + pool_phewas (pool.R)              central metafor meta-analysis
```

Bundled phecodeX reference data is in `data/*.rda` (documented in `R/data.R`,
built by `data-raw/phecode_map.R`).

## Load-bearing invariants — do not break these

- **Dotted vs dot-less codes.** CLIF stores ICD-10-CM dotted (`E11.9`); phecode
  maps store them dot-less (`E119`). `strip_dot()` (utils.R) normalizes, and
  `map_phecodes()` joins on `code_norm`. This is the #1 silent-failure point in
  PheWAS — keep the normalization, and keep the test in
  `test-map-phecodes.R`.
- **No individual-level data leaves a site.** `summarise_for_sharing()` emits
  only per-phecode statistics and counts — never a `patient_id` /
  `hospitalization_id`. Any phecode with
  `n_cases < min_cell` OR `n_controls < min_cell` (default 10), and any
  non-converged model, is suppressed (stats + counts set to `NA`). The
  golden test in `test-share-pool.R` asserts no individual-level columns exist;
  do not weaken it.
- **Color rule.** Discrete/categorical scales use the Okabe-Ito palette
  (`okabe_ito_palette()` / `scale_color_okabe_ito()`); continuous scales use
  viridis (`scale_*_viridis_*`). `palette.colors(9, "Okabe-Ito")` returns 9
  *unnamed* colors with black first — drop black by position, never by name.
- **phecodeX rollup model.** phecodeX has no v1.2-style exclusion ranges.
  Control exclusion comes from (a) the rollup map (children contribute to
  ancestors) and (b) the rule that `0 < n_codes < min_code_count` -> excluded,
  not control. Don't reintroduce exclusion-range logic for phecodeX.
- **CLIF-standard keys.** Tidy objects are keyed on the real CLIF identifier —
  `patient_id` (default, `unit = "patient"`) or `hospitalization_id` — never a
  synthetic `unit_id`. The active key is resolved by `key_of()` (utils.R) via
  column presence (attribute-loss-proof), with the `"unit"` attribute as a
  tiebreaker; `unit_key(unit)` maps a unit to its column name. When adding a
  function that joins/groups on the unit, call `key_of(x)` — do not hard-code a
  key name.
- **Predictor abstraction.** A predictor is any tibble keyed by the cohort's
  CLIF identifier, whether from `predictor_from_clif()` (CLIF schema) or
  hand-built (custom project variable). `run_phewas()`'s `predictor` arg accepts
  a bare column name OR a string (for config-driven pipelines) via
  `resolve_predictor_name()`.

## Conventions

- Tidy design: first argument is data, return a tibble, snake_case, `clif_`/
  `phewas_`/`phecode_` prefixes, tidy-eval for the predictor.
- Call dependencies as `pkg::fun()` (the NAMESPACE has no `importFrom`); add new
  NSE column names to the `utils::globalVariables()` list in
  `clifphewas-package.R` to keep `R CMD check` clean.
- Never hand-edit `NAMESPACE` or `man/*.Rd` — they are generated; run
  `devtools::document()`.
- phecodeX (`version = "X"`) is bundled and default. v1.2 is supported only by
  the caller supplying their own map/rollup/info tables (phewascatalog.org).
- Default analysis unit is **patient** (`build_cohort`/`collect_diagnoses`
  `unit = "patient"`); hospitalization-level is available via `unit =`.
