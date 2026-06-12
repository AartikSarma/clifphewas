# Bundled reference data provenance

## phecodeX (default)

Source: PheWAS/phecodeX GitHub repository, `main` branch
URL: https://github.com/PheWAS/phecodeX
Downloaded: 2026-06-11

Files retrieved into `data-raw/phecodeX_source/`:

| File | Purpose |
|------|---------|
| `phecodeX_R_map.csv` | ICD-9-CM / ICD-10-CM code → phecode mapping (dotted codes) |
| `phecodeX_R_labels.csv` | phecode descriptions, group/category, color, icd10_only flag |
| `phecodeX_R_rollup_map.csv` | phecode hierarchy: child phecode → all ancestor phecodes |
| `phecodeX_R_sex.csv` | sex restriction per phecode (male_only / female_only) |

Citation: Shuey MM, Lee KM, Keaton J, et al. "A systematic comparison of
phecode aggregation methods" / PhecodeX. The phecodeX resource and its
license are described in the upstream repository.

`data-raw/phecode_map.R` reads these files, filters the map to ICD-10-CM,
normalizes ICD codes to dot-less form (the form CLIF stores them dotted, so
the runtime mapper strips dots before joining), and writes the bundled
datasets `phecode_map`, `phecode_info`, `phecode_rollup`, and `phecode_sex`
to `data/` via `usethis::use_data()`.

## phecode v1.2 (optional, not bundled)

phecode v1.2 ICD-10-CM maps and exclusion-range tables are distributed by
phewascatalog.org behind click-through archives and are not redistributed
here. `version = "1.2"` is supported by supplying your own map/exclusion
tables of the documented schema to `map_phecodes()` / `build_phenotypes()`.
