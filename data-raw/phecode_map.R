# Build bundled phecodeX reference data from the upstream source CSVs.
#
# Run from the package root with:  Rscript data-raw/phecode_map.R
# (or interactively via devtools::load_all() then source()).
#
# Inputs  (data-raw/phecodeX_source/, see data-raw/SOURCES.md for provenance):
#   phecodeX_R_map.csv         code, vocabulary_id, phecode
#   phecodeX_R_labels.csv      phenotype, description, icd10_only, groupnum, group, color
#   phecodeX_R_rollup_map.csv  code, phecode_unrolled
#   phecodeX_R_sex.csv         phecode, male_only, female_only
#
# Outputs (data/*.rda, lazy-loaded):
#   phecode_map      code_norm, vocabulary, phecode, version
#   phecode_info     phecode, description, category, icd10_only, color
#   phecode_rollup   phecode, phecode_ancestor
#   phecode_sex      phecode, male_only, female_only

library(dplyr)
library(readr)

source_dir <- "data-raw/phecodeX_source"

# Strip the dot from an ICD code so dotted CLIF codes (E11.9) and dot-less
# reference codes (E119) join. This is the load-bearing normalization.
strip_dot <- function(code) gsub(".", "", code, fixed = TRUE)

raw_map <- read_csv(file.path(source_dir, "phecodeX_R_map.csv"),
                    col_types = cols(.default = col_character()))

phecode_map <- raw_map |>
  filter(vocabulary_id == "ICD10CM") |>
  transmute(
    code_norm  = strip_dot(code),
    vocabulary = "ICD10CM",
    phecode    = phecode,
    version    = "X"
  ) |>
  distinct()

raw_labels <- read_csv(file.path(source_dir, "phecodeX_R_labels.csv"),
                       col_types = cols(
                         phenotype = col_character(),
                         description = col_character(),
                         icd10_only = col_integer(),
                         groupnum = col_integer(),
                         group = col_character(),
                         color = col_character()
                       ))

phecode_info <- raw_labels |>
  transmute(
    phecode     = phenotype,
    description = description,
    category    = group,
    icd10_only  = as.logical(icd10_only),
    color       = color,
    version     = "X"
  ) |>
  distinct()

raw_rollup <- read_csv(file.path(source_dir, "phecodeX_R_rollup_map.csv"),
                       col_types = cols(.default = col_character()))

# Upstream column `phecode_unrolled` is the ancestor a (child) phecode rolls
# up to; a phecode always rolls up to itself. Rename for clarity.
phecode_rollup <- raw_rollup |>
  transmute(phecode = code, phecode_ancestor = phecode_unrolled, version = "X") |>
  distinct()

raw_sex <- read_csv(file.path(source_dir, "phecodeX_R_sex.csv"),
                    col_types = cols(
                      phecode = col_character(),
                      male_only = col_logical(),
                      female_only = col_logical()
                    ))

phecode_sex <- raw_sex |>
  transmute(phecode, male_only, female_only, version = "X") |>
  distinct()

usethis::use_data(
  phecode_map, phecode_info, phecode_rollup, phecode_sex,
  overwrite = TRUE, internal = FALSE
)

cli::cli_alert_success("Built phecode datasets:")
cli::cli_li(c(
  "phecode_map: {nrow(phecode_map)} ICD-10-CM -> phecode rows",
  "phecode_info: {nrow(phecode_info)} phecodes",
  "phecode_rollup: {nrow(phecode_rollup)} child -> ancestor edges",
  "phecode_sex: {nrow(phecode_sex)} sex-restriction rows"
))
