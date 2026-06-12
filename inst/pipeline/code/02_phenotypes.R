# Script 02: Map diagnoses to phecodes and build the phenotype matrix.
.this <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))[1])
source(file.path(dirname(.this), "_common.R"))

dx <- readRDS(file.path(INTERMEDIATE, "dx_long.rds"))

assignments <- map_phecodes(dx)
pheno <- build_phenotypes(assignments, min_code_count = get_opt("min_code_count", 2))

saveRDS(assignments, file.path(INTERMEDIATE, "phecode_assignments.rds"))
saveRDS(pheno, file.path(INTERMEDIATE, "pheno_matrix.rds"))
message("[02] Phenotypes complete.")
