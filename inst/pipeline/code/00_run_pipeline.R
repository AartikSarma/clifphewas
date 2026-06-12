# =============================================================================
# Script 00: Run the full CLIF PheWAS pipeline
# =============================================================================
# Single entry point for running a PheWAS at a CLIF consortium site using the
# clifphewas package. Runs scripts 01-06 in order, each as a clean R
# subprocess so that one script's state cannot leak into the next. If any
# script errors, the pipeline stops and reports which one failed.
#
# Usage (from anywhere — the script locates its own directory):
#   Rscript code/00_run_pipeline.R
#
# Before running:
#   1. Copy config/config.example.json to config/config.json and edit it to
#      point at your site's CLIF tables.
#   2. Ensure the clifphewas package is installed (or use renv::restore()).
# =============================================================================

get_script_path <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) == 1) return(normalizePath(sub("^--file=", "", file_arg)))
  if (!is.null(sys.frames()[[1]]$ofile)) return(normalizePath(sys.frames()[[1]]$ofile))
  stop("Run with: Rscript code/00_run_pipeline.R")
}

script_path <- get_script_path()
code_dir <- dirname(script_path)
repo_root <- normalizePath(file.path(code_dir, ".."))
setwd(repo_root)

message("=============================================================")
message("CLIF PheWAS pipeline runner")
message("Project root: ", repo_root)
message("=============================================================")

# Optional: restore a pinned environment if the project uses renv.
if (file.exists(file.path(repo_root, "renv.lock")) &&
    requireNamespace("renv", quietly = TRUE)) {
  message("\n[00] Restoring renv environment ...")
  renv::restore(prompt = FALSE)
}

pipeline_scripts <- c(
  "01_ingest.R",
  "02_phenotypes.R",
  "03_predictor.R",
  "04_associations.R",
  "05_share.R",
  "06_visualize.R"
)

for (script in pipeline_scripts) {
  path <- file.path(code_dir, script)
  message("\n[00] Running ", script, " ...")
  status <- system2("Rscript", shQuote(path))
  if (status != 0) {
    stop("Pipeline halted: ", script, " exited with status ", status, call. = FALSE)
  }
}

message("\n[00] Pipeline complete. See output/ for results and the shareable ",
        "aggregate.")
