# Shared setup sourced by each numbered pipeline script.
# Locates the project root, loads the config, and defines the per-site output
# directories. Kept dependency-light so each script can run standalone.

suppressPackageStartupMessages(library(clifphewas))

.find_root <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  here <- if (length(file_arg) == 1) {
    dirname(normalizePath(sub("^--file=", "", file_arg)))
  } else {
    getwd()
  }
  normalizePath(file.path(here, ".."))
}

ROOT <- .find_root()
CONFIG_PATH <- file.path(ROOT, "config", "config.json")
if (!file.exists(CONFIG_PATH)) {
  stop("config/config.json not found. Copy config/config.example.json to ",
       "config/config.json and edit it.", call. = FALSE)
}
CONFIG <- phewas_config(CONFIG_PATH)

get_opt <- function(name, default) {
  val <- CONFIG$analysis[[name]]
  if (is.null(val)) default else val
}

OUT_DIR <- file.path(ROOT, "output", paste0(CONFIG$site_name, "_output"))
INTERMEDIATE <- file.path(OUT_DIR, "intermediate")
FINAL <- file.path(OUT_DIR, "final")
for (d in c(INTERMEDIATE, FINAL)) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}
