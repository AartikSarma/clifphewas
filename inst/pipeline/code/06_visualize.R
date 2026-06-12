# Script 06: Visualize results locally (these stay at the site).
.this <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))[1])
source(file.path(dirname(.this), "_common.R"))

results <- readRDS(file.path(INTERMEDIATE, "phewas_results.rds"))

ggplot2::ggsave(file.path(FINAL, "phewas_manhattan.png"),
                plot_manhattan(results), width = 12, height = 6, dpi = 150)
ggplot2::ggsave(file.path(FINAL, "phewas_volcano.png"),
                plot_volcano(results), width = 8, height = 6, dpi = 150)
utils::write.csv(top_hits(results, n = 25),
                 file.path(FINAL, "phewas_top_hits.csv"), row.names = FALSE)

# A combined HTML report if rmarkdown/pandoc are available; otherwise the
# components above are the deliverable.
phewas_report(results, dir = FINAL, title = paste(CONFIG$site_name, "PheWAS"))
message("[06] Visualization complete. See ", FINAL)
