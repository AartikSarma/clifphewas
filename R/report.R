#' Render a PheWAS report
#'
#' Produces a self-contained report of a PheWAS scan: a Manhattan plot, a
#' volcano plot, and a top-hits table. When `rmarkdown` (and pandoc) are
#' available the report is rendered to a single HTML file; otherwise the
#' components are written to `dir` as PNG/CSV files and the directory path is
#' returned. This keeps the package usable on headless site machines without
#' pandoc.
#'
#' @param results A `phewas_results` tibble (after [correct_pvalues()]).
#' @param dir Output directory (created if needed).
#' @param title Report title.
#' @param top_n Number of top hits to tabulate (default `25`).
#' @return Path to the rendered HTML report, or to `dir` when components are
#'   written individually. Returned invisibly.
#' @export
phewas_report <- function(results, dir = "output",
                          title = "CLIF PheWAS report", top_n = 25) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  manhattan <- plot_manhattan(results)
  volcano <- plot_volcano(results)
  hits <- top_hits(results, n = top_n)

  can_render <- requireNamespace("rmarkdown", quietly = TRUE) &&
    nzchar(Sys.which("pandoc"))

  if (can_render) {
    rmd <- file.path(tempdir(), "clifphewas_report.Rmd")
    writeLines(report_rmd_template(), rmd)
    out_html <- normalizePath(file.path(dir, "phewas_report.html"),
                              mustWork = FALSE)
    rmarkdown::render(
      rmd, output_file = out_html, quiet = TRUE,
      params = list(title = title, results = results, top_n = top_n),
      envir = new.env(parent = globalenv())
    )
    cli::cli_alert_success("Rendered report: {.path {out_html}}.")
    return(invisible(out_html))
  }

  # Fallback: write components individually.
  ggplot2::ggsave(file.path(dir, "phewas_manhattan.png"), manhattan,
                  width = 11, height = 6, dpi = 150)
  ggplot2::ggsave(file.path(dir, "phewas_volcano.png"), volcano,
                  width = 8, height = 6, dpi = 150)
  utils::write.csv(hits, file.path(dir, "phewas_top_hits.csv"), row.names = FALSE)
  cli::cli_alert_info(
    "{.pkg rmarkdown}/pandoc unavailable; wrote plots and top-hits table to {.path {dir}}."
  )
  invisible(dir)
}

report_rmd_template <- function() {
  c(
    "---",
    "params:",
    "  title: 'CLIF PheWAS report'",
    "  results: NULL",
    "  top_n: 25",
    "title: '`r params$title`'",
    "output: html_document",
    "---",
    "",
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk$set(echo = FALSE, warning = FALSE, message = FALSE,",
    "                      fig.width = 11, fig.height = 6)",
    "library(clifphewas)",
    "results <- params$results",
    "```",
    "",
    "## Manhattan plot",
    "",
    "```{r}",
    "plot_manhattan(results)",
    "```",
    "",
    "## Volcano plot",
    "",
    "```{r fig.width=8}",
    "plot_volcano(results)",
    "```",
    "",
    "## Top hits",
    "",
    "```{r}",
    "knitr::kable(top_hits(results, n = params$top_n), digits = 3)",
    "```"
  )
}
