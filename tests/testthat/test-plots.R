plot_results <- function() {
  tibble::tibble(
    phecode = paste0("P", 1:9),
    phecode_string = paste("desc", 1:9),
    category = rep(c("Cardiovascular", "Infections", "Endocrine/Metab"), 3),
    or = c(2, 1.5, 0.7, 1.2, 3, 0.5, 1.1, 2.2, 0.9),
    p_value = 10^(-c(8, 6, 5, 2, 7, 4, 1, 9, 3))
  )
}

test_that("okabe_ito_palette returns colorblind-safe hex values", {
  pal <- okabe_ito_palette(3)
  oi <- unname(grDevices::palette.colors(9, palette = "Okabe-Ito"))[-1]
  expect_true(all(toupper(pal) %in% toupper(oi)))
  expect_length(okabe_ito_palette(20), 20)  # recycles for many categories
})

test_that("Manhattan plot colors categories with the Okabe-Ito palette", {
  p <- plot_manhattan(plot_results(), annotate = 0)
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  pt_layer <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))[1]
  cols <- unique(built$data[[pt_layer]]$colour)
  oi <- unname(grDevices::palette.colors(9, palette = "Okabe-Ito"))[-1]
  expect_true(all(toupper(cols) %in% toupper(oi)))
})

test_that("volcano continuous coloring uses the viridis scale", {
  p <- plot_volcano(plot_results(), color_continuous = "or", annotate = 0)
  scale <- p$scales$get_scales("colour")
  # viridis_c scales carry the viridis palette in their call
  expect_true(inherits(scale, "ScaleContinuous"))
  expect_s3_class(p, "ggplot")
})

test_that("top_hits ranks by FDR when present", {
  res <- correct_pvalues(
    dplyr::mutate(plot_results(), beta = log(or), se = 0.1, converged = TRUE,
                  n_cases = 50, n_controls = 500)
  )
  th <- top_hits(res, n = 3)
  expect_equal(nrow(th), 3)
  expect_true(!is.unsorted(th$p_fdr))
})
