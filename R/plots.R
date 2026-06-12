#' Discrete Okabe-Ito color scale
#'
#' Project plotting convention: discrete/categorical variables use the
#' colorblind-safe Okabe-Ito palette; continuous variables use viridis. This is
#' the discrete scale used by [plot_manhattan()].
#'
#' @param ... Passed to [ggplot2::discrete_scale()].
#' @param aesthetics Aesthetic(s) to scale (default `"colour"`).
#' @return A ggplot2 scale.
#' @export
scale_color_okabe_ito <- function(..., aesthetics = "colour") {
  ggplot2::discrete_scale(
    aesthetics = aesthetics,
    palette = function(n) okabe_ito_palette(n),
    ...
  )
}

#' @rdname scale_color_okabe_ito
#' @export
scale_fill_okabe_ito <- function(..., aesthetics = "fill") {
  scale_color_okabe_ito(..., aesthetics = aesthetics)
}

#' PheWAS Manhattan plot
#'
#' Plots `-log10(p)` for every tested phecode, ordered and colored by phecode
#' category (Okabe-Ito palette). Horizontal lines mark the Bonferroni and
#' (optionally) nominal significance thresholds. Points above the Bonferroni
#' line can be labeled with their phecode description.
#'
#' @param results A `phewas_results` tibble (ideally after [correct_pvalues()]).
#' @param annotate Number of top phecodes (by p-value) to label, or `0` for
#'   none (default `10`).
#' @param p_col Column of p-values to plot (default `"p_value"`).
#' @param shape_by_direction If `TRUE` (default), points are shaped by effect
#'   direction (OR > 1 vs < 1).
#' @return A ggplot object.
#' @export
plot_manhattan <- function(results, annotate = 10, p_col = "p_value",
                           shape_by_direction = TRUE) {
  require_columns(results, c("phecode", "category", p_col, "or"))
  df <- results |>
    dplyr::filter(!is.na(.data[[p_col]])) |>
    dplyr::mutate(
      category = ifelse(is.na(.data$category), "Unknown", .data$category),
      neglog10p = -log10(.data[[p_col]]),
      direction = ifelse(.data$or >= 1, "OR >= 1", "OR < 1")
    ) |>
    dplyr::arrange(.data$category, .data$phecode) |>
    dplyr::mutate(x_pos = dplyr::row_number())

  n_tests <- nrow(df)
  bonf <- -log10(0.05 / n_tests)

  # Category tick positions at the median x of each category.
  cat_ticks <- df |>
    dplyr::group_by(.data$category) |>
    dplyr::summarise(x_pos = stats::median(.data$x_pos), .groups = "drop")

  aes_point <- if (shape_by_direction) {
    ggplot2::aes(x = .data$x_pos, y = .data$neglog10p,
                 color = .data$category, shape = .data$direction)
  } else {
    ggplot2::aes(x = .data$x_pos, y = .data$neglog10p, color = .data$category)
  }

  p <- ggplot2::ggplot(df, aes_point) +
    ggplot2::geom_hline(yintercept = bonf, linetype = "dashed",
                        color = "grey40") +
    ggplot2::geom_point(size = 2) +
    scale_color_okabe_ito(name = "Category") +
    ggplot2::scale_x_continuous(breaks = cat_ticks$x_pos,
                                labels = cat_ticks$category) +
    ggplot2::labs(
      x = NULL, y = expression(-log[10](italic(p))),
      shape = "Direction",
      caption = glue::glue("Dashed line: Bonferroni threshold (p = 0.05/{n_tests})")
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 60, hjust = 1),
      panel.grid.major.x = ggplot2::element_blank()
    )

  if (annotate > 0 && requireNamespace("ggplot2", quietly = TRUE)) {
    top <- df |> dplyr::slice_min(.data[[p_col]], n = annotate, with_ties = FALSE)
    lab <- if ("phecode_string" %in% names(top)) top$phecode_string else top$phecode
    p <- p + ggplot2::geom_text(
      data = top,
      ggplot2::aes(x = .data$x_pos, y = .data$neglog10p, label = lab),
      vjust = -0.6, size = 3, color = "grey20", inherit.aes = FALSE
    )
  }
  p
}

#' PheWAS volcano plot
#'
#' Plots effect size (`log2(OR)`) against `-log10(p)`. By default points are
#' colored by phecode category (Okabe-Ito). Supplying `color_continuous` colors
#' points by a continuous column using the viridis scale instead.
#'
#' @param results A `phewas_results` tibble.
#' @param p_col Column of p-values to plot (default `"p_value"`).
#' @param color_continuous Optional name of a continuous column to color by
#'   (uses viridis). When `NULL` (default), color is the phecode category
#'   (Okabe-Ito).
#' @param annotate Number of top phecodes to label (default `10`).
#' @return A ggplot object.
#' @export
plot_volcano <- function(results, p_col = "p_value", color_continuous = NULL,
                         annotate = 10) {
  require_columns(results, c("or", p_col))
  df <- results |>
    dplyr::filter(!is.na(.data[[p_col]]), !is.na(.data$or), .data$or > 0) |>
    dplyr::mutate(
      neglog10p = -log10(.data[[p_col]]),
      log2or = log2(.data$or),
      category = ifelse(is.na(.data$category), "Unknown", .data$category)
    )

  if (!is.null(color_continuous)) {
    require_columns(df, color_continuous)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$log2or, y = .data$neglog10p,
                                          color = .data[[color_continuous]])) +
      ggplot2::geom_point(size = 2) +
      ggplot2::scale_color_viridis_c(name = color_continuous)
  } else {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$log2or, y = .data$neglog10p,
                                          color = .data$category)) +
      ggplot2::geom_point(size = 2) +
      scale_color_okabe_ito(name = "Category")
  }

  n_tests <- nrow(df)
  p <- p +
    ggplot2::geom_vline(xintercept = 0, color = "grey60") +
    ggplot2::geom_hline(yintercept = -log10(0.05 / n_tests), linetype = "dashed",
                        color = "grey40") +
    ggplot2::labs(x = expression(log[2](OR)), y = expression(-log[10](italic(p)))) +
    ggplot2::theme_minimal()

  if (annotate > 0) {
    top <- df |> dplyr::slice_min(.data[[p_col]], n = annotate, with_ties = FALSE)
    lab <- if ("phecode_string" %in% names(top)) top$phecode_string else top$phecode
    p <- p + ggplot2::geom_text(
      data = top,
      ggplot2::aes(x = .data$log2or, y = .data$neglog10p, label = lab),
      vjust = -0.6, size = 3, color = "grey20", inherit.aes = FALSE
    )
  }
  p
}

#' Top PheWAS hits as a tidy table
#'
#' @param results A `phewas_results` tibble.
#' @param n Number of rows to return (default `20`).
#' @param by Column to rank by ascending (default `"p_fdr"` if present, else
#'   `"p_value"`).
#' @return A tibble of the top `n` phecodes with key effect columns.
#' @export
top_hits <- function(results, n = 20, by = NULL) {
  if (is.null(by)) by <- if ("p_fdr" %in% names(results)) "p_fdr" else "p_value"
  require_columns(results, by)
  keep <- intersect(
    c("phecode", "phecode_string", "category", "or", "or_lci", "or_uci",
      "p_value", "p_bonferroni", "p_fdr", "n_cases", "n_controls", "converged"),
    names(results)
  )
  results |>
    dplyr::filter(!is.na(.data[[by]])) |>
    dplyr::arrange(.data[[by]]) |>
    dplyr::slice_head(n = n) |>
    dplyr::select(dplyr::all_of(keep))
}
