#' Read and combine site aggregate files
#'
#' Reads one or more site `phewas_aggregate` files (parquet or csv, as written
#' by [write_phewas_aggregate()]) and row-binds them for pooling. Basic schema
#' compatibility is checked.
#'
#' @param paths Character vector of file paths.
#' @return A tibble of all sites' aggregate rows, with a `source_file` column.
#' @export
read_phewas_aggregates <- function(paths) {
  required <- c("phecode", "beta", "se")
  parts <- lapply(paths, function(p) {
    if (!file.exists(p)) cli::cli_abort("Aggregate file not found: {.path {p}}.")
    df <- if (grepl("\\.parquet$", p)) {
      tibble::as_tibble(arrow::read_parquet(p))
    } else {
      tibble::as_tibble(utils::read.csv(p, stringsAsFactors = FALSE))
    }
    require_columns(df, required, basename(p))
    df$source_file <- basename(p)
    df
  })
  out <- dplyr::bind_rows(parts)
  if (!"site_name" %in% names(out)) out$site_name <- out$source_file
  cli::cli_alert_success(
    "Read {length(paths)} site file{?s}: {dplyr::n_distinct(out$site_name)} site{?s}, {dplyr::n_distinct(out$phecode)} phecode{?s}."
  )
  out
}

#' Meta-analyze PheWAS results across sites
#'
#' Pools per-phecode effect estimates across sites using inverse-variance
#' meta-analysis ([metafor::rma()]): fixed-effect (`"FE"`) or random-effects
#' REML (`"REML"`). Only non-suppressed, converged rows with a finite standard
#' error contribute. Because the inputs are already aggregate statistics, the
#' pooling is privacy-preserving.
#'
#' @param aggregates A tibble from [read_phewas_aggregates()] (or row-bound
#'   `phewas_aggregate`s).
#' @param method `"FE"` (fixed-effect, default) or `"REML"` (random-effects).
#' @param min_sites Minimum number of contributing sites to pool a phecode
#'   (default `1`; set higher to require replication).
#' @return A tibble with pooled estimates and heterogeneity per phecode:
#'   `phecode`, `phecode_string`, `category`, `beta_pooled`, `se_pooled`,
#'   `or_pooled`, `ci_lci`, `ci_uci`, `p_pooled`, `k_sites`, `n_cases_total`,
#'   `n_controls_total`, `i2`, `tau2`, `q_p`.
#' @export
pool_phewas <- function(aggregates, method = c("FE", "REML"), min_sites = 1) {
  method <- rlang::arg_match(method)
  require_columns(aggregates, c("phecode", "beta", "se"))

  usable <- aggregates |>
    dplyr::filter(
      !is.na(.data$beta), !is.na(.data$se), is.finite(.data$se), .data$se > 0
    )
  if ("suppressed" %in% names(usable)) {
    usable <- dplyr::filter(usable, !isTRUE_vec(.data$suppressed))
  }

  labels <- aggregates |>
    dplyr::distinct(.data$phecode,
                    dplyr::across(dplyr::any_of(c("phecode_string", "category"))))

  split_ph <- split(usable, usable$phecode)
  rows <- purrr::imap(split_ph, function(d, ph) {
    if (nrow(d) < min_sites) return(NULL)
    fit <- tryCatch(
      metafor::rma(yi = d$beta, sei = d$se, method = method),
      error = function(e) NULL
    )
    if (is.null(fit)) return(NULL)
    tibble::tibble(
      phecode = ph,
      beta_pooled = as.numeric(fit$b),
      se_pooled = fit$se,
      or_pooled = exp(as.numeric(fit$b)),
      ci_lci = exp(fit$ci.lb),
      ci_uci = exp(fit$ci.ub),
      p_pooled = fit$pval,
      k_sites = fit$k,
      n_cases_total = if ("n_cases" %in% names(d)) sum(d$n_cases, na.rm = TRUE) else NA_real_,
      n_controls_total = if ("n_controls" %in% names(d)) sum(d$n_controls, na.rm = TRUE) else NA_real_,
      i2 = if (method == "FE") NA_real_ else fit$I2,
      tau2 = if (method == "FE") NA_real_ else fit$tau2,
      q_p = fit$QEp
    )
  })

  out <- dplyr::bind_rows(rows) |>
    dplyr::left_join(labels, by = "phecode") |>
    dplyr::relocate(dplyr::any_of(c("phecode_string", "category")), .after = "phecode")

  cli::cli_alert_success(
    "Pooled {nrow(out)} phecode{?s} across sites using {method}."
  )
  out
}
