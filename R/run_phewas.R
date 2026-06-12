#' Run a phenome-wide association scan
#'
#' Fits one association model per phecode: `outcome ~ predictor + covariates`,
#' where `outcome` is case (1) vs control (0) for that phecode. Excluded units
#' (see [build_phenotypes()]) are dropped per phecode. Phecodes with fewer than
#' `min_cases` cases or `min_controls` controls are skipped. Model fitting is
#' wrapped so that non-convergence or fitting warnings are recorded per phecode
#' rather than aborting the whole scan.
#'
#' @param pheno_matrix A tibble from [build_phenotypes()].
#' @param cohort A cohort with the predictor attached via [add_predictor()].
#' @param predictor Bare name of the predictor column in `cohort`.
#' @param covariates Character vector of covariate column names in `cohort`
#'   (e.g. `c("age", "sex_category")`).
#' @param min_cases,min_controls Minimum case/control counts to test a phecode
#'   (default `10` each).
#' @param family A GLM family (default [stats::binomial()] for logistic
#'   regression).
#' @param sex_table Optional sex-restriction table (e.g. [phecode_sex_default()])
#'   with `phecode`, `male_only`, `female_only`. When supplied alongside
#'   `sex_col`, sex-restricted phecodes are analyzed only within the relevant
#'   sex.
#' @param sex_col Name of the cohort column holding sex (default
#'   `"sex_category"`); values are matched case-insensitively on a leading
#'   "m"/"f".
#' @return A tibble (`phewas_results`), one row per predictor term per tested
#'   phecode: `phecode`, `phecode_string`, `category`, `term`, `beta`, `se`,
#'   `or`, `or_lci`, `or_uci`, `statistic`, `p_value`, `n_total`, `n_cases`,
#'   `n_controls`, `converged`, `method`, `warning`.
#' @export
run_phewas <- function(pheno_matrix, cohort, predictor, covariates = NULL,
                       min_cases = 10, min_controls = 10,
                       family = stats::binomial(),
                       sex_table = NULL, sex_col = "sex_category") {
  key <- key_of(cohort)
  pred_name <- resolve_predictor_name(rlang::enquo(predictor), cohort)
  require_columns(cohort, c(key, pred_name))
  if (length(covariates)) require_columns(cohort, covariates)

  labels <- pheno_matrix |>
    dplyr::distinct(.data$phecode, .data$phecode_string, .data$category)
  phecodes <- unique(pheno_matrix$phecode[pheno_matrix$status == "case"])

  restrict_sex <- !is.null(sex_table) && sex_col %in% names(cohort)
  if (restrict_sex) {
    sex_norm <- tolower(substr(as.character(cohort[[sex_col]]), 1, 1))
  }

  rhs <- paste(c(pred_name, covariates), collapse = " + ")
  form <- stats::as.formula(paste("outcome ~", rhs))
  model_cols <- c(pred_name, covariates)

  n_skipped <- 0L
  prog_env <- environment()
  cli::cli_progress_bar("Fitting phecodes", total = length(phecodes), .envir = prog_env)

  results <- purrr::map(phecodes, function(ph) {
    cli::cli_progress_update(.envir = prog_env)
    df <- assemble_one_phecode(pheno_matrix, cohort, ph, key = key)

    if (restrict_sex) {
      sr <- sex_table[sex_table$phecode == ph, , drop = FALSE]
      if (nrow(sr) == 1) {
        keep <- rep(TRUE, nrow(df))
        df_sex <- tolower(substr(as.character(df[[sex_col]]), 1, 1))
        if (isTRUE(sr$male_only)) keep <- df_sex == "m"
        if (isTRUE(sr$female_only)) keep <- df_sex == "f"
        df <- df[keep & !is.na(keep), , drop = FALSE]
      }
    }

    df <- df[stats::complete.cases(df[, c("outcome", model_cols)]), , drop = FALSE]
    n_cases <- sum(df$outcome == 1L)
    n_controls <- sum(df$outcome == 0L)
    if (n_cases < min_cases || n_controls < min_controls) {
      n_skipped <<- n_skipped + 1L
      return(NULL)
    }
    fit_phecode(df, form, family, pred_name, ph, n_cases, n_controls)
  })

  cli::cli_progress_done(.envir = prog_env)
  out <- dplyr::bind_rows(results)
  if (nrow(out) == 0) {
    cli::cli_alert_warning("No phecodes met the minimum case/control thresholds.")
    return(out)
  }

  out <- out |>
    dplyr::left_join(labels, by = "phecode") |>
    dplyr::select("phecode", "phecode_string", "category", "term",
                  "beta", "se", "or", "or_lci", "or_uci", "statistic",
                  "p_value", "n_total", "n_cases", "n_controls",
                  "converged", "method", "warning")

  cli::cli_alert_success(
    "Tested {dplyr::n_distinct(out$phecode)} phecode{?s}; skipped {n_skipped} below thresholds."
  )
  structure(out, class = c("phewas_results", class(out)), predictor = pred_name)
}

# Resolve a predictor argument that may be a bare column name or a string
# (e.g. a name read from a config file) to a column name present in `cohort`.
resolve_predictor_name <- function(quo, cohort) {
  expr <- rlang::quo_get_expr(quo)
  if (rlang::is_symbol(expr)) {
    nm <- rlang::as_name(expr)
    if (nm %in% names(cohort)) return(nm)
    val <- tryCatch(rlang::eval_tidy(quo), error = function(e) NULL)
    if (is.character(val) && length(val) == 1) return(val)
    return(nm)
  }
  val <- rlang::eval_tidy(quo)
  if (is.character(val) && length(val) == 1) return(val)
  rlang::as_name(expr)
}

# Fit one phecode's GLM, capturing convergence and warnings.
fit_phecode <- function(df, form, family, pred_name, phecode_id, n_cases, n_controls) {
  warn_msg <- NA_character_
  fit <- withCallingHandlers(
    tryCatch(
      stats::glm(form, data = df, family = family),
      error = function(e) {
        warn_msg <<- paste("error:", conditionMessage(e))
        NULL
      }
    ),
    warning = function(w) {
      warn_msg <<- paste(stats::na.omit(c(warn_msg, conditionMessage(w))), collapse = "; ")
      invokeRestart("muffleWarning")
    }
  )

  base <- tibble::tibble(
    phecode = phecode_id, n_total = nrow(df),
    n_cases = n_cases, n_controls = n_controls,
    method = "logistic", warning = warn_msg
  )

  if (is.null(fit)) {
    return(dplyr::mutate(base, term = pred_name, beta = NA_real_, se = NA_real_,
                         or = NA_real_, or_lci = NA_real_, or_uci = NA_real_,
                         statistic = NA_real_, p_value = NA_real_,
                         converged = FALSE))
  }

  tidied <- broom::tidy(fit)
  pred_terms <- tidied[startsWith(tidied$term, pred_name) & tidied$term != "(Intercept)", , drop = FALSE]
  if (nrow(pred_terms) == 0) pred_terms <- tidied[tidied$term == pred_name, , drop = FALSE]

  pred_terms |>
    dplyr::transmute(
      phecode = phecode_id,
      term = .data$term,
      beta = .data$estimate,
      se = .data$std.error,
      or = exp(.data$estimate),
      or_lci = exp(.data$estimate - stats::qnorm(0.975) * .data$std.error),
      or_uci = exp(.data$estimate + stats::qnorm(0.975) * .data$std.error),
      statistic = .data$statistic,
      p_value = .data$p.value,
      n_total = nrow(df), n_cases = n_cases, n_controls = n_controls,
      converged = isTRUE(fit$converged), method = "logistic",
      warning = warn_msg
    )
}

#' Add multiple-testing corrections
#'
#' Appends Bonferroni and Benjamini-Hochberg (FDR) adjusted p-values and a
#' significance flag. Corrections are computed over the non-missing p-values in
#' `results`.
#'
#' @param results A `phewas_results` tibble from [run_phewas()].
#' @param methods Correction methods to add; any of `"bonferroni"` and `"fdr"`.
#' @param alpha Significance threshold applied to the first requested method to
#'   set the `significant` flag (default `0.05`).
#' @return `results` with `p_bonferroni` and/or `p_fdr` and a logical
#'   `significant` column added.
#' @export
correct_pvalues <- function(results, methods = c("bonferroni", "fdr"),
                            alpha = 0.05) {
  methods <- rlang::arg_match(methods, multiple = TRUE)
  require_columns(results, "p_value")

  if ("bonferroni" %in% methods) {
    results$p_bonferroni <- stats::p.adjust(results$p_value, method = "bonferroni")
  }
  if ("fdr" %in% methods) {
    results$p_fdr <- stats::p.adjust(results$p_value, method = "BH")
  }
  flag_col <- if (methods[[1]] == "bonferroni") "p_bonferroni" else "p_fdr"
  results$significant <- !is.na(results[[flag_col]]) & results[[flag_col]] < alpha

  cli::cli_alert_success(
    "Corrected {sum(!is.na(results$p_value))} p-value{?s}; {sum(results$significant)} significant at {flag_col} < {alpha}."
  )
  results
}
