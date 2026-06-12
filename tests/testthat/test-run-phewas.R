# A small but real end-to-end setup from the fixture.
fixture_phewas <- function(min_cases = 5, min_controls = 5) {
  tables <- fixture_tables()
  dx <- collect_diagnoses(tables, unit = "patient")
  pheno <- build_phenotypes(map_phecodes(dx), min_code_count = 1)
  cohort <- build_cohort(tables, unit = "patient")
  pred <- predictor_from_clif(
    tables, table = "labs", value = lab_value_numeric, summarise = "max",
    filter = lab_category == "lactate", unit = "patient", name = "peak_lactate"
  )
  cohort <- add_predictor(cohort, pred)
  run_phewas(pheno, cohort, predictor = peak_lactate, covariates = "age",
             min_cases = min_cases, min_controls = min_controls)
}

test_that("run_phewas returns the documented result schema", {
  res <- fixture_phewas()
  expect_s3_class(res, "phewas_results")
  expect_true(all(c("phecode", "beta", "se", "or", "or_lci", "or_uci",
                    "p_value", "n_cases", "n_controls", "converged") %in% names(res)))
  # finite ORs for converged fits
  ok <- res[res$converged & !is.na(res$or), ]
  expect_true(all(is.finite(ok$or)))
})

test_that("run_phewas accepts a predictor name as a string (config-driven)", {
  tables <- fixture_tables()
  dx <- collect_diagnoses(tables, unit = "patient")
  pheno <- build_phenotypes(map_phecodes(dx), min_code_count = 1)
  cohort <- build_cohort(tables, unit = "patient")
  pred <- predictor_from_clif(
    tables, table = "labs", value = lab_value_numeric, summarise = "max",
    filter = lab_category == "lactate", unit = "patient", name = "peak_lactate"
  )
  cohort <- add_predictor(cohort, pred)
  pname <- "peak_lactate"
  res <- run_phewas(pheno, cohort, predictor = pname, covariates = "age",
                    min_cases = 5, min_controls = 5)
  expect_true(all(startsWith(res$term, "peak_lactate")))
})

test_that("min_cases / min_controls skip under-powered phecodes", {
  res_lo <- fixture_phewas(min_cases = 5, min_controls = 5)
  res_hi <- fixture_phewas(min_cases = 100, min_controls = 100)
  expect_lte(dplyr::n_distinct(res_hi$phecode), dplyr::n_distinct(res_lo$phecode))
})

test_that("correct_pvalues adds adjusted columns and a significance flag", {
  res <- correct_pvalues(fixture_phewas())
  expect_true(all(c("p_bonferroni", "p_fdr", "significant") %in% names(res)))
  # FDR is never larger than Bonferroni
  ok <- res[!is.na(res$p_value), ]
  expect_true(all(ok$p_fdr <= ok$p_bonferroni + 1e-9))
})
