make_assignments <- function() {
  # p1: 2 diabetes codes (case), p2: 1 (exclude), p3: 0 (implicit control)
  tibble::tibble(
    patient_id     = c("p1", "p2"),
    phecode        = c("EM_202.2", "EM_202.2"),
    phecode_string = "Type 2 diabetes",
    category       = "Endocrine/Metab",
    n_codes        = c(2L, 1L)
  )
}

test_that("rule of two assigns case / exclude correctly", {
  pheno <- build_phenotypes(make_assignments(), min_code_count = 2)
  expect_equal(pheno$status[pheno$patient_id == "p1"], factor("case", levels = c("case", "exclude")))
  expect_equal(pheno$status[pheno$patient_id == "p2"], factor("exclude", levels = c("case", "exclude")))
})

test_that("apply_exclusions = FALSE drops sub-threshold units (they become controls)", {
  pheno <- build_phenotypes(make_assignments(), min_code_count = 2, apply_exclusions = FALSE)
  expect_false("p2" %in% pheno$patient_id)
  expect_true("p1" %in% pheno$patient_id)
})

test_that("phenotype_counts reconciles with the cohort universe", {
  pheno <- build_phenotypes(make_assignments(), min_code_count = 2)
  counts <- phenotype_counts(pheno, n_total = 10)
  expect_equal(counts$n_cases, 1)
  expect_equal(counts$n_exclude, 1)
  expect_equal(counts$n_controls, 10 - 1 - 1)
})
