test_that("build_cohort produces one row per unit with demographics", {
  tables <- fixture_tables()
  cohort <- build_cohort(tables, unit = "patient")
  expect_true(all(c("patient_id", "age", "sex_category") %in% names(cohort)))
  expect_false("unit_id" %in% names(cohort))
  expect_equal(anyDuplicated(cohort$patient_id), 0)
})

test_that("CLIF-derived and custom predictors share the same contract", {
  tables <- fixture_tables()
  cohort <- build_cohort(tables, unit = "patient")

  # CLIF-derived predictor
  clif_pred <- predictor_from_clif(
    tables, table = "labs", value = lab_value_numeric, summarise = "max",
    filter = lab_category == "lactate", unit = "patient", name = "x"
  )
  expect_true(all(c("patient_id", "x") %in% names(clif_pred)))

  # Custom predictor built by hand, same keying (real CLIF identifier)
  custom_pred <- tibble::tibble(patient_id = cohort$patient_id,
                                x = stats::runif(nrow(cohort)))

  c1 <- add_predictor(cohort, clif_pred)
  c2 <- add_predictor(cohort, custom_pred)
  # both attach an 'x' column and record it as a predictor
  expect_true("x" %in% names(c1))
  expect_true("x" %in% names(c2))
  expect_true("x" %in% attr(c1, "predictors"))
})

test_that("predictor_from_clif 'any' yields a logical indicator", {
  tables <- fixture_tables()
  pred <- predictor_from_clif(
    tables, table = "labs", value = lab_value_numeric, summarise = "any",
    filter = lab_category == "lactate", unit = "patient", name = "had_lactate"
  )
  expect_type(pred$had_lactate, "logical")
  expect_true(all(pred$had_lactate))
})

test_that("add_predictor warns when no units match the join key", {
  cohort <- structure(
    tibble::tibble(patient_id = as.character(1:10), age = 1:10),
    class = c("phewas_cohort", "tbl_df", "tbl", "data.frame"), unit = "patient"
  )
  # ids that share the column name but no values -> 0 matches
  mismatched <- tibble::tibble(patient_id = as.character(101:110), label = 1L)
  expect_message(add_predictor(cohort, mismatched), "0/10")

  matched <- tibble::tibble(patient_id = as.character(1:10), label = 1L)
  expect_message(add_predictor(cohort, matched), "10/10")
})
