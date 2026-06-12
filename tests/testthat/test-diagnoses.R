test_that("collect_diagnoses unifies sources onto the chosen unit", {
  tables <- fixture_tables()

  dx_pat <- collect_diagnoses(tables, unit = "patient")
  expect_true(all(c("unit_id", "diagnosis_code", "code_norm", "code_format") %in% names(dx_pat)))
  expect_true(all(dx_pat$code_format == "ICD10CM"))
  # patient-unit ids look like patient ids, not hospitalization ids
  pat <- collect_if_arrow(tables$patient)
  expect_true(all(dx_pat$unit_id %in% pat$patient_id))

  dx_hosp <- collect_diagnoses(tables, unit = "hospitalization")
  hosp <- collect_if_arrow(tables$hospitalization)
  expect_true(all(dx_hosp$unit_id %in% hosp$hospitalization_id))
})

test_that("dot normalization produces dot-less code_norm", {
  tables <- fixture_tables()
  dx <- collect_diagnoses(tables, unit = "patient")
  expect_false(any(grepl(".", dx$code_norm, fixed = TRUE)))
  # at least some source codes were dotted
  expect_true(any(grepl(".", dx$diagnosis_code, fixed = TRUE)))
})

test_that("validate_diagnoses returns input invisibly", {
  tables <- fixture_tables()
  dx <- collect_diagnoses(tables, unit = "patient")
  expect_invisible(validate_diagnoses(dx))
})
