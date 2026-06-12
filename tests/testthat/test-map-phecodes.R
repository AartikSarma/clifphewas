test_that("dotted CLIF codes map via dot-less normalization", {
  dx <- tibble::tibble(
    patient_id     = c("p1", "p2", "p3"),
    diagnosis_code = c("E11.9", "I10", "J44.9"),
    code_norm      = strip_dot(c("E11.9", "I10", "J44.9")),
    code_format    = "ICD10CM"
  )
  assignments <- map_phecodes(dx, rollup = NULL)
  # E11.9 -> a type 2 diabetes phecode
  dm <- assignments[assignments$patient_id == "p1", ]
  expect_true(any(grepl("diabetes", tolower(dm$phecode_string))))
})

test_that("unmapped codes are counted, not silently dropped", {
  dx <- tibble::tibble(
    patient_id     = c("p1", "p2"),
    diagnosis_code = c("E11.9", "ZZ999"),
    code_norm      = c("E119", "ZZ999"),
    code_format    = "ICD10CM"
  )
  assignments <- map_phecodes(dx, rollup = NULL)
  um <- attr(assignments, "unmapped")
  expect_equal(um$n_unique_codes, 2)
  expect_equal(um$n_unmapped_codes, 1)
})

test_that("rollup makes child codes contribute to ancestor phecodes", {
  dx <- tibble::tibble(
    patient_id     = "p1",
    diagnosis_code = "E11.9",
    code_norm      = "E119",
    code_format    = "ICD10CM"
  )
  no_roll <- map_phecodes(dx, rollup = NULL)
  with_roll <- map_phecodes(dx)
  # rollup expands to ancestor phecodes, so at least as many phecodes
  expect_gte(dplyr::n_distinct(with_roll$phecode), dplyr::n_distinct(no_roll$phecode))
})
