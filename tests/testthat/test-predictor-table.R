test_that("validate_predictor accepts a clean key + single predictor column", {
  tbl <- tibble::tibble(hospitalization_id = c("a", "b"), my_label = c(1L, 0L))
  out <- validate_predictor(tbl, unit = "hospitalization")
  expect_s3_class(out, "tbl_df")
  expect_equal(attr(out, "predictor_name"), "my_label")
  expect_type(out$hospitalization_id, "character")
})

test_that("validate_predictor requires exactly one predictor column", {
  two <- tibble::tibble(patient_id = "a", x = 1, y = 2)
  expect_error(validate_predictor(two, unit = "patient"), "exactly one column")

  none <- tibble::tibble(patient_id = "a")
  expect_error(validate_predictor(none, unit = "patient"), "exactly one column")
})

test_that("validate_predictor requires the unit's key column", {
  wrong_key <- tibble::tibble(hospitalization_id = "a", x = 1)
  expect_error(validate_predictor(wrong_key, unit = "patient"), "patient_id")
})

test_that("validate_predictor coerces a non-character key to character", {
  numeric_key <- tibble::tibble(patient_id = c(1, 2, 3), x = c(1, 0, 1))
  expect_message(out <- validate_predictor(numeric_key, unit = "patient"), "character")
  expect_type(out$patient_id, "character")
})

test_that("validate_predictor rejects duplicate and empty keys", {
  dup <- tibble::tibble(patient_id = c("a", "a"), x = c(1, 0))
  expect_error(validate_predictor(dup, unit = "patient"), "duplicate")

  empty <- tibble::tibble(patient_id = c("a", NA), x = c(1, 0))
  expect_error(validate_predictor(empty, unit = "patient"), "missing or empty")
})

test_that("read_predictor reads and validates parquet and csv", {
  dir <- withr::local_tempdir()
  tbl <- tibble::tibble(hospitalization_id = c("h1", "h2", "h3"), label = c(1L, 0L, 1L))

  pq <- file.path(dir, "pred.parquet")
  arrow::write_parquet(tbl, pq)
  out_pq <- read_predictor(pq, unit = "hospitalization")
  expect_equal(attr(out_pq, "predictor_name"), "label")
  expect_equal(nrow(out_pq), 3)

  csv <- file.path(dir, "pred.csv")
  utils::write.csv(tbl, csv, row.names = FALSE)
  out_csv <- read_predictor(csv, unit = "hospitalization")
  expect_equal(attr(out_csv, "predictor_name"), "label")
})

test_that("read_predictor errors on missing file and unsupported type", {
  expect_error(read_predictor("does_not_exist.parquet", unit = "patient"), "not found")
  dir <- withr::local_tempdir()
  bad <- file.path(dir, "pred.txt")
  writeLines("x", bad)
  expect_error(read_predictor(bad, unit = "patient"), "Unsupported")
})
