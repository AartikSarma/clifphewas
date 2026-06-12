test_that("phewas_config tolerates alternate key spellings", {
  c1 <- phewas_config(list(site = "A", data_directory = "/d", filetype = "csv"))
  expect_equal(c1$site_name, "A")
  expect_equal(c1$tables_path, "/d")
  expect_equal(c1$file_type, "csv")

  c2 <- phewas_config(list(site_name = "B", tables_path = "/e", file_type = "PARQUET"))
  expect_equal(c2$file_type, "parquet")
  expect_s3_class(c2, "phewas_config")
})

test_that("phewas_config requires a tables path", {
  expect_error(phewas_config(list(site_name = "A")), "tables path")
})

test_that("phewas_config passes a phewas_config through unchanged", {
  cfg <- fixture_config()
  expect_identical(phewas_config(cfg), cfg)
})
