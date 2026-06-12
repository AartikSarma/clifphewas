# Path to the committed CLIF fixture (a small real subset of the synthetic
# CLIF dataset) and a config pointing at it.
fixture_dir <- function() {
  testthat::test_path("fixtures", "clif")
}

fixture_config <- function() {
  phewas_config(list(
    site_name = "fixture",
    tables_path = fixture_dir(),
    file_type = "parquet"
  ))
}

fixture_tables <- function(tables = c("patient", "hospitalization",
                                      "patient_diagnosis", "hospital_diagnosis",
                                      "labs")) {
  read_clif_tables(fixture_config(), tables = tables)
}
