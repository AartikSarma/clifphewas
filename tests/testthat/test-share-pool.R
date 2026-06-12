mock_results <- function() {
  tibble::tibble(
    phecode = c("A_1", "A_2", "A_3"),
    phecode_string = c("d1", "d2", "d3"),
    category = "X",
    term = "pred",
    beta = c(0.5, 0.2, 0.1),
    se = c(0.1, 0.1, 0.1),
    or = exp(c(0.5, 0.2, 0.1)),
    or_lci = exp(c(0.3, 0.0, -0.1)),
    or_uci = exp(c(0.7, 0.4, 0.3)),
    statistic = c(5, 2, 1),
    p_value = c(1e-6, 0.05, 0.3),
    n_total = c(1000, 1000, 1000),
    n_cases = c(200, 5, 200),       # A_2 has too few cases -> suppressed
    n_controls = c(800, 995, 800),
    converged = c(TRUE, TRUE, FALSE), # A_3 not converged -> suppressed
    method = "logistic",
    warning = NA_character_
  )
}

test_that("aggregate never contains individual-level columns", {
  agg <- summarise_for_sharing(mock_results(), site_name = "s1", min_cell = 10)
  expect_false(any(c("unit_id", "patient_id", "hospitalization_id") %in% names(agg)))
})

test_that("small cells and non-converged models are suppressed", {
  agg <- summarise_for_sharing(mock_results(), site_name = "s1", min_cell = 10)
  a2 <- agg[agg$phecode == "A_2", ]
  a3 <- agg[agg$phecode == "A_3", ]
  expect_true(a2$suppressed)
  expect_true(a3$suppressed)
  expect_true(is.na(a2$n_cases))   # exact small count withheld
  expect_true(is.na(a2$beta))
  # the well-powered, converged phecode survives
  a1 <- agg[agg$phecode == "A_1", ]
  expect_false(a1$suppressed)
  expect_equal(a1$n_cases, 200)
})

test_that("write_phewas_aggregate writes data + metadata sidecar", {
  agg <- summarise_for_sharing(mock_results(), site_name = "s1", min_cell = 10)
  dir <- withr::local_tempdir()
  path <- write_phewas_aggregate(agg, dir, predictor = "pred", covariates = "age")
  expect_true(file.exists(path))
  meta <- file.path(dir, "s1_phewas_metadata.json")
  expect_true(file.exists(meta))
  m <- jsonlite::read_json(meta)
  expect_equal(m$site_name, "s1")
  expect_equal(m$min_cell, 10)
  expect_equal(m$predictor, "pred")
})

test_that("pool_phewas combines sites and reports heterogeneity", {
  dir <- withr::local_tempdir()
  agg1 <- summarise_for_sharing(mock_results(), site_name = "s1", min_cell = 10)
  r2 <- mock_results(); r2$beta <- r2$beta * 1.2
  agg2 <- summarise_for_sharing(r2, site_name = "s2", min_cell = 10)
  p1 <- write_phewas_aggregate(agg1, dir)
  p2 <- write_phewas_aggregate(agg2, dir)

  ag <- read_phewas_aggregates(c(p1, p2))
  pooled <- pool_phewas(ag, method = "REML", min_sites = 2)
  expect_true(all(c("beta_pooled", "se_pooled", "or_pooled", "k_sites", "i2") %in% names(pooled)))
  expect_true(all(pooled$k_sites == 2))
  expect_true(all(pooled$i2 >= 0 & pooled$i2 <= 100))
  # suppressed phecodes (A_2, A_3) do not get pooled
  expect_false("A_3" %in% pooled$phecode)
})
