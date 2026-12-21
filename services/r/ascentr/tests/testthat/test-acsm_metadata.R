mdf_fixture <- function() {
  tibble::tibble(export_fieldname = c("a_V", "b_Pa"),
                 export_description = c("Voltage (V)", "Pressure (Pa)"))
}

test_that("acsm_metadata rejects unknown levels", {
  expect_error(acsm_metadata("TestSite", "2024-01-01", "2024-01-02", NULL,
                             level = "9"),
               "level must be one of")
})

test_that("acsm_metadata level 1a/1b uses supplied field descriptions", {
  local_mock_tables(list("common.sites" = fake_sites()))
  for (lvl in c("1a", "1b")) {
    out <- acsm_metadata("TestSite", "2024-01-01", "2024-01-02", NULL,
                         metadata_fields = mdf_fixture(), level = lvl)
    expect_match(out, "ASCENT Site: Test Site", fixed = TRUE)
    expect_match(out, paste0("Level ", lvl), fixed = TRUE)
    expect_match(out, "Field Descriptions\na_V: Voltage (V)\nb_Pa: Pressure (Pa)",
                 fixed = TRUE)
    expect_false(grepl("Data Processing Details", out, fixed = TRUE))
  }
})

test_that("acsm_metadata level 1a/1b computes descriptions when not supplied", {
  local_mock_tables(list("common.sites" = fake_sites()))
  local_mocked_bindings(
    acsm_l1a = function(...) list(mdf = mdf_fixture()),
    acsm_l1b = function(...) list(mdf = mdf_fixture()),
    .package = "ascentr"
  )
  for (lvl in c("1a", "1b")) {
    out <- acsm_metadata("TestSite", "2024-01-01", "2024-01-02", NULL, level = lvl)
    expect_match(out, "a_V: Voltage (V)", fixed = TRUE)
  }
})

test_that("acsm_metadata levels 2, 2N and 3 include processing details", {
  tabs <- list("common.sites" = fake_sites(site_number = 1L, elevation = 0))
  local_mock_tables(tabs)
  for (lvl in c("2", "2N", "3")) {
    out <- acsm_metadata("TestSite", "2024-01-01", "2024-01-02", NULL, level = lvl)
    expect_match(out, "Data Processing Details", fixed = TRUE)
    # elevation 0 -> STP factor from the 25 C trailer temperature only
    expect_match(out, "STP conversion factor for site =  1.084", fixed = TRUE)
    expect_match(out, "Poisson's counting statistics", fixed = TRUE)
    expect_match(out, "Step-wise IE/RIE values", fixed = TRUE)  # site 1 statement
    expect_equal(grepl("Functional Group Prediction Details", out, fixed = TRUE),
                 lvl == "3")
  }
})

test_that("acsm_metadata errors for a site missing from the sites table", {
  local_mock_tables(list("common.sites" = fake_sites()))
  expect_error(acsm_metadata("Nowhere", "2024-01-01", "2024-01-02", NULL,
                             metadata_fields = mdf_fixture(), level = "1a"),
               "not found in sites table")
})
