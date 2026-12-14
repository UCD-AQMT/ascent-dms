smps_start <- as.POSIXct("2024-01-01", tz = "UTC")
smps_end <- as.POSIXct("2024-01-31", tz = "UTC")

fake_smps_tables <- function() {
  list(
    "common.sites" = dplyr::bind_rows(fake_sites("TestSite", 1L),
                                      fake_sites("Other", 2L)),
    "smps.instrument_settings" = tibble::tibble(
      site_number = c(1L, 1L, 1L, 1L, 1L, 2L, 1L),
      name = c("Dataset Name", "Dataset Name", "Sheath Flow", "Sheath Flow",
               "Sheath Flow", "Sheath Flow", "Impactor"),
      value = c("ds_a", "ds_b", "3.0", "3.0", "4.0", "9.9", "0.071"),
      start_date = as.POSIXct(c("2023-12-01", "2024-01-15", "2023-12-01",
                                "2023-12-20", "2024-01-10", "2023-12-01",
                                "2024-03-01"), tz = "UTC"),
      end_date = as.POSIXct(c("2024-01-15", NA, NA, NA, NA, NA, NA), tz = "UTC")
    ),
    "smps.sample_analysis" = tibble::tibble(
      id = 1:4, site_number = c(1L, 1L, 1L, 2L),
      sample_start = as.POSIXct("2024-01-01 00:00", tz = "UTC") +
        c(0, 3600, 86400 * 40, 0),
      total_conc = c(100, 200, 300, 400)
    ),
    "common.column_mappings" = tibble::tibble(
      table_schema = c("smps", "smps", "smps", "smps", "acsm"),
      table_name = c("sample_analysis", "sample_analysis", "sample_analysis",
                     "sample_analysis", "sample_analysis"),
      db_column_name = c("total_conc", "sample_start", "concentration_json",
                         "raw_concentration_json", "other"),
      file_column_name = c("Total Conc.", "Start Time", "json", "rawjson", "o"),
      column_type = c("double", "timestamp", "json", "json", "text")
    )
  )
}

test_that("smps_settings returns earliest start per name/value, excluding dataset names", {
  local_mock_tables(fake_smps_tables())
  res <- smps_settings("TestSite", smps_start, smps_end, NULL)
  expect_named(res, c("name", "value", "start_date"))
  expect_false("Dataset Name" %in% res$name)
  # the duplicated 3.0 setting collapses to its earliest date
  sheath <- res[res$name == "Sheath Flow", ]
  expect_equal(sheath$value, c("3.0", "4.0"))
  expect_equal(sheath$start_date,
               as.POSIXct(c("2023-12-01", "2024-01-10"), tz = "UTC"))
  # settings that start after end_dt are excluded; other sites are excluded
  expect_false("Impactor" %in% res$name)
  expect_false("9.9" %in% res$value)
})

test_that("smps_data returns site records in range, ordered, with last day included", {
  local_mock_tables(fake_smps_tables())
  res <- smps_data("TestSite", smps_start, as.Date("2024-01-01"), NULL)
  expect_equal(res$id, 1:2)
  expect_true(all(res$site_code == "TestSite"))
  expect_equal(nrow(smps_data("TestSite", smps_start, as.Date("2023-12-31"), NULL)), 0)
  expect_equal(nrow(smps_data("TestSite", smps_start + 1800, as.Date("2024-01-01"), NULL)), 1)
})

test_that("smps_datasets returns dataset names overlapping the range", {
  local_mock_tables(fake_smps_tables())
  res <- smps_datasets("TestSite", smps_start, smps_end, NULL)
  expect_named(res, c("value", "dataset_start", "dataset_end", "ds_site_number"))
  expect_setequal(res$value, c("ds_a", "ds_b"))
  # ds_a ended before the range starts, so only the open-ended ds_b remains
  later <- smps_datasets("TestSite", as.POSIXct("2024-02-01", tz = "UTC"),
                         as.POSIXct("2024-02-10", tz = "UTC"), NULL)
  expect_equal(later$value, "ds_b")
})

test_that("smps_columns returns smps mappings without the json blob columns", {
  local_mock_tables(fake_smps_tables())
  res <- smps_columns(NULL)
  expect_named(res, c("file_column_name", "db_column_name", "column_type"))
  expect_setequal(res$db_column_name, c("total_conc", "sample_start"))
})

test_that("smps_metadata includes the level's field descriptions and settings", {
  local_mock_tables(fake_smps_tables())
  for (lvl in c("1a", "1b", "2", "2N")) {
    out <- smps_metadata("TestSite", smps_start, smps_end, level = lvl, con = NULL)
    expect_match(out, "TSI Scanning Mobility Particle Sizer", fixed = TRUE)
    expect_match(out, "transmission efficiency", fixed = TRUE)
    expect_match(out, "Field Descriptions", fixed = TRUE)
    expect_match(out, "Instrument metadata", fixed = TRUE)
  }
})

test_that("smps_metadata keeps the last setting before the range and those during it", {
  local_mock_tables(fake_smps_tables())
  # range starts 2024-01-05: 3.0 (from 2023-12-01) was in effect before, 4.0
  # starts during the range
  out <- smps_metadata("TestSite", as.POSIXct("2024-01-05", tz = "UTC"),
                       smps_end, level = "1a", con = NULL)
  expect_match(out, "Sheath Flow: 3.0    2023-12-01", fixed = TRUE)
  expect_match(out, "Sheath Flow: 4.0    2024-01-10", fixed = TRUE)
  # a range starting after the 4.0 change reports only the most recent prior value
  out2 <- smps_metadata("TestSite", as.POSIXct("2024-01-20", tz = "UTC"),
                        smps_end, level = "1a", con = NULL)
  expect_false(grepl("Sheath Flow: 3.0", out2, fixed = TRUE))
  expect_match(out2, "Sheath Flow: 4.0    2024-01-10", fixed = TRUE)
  # settings starting after end_dt never appear
  expect_false(grepl("Impactor: 0.071", out2, fixed = TRUE))
})

test_that("write_atomic_json drops NA and returns NA for non-list input", {
  expect_true(is.na(write_atomic_json(c(a = 1, b = 2))))
  x <- list(a = 1.23456, b = NA, c = 3)
  expect_equal(jsonlite::fromJSON(write_atomic_json(x)), list(a = 1.2346, c = 3))
})

test_that("smps_l1b_df flags sheath pressure >5% from hydrostatic nominal (660A)", {
  # fake_sites() has elevation 100 m -> nominal ~99967 Pa
  l1a <- tibble::tibble(
    sample_analysis_id = 1:3,
    site_code = "TestSite",
    sample_datetime_UTC = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:2,
    detector_status = "Normal Scan",
    classifier_errors = "Normal Scan",
    sheath_relative_humidity_percent = units::set_units(10, percent),
    sheath_flow_L_min = units::set_units(4.8, L/min),
    detector_inlet_flow_L_min = units::set_units(0.6, L/min),
    number_concentration_1_cm3 = units::set_units(1000, 1/cm3),
    sheath_pressure_Pa = units::set_units(c(100000, 90000, 110000), Pa)
  )
  testthat::local_mocked_bindings(smps_l1a_df = function(...) l1a, .package = "ascentr")
  local_mock_tables(fake_smps_tables())

  res <- smps_l1b_df("TestSite", smps_start, smps_end, NULL)

  expect_equal(res$flag, c(NA, "660A", "660A"))
  expect_equal(res$qc_outcome, c(1, 3, 3))
  expect_equal(res$comment[2:3],
               rep("660A-Sheath flow pressure >5% outside of nominal pressure", 2))
  expect_true(is.na(res$comment[1]))
})
