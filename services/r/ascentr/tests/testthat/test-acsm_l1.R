
start <- as.POSIXct("2024-01-01", tz = "UTC")
end <- as.POSIXct("2024-01-02", tz = "UTC")

test_that("acsm_l1a_df joins the acsm tables and renames the id column", {
  local_mock_tables(fake_acsm_l1a_tables(n = 6))
  df <- acsm_l1a_df("TestSite", start, end, NULL)
  expect_equal(nrow(df), 6)
  expect_true(all(c("sample_analysis_id", "site_code", "rie_nh4", "ie_ionspg",
                    "hb") %in% names(df)))
  expect_false("id" %in% names(df))
  expect_equal(df$start_date, sort(df$start_date))
})

test_that("acsm_l1a_df filters by site and time range", {
  local_mock_tables(fake_acsm_l1a_tables(n = 6))
  expect_equal(nrow(acsm_l1a_df("OtherSite", start, end, NULL)), 0)
  # end_dt is inclusive of the whole last day (+1 day internally)
  expect_equal(nrow(acsm_l1a_df("TestSite", start, as.Date("2024-01-01"), NULL)), 6)
  expect_equal(nrow(acsm_l1a_df("TestSite", start, as.Date("2023-12-31"), NULL)), 0)
})

test_that("dryerstats_df filters by site and datetime", {
  dryer <- tibble::tibble(
    site_number = c(1L, 1L, 2L),
    datetime = as.POSIXct("2024-01-01 12:00", tz = "UTC") + 3600 * 0:2,
    temp = 1:3
  )
  local_mock_tables(list("common.sites" = fake_sites(),
                         "acsm.dryer_stats" = dryer))
  res <- dryerstats_df("TestSite", start, end, NULL)
  expect_equal(res$temp, 1:2)
  expect_equal(nrow(dryerstats_df("TestSite", start, start + 3600, NULL)), 0)
})

test_that("acsm_l1a attaches units, renames columns and builds field metadata", {
  local_mock_tables(fake_acsm_l1a_tables(n = 6))
  res <- acsm_l1a("TestSite", start, end, NULL)
  df <- res$df
  expect_named(res, c("df", "mdf"))
  expect_equal(nrow(df), 6)
  expect_false(any(c("year", "start_doy", "stop_doy") %in% names(df)))
  expect_true(all(c("sample_datetime_UTC", "sample_datetime_end_UTC",
                    "heater_t_degC", "heater_i_A", "filament_emm_A",
                    "flow_cm3_s", "ie_ions_pg", "fore_percent", "heater_V",
                    "filament_V", "press_ioniser_Pa", "press_inlet_Pa")
                  %in% names(df)))
  # 1.5 mbar -> 150 Pa
  expect_equal(as.numeric(df$press_inlet_Pa), rep(150, 6))
  expect_s3_class(df$heater_t_degC, "units")

  mdf <- res$mdf
  expect_named(mdf, c("param", "export_fieldname", "export_description"))
  expect_equal(nrow(mdf), ncol(df))
  expect_equal(mdf$export_description[mdf$param == "sample_datetime_end_UTC"],
               "End time of sample (UTC)")
  expect_match(mdf$export_description[mdf$param == "heater_t_degC" |
                                        mdf$param == "heater_t"][1],
               "Description of heater_t")
})

test_that("acsm_l1b  merges auto-qc, and extends metadata", {
  tabs <- fake_acsm_l1a_tables(n = 4)
  tabs[["acsm.sample_analysis"]]$status[2] <- 1
  local_mock_tables(tabs)
  res <- acsm_l1b("TestSite", start, end, NULL)
  df <- res$df
  expect_equal(df$qc_outcome, c(1, 4, 1, 1))
  expect_equal(df$flag[2], "659")
  expect_true(all(c("qc_outcome", "flag", "comment") %in% res$mdf$param))
})

test_that("acsm_l1b shifts sample_datetime_UTC by -560 s from the reported start", {
  local_mock_tables(fake_acsm_l1a_tables(n = 4))
  df <- acsm_l1b("TestSite", start, end, NULL)$df
  expect_equal(df$sample_datetime_UTC, start + 600 * 0:3 - 560)
  # end time is independent of the start time
  expect_equal(df$sample_datetime_end_UTC, start + 600 * 0:3 + 600)
})

fake_acsm_dup_tables <- function() {
  tabs <- fake_acsm_l1a_tables(n = 4)
  sa <- tabs[["acsm.sample_analysis"]]
  # records 1 and 2 share a start time
  sa$start_date[2] <- sa$start_date[1]
  tabs[["acsm.sample_analysis"]] <- sa
  tabs
}

test_that("acsm_l1a_df warns on duplicate records and keeps the highest id", {
  local_mock_tables(fake_acsm_dup_tables())
  expect_warning(df <- acsm_l1a_df("TestSite", start, end, NULL),
                 "Duplicate records")
  expect_equal(nrow(df), 3)
  expect_false(anyDuplicated(df$start_date) > 0)
  expect_equal(df$sample_analysis_id, c(2, 3, 4))
  expect_equal(df$start_date, sort(df$start_date))
})

test_that("acsm_l1a and acsm_l1b de-duplicate rather than error", {
  local_mock_tables(fake_acsm_dup_tables())
  expect_warning(l1a <- acsm_l1a("TestSite", start, end, NULL), "Duplicate records")
  expect_equal(nrow(l1a$df), 3)
  expect_warning(l1b <- acsm_l1b("TestSite", start, end, NULL), "Duplicate records")
  expect_equal(nrow(l1b$df), 3)
  expect_false(anyDuplicated(l1b$df$sample_datetime_UTC) > 0)
})

test_that("acsm_autoqc_file adds Igor timestamps for flagged samples", {
  tabs <- fake_acsm_l1a_tables(n = 4)
  tabs[["acsm.sample_analysis"]]$status[3] <- 1
  local_mock_tables(tabs)
  res <- acsm_autoqc_file("TestSite", start, end, NULL)
  expect_equal(nrow(res), 1)
  expect_equal(res$flag, "659")
  # sample_datetime_UTC is the reported start time shifted back 540 s
  expected <- as.numeric(difftime(
    as.POSIXct("2024-01-01 00:20:00", tz = "UTC") - 540,
    as.POSIXct("1904-01-01", tz = "UTC"), units = "secs"))
  expect_equal(res$igor_time, expected)
})
