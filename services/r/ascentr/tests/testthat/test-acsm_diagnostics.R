test_that("acsm_diagnostics builds a six-panel patchwork plot", {
  local_mock_tables(fake_acsm_tables(n = 60))
  p <- acsm_diagnostics("TestSite",
                        as.POSIXct("2024-01-01", tz = "UTC"),
                        as.POSIXct("2024-01-02", tz = "UTC"),
                        con = NULL)
  expect_s3_class(p, "patchwork")
  expect_length(p$patches$plots, 5)
  expect_match(p$patches$annotation$title, "ACSM Diagnostics - TestSite")
})

test_that("acsm_diagnostics handles gaps and censors large filament emission", {
  tabs <- fake_acsm_tables(n = 60, gap_after = 30)
  tabs[["acsm.tps"]]$filament_emm[5] <- 50
  local_mock_tables(tabs)
  p <- acsm_diagnostics("TestSite",
                        as.POSIXct("2024-01-01", tz = "UTC"),
                        as.POSIXct("2024-01-05", tz = "UTC"),
                        con = NULL)
  expect_s3_class(p, "patchwork")
  # a dummy row is inserted in the gap, so the plot data has one more row
  # than the 60 real samples
  expect_equal(nrow(p$data), 61)
  expect_true(is.na(p$data$filament_emm[p$data$id == 5 & !is.na(p$data$id)]))
})

test_that("acsm_diagnostics excludes samples with non-zero status", {
  tabs <- fake_acsm_tables(n = 60)
  tabs[["acsm.sample_analysis"]]$status[1:10] <- 1
  local_mock_tables(tabs)
  p <- acsm_diagnostics("TestSite",
                        as.POSIXct("2024-01-01", tz = "UTC"),
                        as.POSIXct("2024-01-02", tz = "UTC"),
                        con = NULL)
  expect_equal(nrow(p$data), 50)
})
