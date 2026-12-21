
acsm_base <- as.POSIXct("2023-01-01 01:00:00", tz = "UTC")

# Run acsm_l2_from_files() on a single fixture data frame.
run_acsm_l2 <- function(df, site = "TestSite", elevation = 0) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- write_acsm_csv(file.path(dir, "acsm.csv"), df)
  local_mock_sites(elevation = elevation, env = parent.frame())
  acsm_l2_from_files(site, path, con = NULL)
}

# Output structure ---------------------------------------------------------

test_that("hourly output has the expected columns in order", {
  result <- run_acsm_l2(acsm_scans(acsm_base))
  expect_equal(
    names(result),
    c("site_number", "site_code", "sample_datetime_UTC", "sample_count",
      names(.acsm_l2_rename), "qc_outcome", "flag", "comment")
  )
})

test_that("site metadata is added to the output", {
  result <- run_acsm_l2(acsm_scans(acsm_base))
  expect_equal(result$site_code, "TestSite")
  expect_equal(result$site_number, 7L)
})

# Valid hours --------------------------------------------------------------

test_that("six good samples give one valid hourly row with sample_count 6", {
  result <- run_acsm_l2(acsm_scans(acsm_base))
  expect_equal(nrow(result), 1)
  expect_equal(result$sample_datetime_UTC, acsm_base)
  expect_equal(result$sample_count, 6)
  expect_equal(result$qc_outcome, 1)
  expect_true(is.na(result$flag))
})

test_that("concentrations are converted to STP", {
  stp <- expected_acsm_stp(0)
  result <- run_acsm_l2(acsm_scans(acsm_base))
  expect_equal(result$organics_STP_ug_m3, 2 * stp)
  expect_equal(result$sulfate_STP_ug_m3, 3 * stp)
  expect_equal(result$nitrate_STP_ug_m3, 4 * stp)
  expect_equal(result$ammonium_STP_ug_m3, 5 * stp)
  expect_equal(result$chloride_STP_ug_m3, 6 * stp)
})

test_that("STP factor increases with site elevation", {
  low  <- run_acsm_l2(acsm_scans(acsm_base), elevation = 0)
  high <- run_acsm_l2(acsm_scans(acsm_base), elevation = 2000)
  expect_equal(high$organics_STP_ug_m3 / low$organics_STP_ug_m3, exp(2000 / 7400))
})

test_that("RIE correction divides organic fragments by 1.4 and nitrate fragments by 1.05", {
  stp <- expected_acsm_stp(0)
  # frag = 1.4 and no3_frag = 1.05 so the corrected values are exactly 1 * stp
  result <- run_acsm_l2(acsm_scans(acsm_base, frag = 1.4, no3_frag = 1.05))
  expect_equal(result$org_mz29_STP_ug_m3, stp)
  expect_equal(result$org_mz73_STP_ug_m3, stp)
  expect_equal(result$no3_mz30_STP_ug_m3, stp)
  expect_equal(result$no3_mz46_STP_ug_m3, stp)
})

test_that("RIE correction is not applied to the main species", {
  result <- run_acsm_l2(acsm_scans(acsm_base))
  expect_equal(result$organics_STP_ug_m3, 2 * expected_acsm_stp(0))
})

test_that("precision is combined in quadrature across samples", {
  stp <- expected_acsm_stp(0)
  result <- run_acsm_l2(acsm_scans(acsm_base, err = 0.5))
  expect_equal(result$organics_precision_STP_ug_m3, sqrt(6 * (0.5 * stp)^2))
})

test_that("hourly values are means of the valid samples", {
  df <- acsm_scans(acsm_base)
  df$Org <- c(1, 2, 3, 4, 5, 6)
  result <- run_acsm_l2(df)
  expect_equal(result$organics_STP_ug_m3, mean(1:6) * expected_acsm_stp(0))
})

test_that("sample_datetime_UTC is the hour containing the samples", {
  df <- acsm_scans(acsm_base + 25 * 60, n = 3)   # 01:25, 01:35, 01:45
  result <- run_acsm_l2(df)
  expect_equal(result$sample_datetime_UTC, acsm_base)
})

test_that("three valid samples in an hour is the minimum for a valid hour", {
  result <- run_acsm_l2(acsm_scans(acsm_base, n = 3))
  expect_equal(result$qc_outcome, 1)
  expect_equal(result$sample_count, 3)
  expect_false(is.na(result$organics_STP_ug_m3))
})

# Incomplete hours ---------------------------------------------------------

test_that("an hour with fewer than 3 samples is flagged 391 with NA concentrations", {
  result <- run_acsm_l2(bind_rows(acsm_scans(acsm_base, n = 2),
                                  acsm_scans(acsm_base + 3600)))
  expect_equal(result$qc_outcome[1], 9)
  expect_equal(result$flag[1], "391")
  expect_equal(result$comment[1], "391-Data completeness less than 50%")
  expect_equal(result$sample_count[1], 2)
  expect_true(is.na(result$organics_STP_ug_m3[1]))
})

test_that("invalid samples do not count toward completeness", {
  # 6 samples, 4 flagged invalid (659 -> qc 4) leaves 2 valid
  df <- acsm_scans(acsm_base, flag = c("659", "659", "659", "659", NA, NA))
  df <- bind_rows(df, acsm_scans(acsm_base + 3600))  # a good hour so output exists
  result <- run_acsm_l2(df)
  expect_equal(result$sample_count[1], 2)
  expect_true(is.na(result$organics_STP_ug_m3[1]))
  # The hour already carries an invalid (qc 4) sample, so its own flag is kept
  # rather than being replaced by 391 (which only applies to qc < 4 hours)
  expect_equal(result$flag[1], "659")
  expect_equal(result$qc_outcome[1], 4)
})

test_that("invalid samples are excluded from the hourly mean of a valid hour", {
  df <- acsm_scans(acsm_base, flag = c("659", "659", "659", NA, NA, NA))
  df$Org <- c(100, 100, 100, 1, 2, 3)
  result <- run_acsm_l2(df)
  expect_equal(result$sample_count, 3)
  expect_equal(result$organics_STP_ug_m3, 2 * expected_acsm_stp(0))
})

test_that("hours are returned in chronological order", {
  df <- bind_rows(acsm_scans(acsm_base + 7200), acsm_scans(acsm_base))
  result <- run_acsm_l2(df)
  expect_equal(result$sample_datetime_UTC, acsm_base + c(0, 7200))
})

# Flags --------------------------------------------------------------------

test_that("ACSM-specific flag 460A is questionable (qc 3) but the hour stays valid", {
  result <- run_acsm_l2(acsm_scans(acsm_base, flag = "460A", comment = "check"))
  expect_equal(result$qc_outcome, 3)
  expect_equal(result$flag, "460A")
  expect_false(is.na(result$organics_STP_ug_m3))
})

test_that("flag 686 (qc 9) invalidates samples", {
  df <- bind_rows(acsm_scans(acsm_base, flag = "686"), acsm_scans(acsm_base + 3600))
  result <- run_acsm_l2(df)
  expect_equal(result$qc_outcome[1], 9)
  expect_true(is.na(result$organics_STP_ug_m3[1]))
})

test_that("composite flag with 111 overrides everything and the sample is valid", {
  result <- run_acsm_l2(acsm_scans(acsm_base, flag = "659:111"))
  expect_equal(result$qc_outcome, 1)
  expect_equal(result$sample_count, 6)
  expect_false(is.na(result$organics_STP_ug_m3))
})

test_that("composite flags take the max qc_outcome and sorted flags", {
  # 460A -> 3, 660 -> 1 (common flag); composite sorted as "460A:660"
  result <- run_acsm_l2(acsm_scans(acsm_base, flag = "660:460A"))
  expect_equal(result$qc_outcome, 3)
  expect_equal(result$flag, "460A:660")
})

test_that("common manual flags are accepted", {
  result <- run_acsm_l2(acsm_scans(acsm_base, flag = "640"))
  expect_equal(result$qc_outcome, 1)
  expect_equal(result$flag, "640")
})

test_that("unexpected flag values raise an error", {
  expect_error(run_acsm_l2(acsm_scans(acsm_base, flag = "999X")),
               "Unexpected flag value")
})

test_that("flags within an hour are recomposed across samples", {
  df <- acsm_scans(acsm_base, flag = c("460A", "460A", "640", NA, NA, NA))
  result <- run_acsm_l2(df)
  expect_equal(result$flag, "460A:640")
  expect_equal(result$qc_outcome, 3)
})

# Input handling -----------------------------------------------------------

test_that("an unknown site raises an error", {
  dir <- withr::local_tempdir()
  path <- write_acsm_csv(file.path(dir, "acsm.csv"), acsm_scans(acsm_base))
  local_mock_sites()
  expect_error(acsm_l2_from_files("NoSuchSite", path, con = NULL),
               "not a valid site_code")
})

test_that("multiple files are combined", {
  dir <- withr::local_tempdir()
  f1 <- write_acsm_csv(file.path(dir, "a.csv"), acsm_scans(acsm_base))
  f2 <- write_acsm_csv(file.path(dir, "b.csv"), acsm_scans(acsm_base + 3600))
  local_mock_sites()
  result <- acsm_l2_from_files("TestSite", c(f1, f2), con = NULL)
  expect_equal(result$sample_datetime_UTC, acsm_base + c(0, 3600))
})

test_that("a file with bad values raises a read error", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "bad.csv")
  df <- acsm_scans(acsm_base)
  df$Org <- as.character(df$Org)
  df$Org[2] <- "not-a-number"
  readr::write_csv(df, path, na = "")
  local_mock_sites()
  # readr also emits a parsing warning before the function's own error
  expect_error(
    suppressWarnings(acsm_l2_from_files("TestSite", path, con = NULL)),
    "Error reading file"
  )
})

# Regression tests for previously failing edge cases -------------------------

test_that("all-valid data with a flagged hour does not error", {
  result <- run_acsm_l2(acsm_scans(acsm_base, flag = "460A"))
  expect_equal(result$flag, "460A")
})

test_that("data with no valid hours warns and returns NULL", {
  df <- acsm_scans(acsm_base, flag = "659")
  expect_warning(result <- run_acsm_l2(df), "No valid hours")
  expect_null(result)
})

test_that("all-valid data does not emit a warning", {
  expect_no_warning(run_acsm_l2(acsm_scans(acsm_base)))
})

# acsm_l2_native_from_files() ----------------------------------------------

run_acsm_l2_native <- function(df, elevation = 0) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- write_acsm_csv(file.path(dir, "acsm.csv"), df)
  local_mock_sites(elevation = elevation, env = parent.frame())
  acsm_l2_native_from_files("TestSite", path, con = NULL)
}

test_that("native output keeps one row per sample with RIE and calibration columns", {
  result <- run_acsm_l2_native(acsm_scans(acsm_base))
  expect_equal(nrow(result), 6)
  expect_true(all(c("RIE_Org", "RIE_SO4", "AB_total", "ABref", "flowref",
                    "IE_ionspg", "CE_applied") %in% names(result)))
  expect_equal(result$organics_STP_ug_m3, rep(2 * expected_acsm_stp(0), 6))
})

test_that("native output strips concentrations of invalid samples but keeps rows", {
  result <- run_acsm_l2_native(
    acsm_scans(acsm_base, flag = c("659", NA, NA, NA, NA, "686"))
  )
  expect_equal(nrow(result), 6)
  expect_equal(is.na(result$organics_STP_ug_m3),
               c(TRUE, FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(result$qc_outcome, c(4, 1, 1, 1, 1, 9))
  # Non-concentration columns are retained for invalid samples
  expect_false(is.na(result$RIE_Org[1]))
})

test_that("native output errors on duplicate timestamps", {
  # Values must differ: acsm_l2_prepare_() silently drops exact duplicate rows
  # (via setdiff()), so only conflicting duplicates reach the duplicate check.
  df <- bind_rows(acsm_scans(acsm_base, n = 2), acsm_scans(acsm_base, n = 2, Org = 9))
  expect_error(run_acsm_l2_native(df), "duplicate records")
})

test_that("exact duplicate rows in the input are silently collapsed", {
  df <- bind_rows(acsm_scans(acsm_base, n = 2), acsm_scans(acsm_base, n = 2))
  expect_equal(nrow(run_acsm_l2_native(df)), 2)
})

# acsm_stp() ---------------------------------------------------------------

test_that("acsm_stp is the formula-based factor at sea level and altitude", {
  local_mock_sites(elevation = 0)
  expect_equal(acsm_stp("TestSite", NULL), expected_acsm_stp(0))
  local_mock_sites(elevation = 1500)
  expect_equal(acsm_stp("TestSite", NULL), expected_acsm_stp(1500))
})
