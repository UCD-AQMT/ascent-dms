quiet_lifecycle <- function(env = parent.frame()) {
  # xact_l1b() still uses the deprecated dplyr::case_match()
  withr::local_options(lifecycle_verbosity = "quiet", .local_envir = env)
}

# xact_l1a_df() ----------------------------------------------------------------

test_that("xact_l1a_df returns a unit-aware data frame with stp conversion", {
  local_mock_tables(fake_xact_tables(n_samples = 3, elements = c("S", "Fe")))
  res <- xact_l1a_df("TestSite", xact_start, xact_end, NULL)
  df <- res$df
  expect_equal(nrow(df), 6)
  expect_true(all(c("concentration_ng_m3", "uncertainty_ng_m3", "bp_Pa", "tape_Pa",
                    "flow_act_L_min", "stp_factor", "concentration_stp_ng_m3",
                    "uncertainty_stp_ng_m3") %in% names(df)))
  expect_equal(unique(df$sample_type), "sample")
  expect_equal(df$sample_datetime_UTC, sort(df$sample_datetime_UTC))

  # 760 mmHg -> 101325 Pa (truncated to an integer), 20 C ambient
  expect_equal(as.numeric(df$bp_Pa[1]), 101325)
  expected_stp <- (101325 / 101325) * (293.15 / 273.15)
  expect_equal(as.numeric(df$stp_factor[1]), expected_stp, tolerance = 1e-6)
  expect_equal(as.numeric(df$concentration_stp_ng_m3[1]), 10 * expected_stp,
               tolerance = 1e-6)
})

test_that("xact_l1a_df builds field metadata matching the output columns", {
  local_mock_tables(fake_xact_tables(n_samples = 2))
  res <- xact_l1a_df("TestSite", xact_start, xact_end, NULL)
  expect_named(res$mdf, c("param", "export_fieldname", "export_description"))
  expect_equal(res$mdf$export_fieldname, names(res$df))
  expect_match(res$mdf$export_description[res$mdf$param == "element"],
               "atomic symbol")
})

test_that("xact_l1a_df labels non-sample records as QC", {
  tabs <- fake_xact_tables(n_samples = 2, elements = "S")
  tabs[["xact.sample_analysis"]]$sample_type[2] <- 2L
  local_mock_tables(tabs)
  df <- xact_l1a_df("TestSite", xact_start, xact_end, NULL)$df
  expect_equal(df$sample_type, c("sample", "QC"))
})

test_that("xact_l1a_df filters by site and by time range", {
  local_mock_tables(fake_xact_tables(n_samples = 3, elements = "S"))
  expect_equal(nrow(xact_l1a_df("Elsewhere", xact_start, xact_end, NULL)$df), 0)
  # end_dt is inclusive of the whole final day; start_dt is inclusive
  late <- xact_l1a_df("TestSite", xact_start + 3600, as.Date("2024-01-01"), NULL)$df
  expect_equal(nrow(late), 2)
})

test_that("xact_l1a_df drops duplicate sample/element records", {
  tabs <- fake_xact_tables(n_samples = 2, elements = "S")
  sa <- tabs[["xact.sample_analysis"]]
  sa$sample_datetime[2] <- sa$sample_datetime[1]
  tabs[["xact.sample_analysis"]] <- sa
  local_mock_tables(tabs)
  expect_equal(nrow(xact_l1a_df("TestSite", xact_start, xact_end, NULL)$df), 1)
})

test_that("xact_l1a_df inflates uncertainty for software older than 1.2.2.123", {
  new <- fake_xact_tables(n_samples = 1, elements = "S", version = "1.3.0.0")
  old <- fake_xact_tables(n_samples = 1, elements = "S", version = "1.2.0.1")
  local_mock_tables(new)
  u_new <- xact_l1a_df("TestSite", xact_start, xact_end, NULL)$df$uncertainty_ng_m3
  local_mock_tables(old)
  u_old <- xact_l1a_df("TestSite", xact_start, xact_end, NULL)$df$uncertainty_ng_m3
  expect_equal(as.numeric(u_new), 1)
  expect_equal(as.numeric(u_old), 10 * sqrt((1 / 10)^2 + 0.003176))
})

test_that("xact_l1a_df errors on duplicate sample records that survive de-duplication", {
  tabs <- fake_xact_tables(n_samples = 2, elements = "S")
  # distinct sample types at the same time are not removed by the guardrail,
  # but share site/time/element and therefore trip the duplicate check
  sa <- tabs[["xact.sample_analysis"]]
  sa$sample_datetime[2] <- sa$sample_datetime[1]
  sa$sample_type[2] <- 2L
  tabs[["xact.sample_analysis"]] <- sa
  local_mock_tables(tabs)
  expect_error(xact_l1a_df("TestSite", xact_start, xact_end, NULL),
               "duplicate records")
})

# xact_l1b() -------------------------------------------------------------------

xact_l1b_one <- function(mod, ...) {
  tabs <- fake_xact_tables(n_samples = 1, elements = "S", ...)
  sa <- mod(tabs[["xact.sample_analysis"]])
  tabs[["xact.sample_analysis"]] <- sa
  local_mock_tables(tabs, env = parent.frame())
  xact_l1b("TestSite", xact_start, xact_end, NULL)
}

test_that("xact_l1b gives qc_outcome 1 and no flag for a clean sample", {
  quiet_lifecycle()
  res <- xact_l1b_one(identity)
  expect_equal(res$qc_outcome, 1)
  expect_true(is.na(res$flag))
})

test_that("xact_l1b flags terminal alarms with 659 and a specific comment", {
  quiet_lifecycle()
  res <- xact_l1b_one(\(sa) dplyr::mutate(sa, alarm = 104L))
  expect_equal(res$flag, "659")
  expect_equal(res$qc_outcome, 4)
  expect_match(res$comment, "tape move failure")
  res <- xact_l1b_one(\(sa) dplyr::mutate(sa, alarm = 150L))
  expect_equal(res$comment, "659-Critical Operation Error")
})

test_that("xact_l1b flags software processing errors, Nb limit and low flow alert", {
  quiet_lifecycle()
  r213 <- xact_l1b_one(\(sa) dplyr::mutate(sa, alarm = 213L))
  expect_match(r213$comment, "failed to process data")
  r205 <- xact_l1b_one(\(sa) dplyr::mutate(sa, alarm = 205L))
  expect_equal(c(r205$flag, r205$qc_outcome), c("659", "4"))
  r211 <- xact_l1b_one(\(sa) dplyr::mutate(sa, alarm = 211L))
  expect_equal(c(r211$flag, r211$qc_outcome), c("660", "3"))
})

test_that("xact_l1b flags upscale deviations (alarms 200-204) as questionable", {
  quiet_lifecycle()
  res <- xact_l1b_one(\(sa) dplyr::mutate(sa, alarm = 202L))
  expect_equal(res$flag, "660")
  expect_equal(res$qc_outcome, 3)
})

test_that("xact_l1b marks QC (non-sample) records as missing with flag 683", {
  quiet_lifecycle()
  res <- xact_l1b_one(\(sa) dplyr::mutate(sa, sample_type = 2L))
  expect_equal(res$sample_type, "QC")
  expect_equal(c(res$flag, res$qc_outcome), c("683", "9"))
})

test_that("xact_l1b flags low flow (664) and high tape pressure (641)", {
  quiet_lifecycle()
  low <- xact_l1b_one(\(sa) dplyr::mutate(sa, flow_act = 10))
  expect_equal(c(low$flag, low$qc_outcome), c("664", "4"))
  tape <- xact_l1b_one(\(sa) dplyr::mutate(sa, tape = 750))
  expect_equal(c(tape$flag, tape$qc_outcome), c("641", "4"))
})

test_that("xact_l1b flags measurements below 3x uncertainty but keeps outcome 1", {
  quiet_lifecycle()
  tabs <- fake_xact_tables(n_samples = 1, elements = "S")
  tabs[["xact.raw_measurements"]]$value <- 2
  local_mock_tables(tabs)
  res <- xact_l1b("TestSite", xact_start, xact_end, NULL)
  expect_equal(c(res$flag, res$qc_outcome), c("453", "1"))
})

test_that("xact_l1b combines multiple flags with max outcome and sorted flag codes", {
  quiet_lifecycle()
  res <- xact_l1b_one(\(sa) dplyr::mutate(sa, alarm = 211L, flow_act = 10))
  expect_equal(res$flag, "660:664")
  expect_equal(res$qc_outcome, 4)
  expect_match(res$comment, "  :  ", fixed = TRUE)
})

# xact_metadata() --------------------------------------------------------------

xact_meta_tables <- function() {
  tabs <- fake_xact_tables(n_samples = 2, elements = "S")
  tabs[["xact.instrument_settings"]] <- tibble::tibble(
    site_number = 1L, name = c("xc_ver", "xc_ver", "other"),
    value = c("1.2.0.1", "1.3.0.0", "x"),
    start_date = as.POSIXct(c("2023-01-01", "2023-06-01", "2023-01-01"), tz = "UTC"),
    end_date = as.POSIXct(NA)
  )
  tabs
}

test_that("xact_metadata lists software versions and supplied field descriptions", {
  local_mock_tables(xact_meta_tables())
  mdf <- tibble::tibble(export_fieldname = "a_V", export_description = "Voltage")
  # a range covering both versions lists both; only versions overlapping the
  # range are reported
  out <- xact_metadata("TestSite", as.POSIXct("2023-03-01", tz = "UTC"), xact_end,
                       level = "1a", con = NULL, metadata_fields = mdf)
  expect_match(out, "Xact Software Versions", fixed = TRUE)
  expect_match(out, "1.3.0.0, 2023-06-01", fixed = TRUE)
  expect_match(out, "1.2.0.1, 2023-01-01", fixed = TRUE)
  expect_false(grepl("\nx, ", out, fixed = TRUE))
  later <- xact_metadata("TestSite", xact_start, xact_end, level = "1a", con = NULL,
                         metadata_fields = mdf)
  expect_match(later, "1.3.0.0, 2023-06-01", fixed = TRUE)
  expect_false(grepl("1.2.0.1, 2023-01-01", later, fixed = TRUE))
  expect_match(out, "Field Descriptions\na_V: Voltage", fixed = TRUE)
  expect_match(out, "Reported Nb is an internal calibration standard", fixed = TRUE)
  expect_false(grepl("qc_outcome:", out, fixed = TRUE))
})

test_that("xact_metadata computes field descriptions when not supplied", {
  local_mock_tables(xact_meta_tables())
  out <- xact_metadata("TestSite", xact_start, xact_end, level = "1a", con = NULL)
  expect_match(out, "concentration_ng_m3: Element concentration", fixed = TRUE)
})

test_that("xact_metadata level 1b appends the qc field definitions", {
  local_mock_tables(xact_meta_tables())
  mdf <- tibble::tibble(export_fieldname = "a_V", export_description = "Voltage")
  out <- xact_metadata("TestSite", xact_start, xact_end, level = "1b", con = NULL,
                       metadata_fields = mdf)
  expect_match(out, "qc_outcome: An overall quality control outcome", fixed = TRUE)
  expect_match(out, "comment: Comments that provide", fixed = TRUE)
})

test_that("xact_metadata level 2 uses the packaged field descriptions", {
  local_mock_tables(xact_meta_tables())
  out <- xact_metadata("TestSite", xact_start, xact_end, level = "2", con = NULL)
  expect_match(out, "Field Descriptions", fixed = TRUE)
  expect_false(grepl("Reported Nb is an internal", out, fixed = TRUE))
})

# xact_l2_from_files() error paths ---------------------------------------------

xact_base <- as.POSIXct("2023-01-01 01:00:00", tz = "UTC")

test_that("xact_l2_from_files errors when the manual qc file cannot be parsed", {
  dir <- withr::local_tempdir()
  l1b <- write_xact_l1b(file.path(dir, "l1b.csv"), xact_scans(xact_base))
  qc <- file.path(dir, "qc.csv")
  writeLines(c("sample_datetime_UTC_start,sample_datetime_UTC_end,flag,comment",
               "not-a-date,,111,x"), qc)
  expect_error(xact_l2_from_files(l1b, qc), "Error reading qc file")
})

test_that("xact_l2_from_files errors on duplicate hourly records", {
  dir <- withr::local_tempdir()
  # two samples inside the same hour -> identical floored timestamps
  df <- dplyr::bind_rows(xact_scans(xact_base, elements = "S"),
                         xact_scans(xact_base + 600, elements = "S"))
  df$sample_analysis_id <- 1:2
  l1b <- write_xact_l1b(file.path(dir, "l1b.csv"), df)
  qc <- write_xact_qc(file.path(dir, "qc.csv"), xact_empty_qc())
  expect_error(xact_l2_from_files(l1b, qc), "duplicate records")
})
