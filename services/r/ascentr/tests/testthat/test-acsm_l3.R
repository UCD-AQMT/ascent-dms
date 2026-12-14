
# fg_equation() ------------------------------------------------------------

test_that("fg_equation builds one named expression per functional group", {
  cals <- data.frame(
    site = "S", parameter = c("A", "A", "B", "B"),
    term = c("int", "mz43", "int", "mz44"),
    value = c(1, 2, 3, 4)
  )
  exprs <- fg_equation("S", cals)
  expect_named(exprs, c("A", "B"))
  expect_true(all(vapply(exprs, is.call, logical(1))))
})

test_that("fg_equation expressions evaluate to intercept plus weighted fragments", {
  cals <- data.frame(
    site = "S", parameter = c("A", "A", "A"),
    term = c("int", "mz43", "mz44"),
    value = c(1, 2, 4)
  )
  exprs <- fg_equation("S", cals)
  data <- list(org_mz43_STP_ug_m3 = 10, org_mz44_STP_ug_m3 = 100)
  expect_equal(eval(exprs$A, data), 1 + 2 * 10 + 4 * 100)
})

test_that("fg_equation only uses the requested site", {
  cals <- data.frame(
    site = c("S", "S", "T", "T"), parameter = "A",
    term = c("int", "mz43", "int", "mz43"),
    value = c(1, 2, 100, 200)
  )
  exprs <- fg_equation("T", cals)
  expect_equal(eval(exprs$A, list(org_mz43_STP_ug_m3 = 1)), 300)
})

test_that("fg_equation returns no expressions for a site without calibrations", {
  cals <- data.frame(site = "S", parameter = "A", term = "int", value = 1)
  expect_length(fg_equation("Unknown", cals), 0)
})

# acsm_l3_from_files() -----------------------------------------------------

# An L2-style data frame with the fragment columns needed by the FG equations.
make_acsm_l2 <- function(site = "SouthDeKalb", n = 3, frag = 1) {
  df <- tibble::tibble(
    site_number = 1L,
    site_code = site,
    sample_datetime_UTC = as.POSIXct("2023-01-01 00:00:00", tz = "UTC") +
      3600 * seq_len(n) - 3600,
    sample_count = 6L
  )
  for (m in c("29", "43", "44", "55", "57", "60", "69", "71", "73")) {
    df[[paste0("org_mz", m, "_STP_ug_m3")]] <- rep(frag, n)
  }
  df$qc_outcome <- rep(1, n)
  df$flag <- rep(NA_character_, n)
  df$comment <- rep(NA_character_, n)
  df
}

# Sum of calibration values for one parameter: the FG value when every
# fragment (and so every term) equals 1.
cal_total <- function(parameter, site = "SouthDeKalb") {
  cals <- read.csv(system.file("FG_calibrations.csv", package = "ascentr"))
  sum(cals$value[cals$site == site & cals$parameter == parameter])
}

run_acsm_l3 <- function(df, ...) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- write_acsm_l2_zip(file.path(dir, "l2.zip"), df)
  acsm_l3_from_files(l2_file = path, ...)
}

test_that("L3 adds functional group columns before qc_outcome with STP names", {
  result <- run_acsm_l3(make_acsm_l2())
  fg_cols <- c("COOH_STP_ug_m3", "naCO_STP_ug_m3", "CO_STP_ug_m3",
               "aOH_STP_ug_m3", "aCH_STP_ug_m3", "organics_FTIR_STP_ug_m3")
  expect_true(all(fg_cols %in% names(result)))
  expect_false(any(c("COOH", "naCO", "CO", "aOH", "aCH", "OM") %in% names(result)))
  expect_true(max(match(fg_cols, names(result))) < match("qc_outcome", names(result)))
})

test_that("L3 functional groups match the site calibration", {
  result <- run_acsm_l3(make_acsm_l2(frag = 1))
  expect_equal(result$COOH_STP_ug_m3, rep(cal_total("COOH"), 3))
  expect_equal(result$naCO_STP_ug_m3, rep(cal_total("naCO"), 3))
  expect_equal(result$CO_STP_ug_m3, rep(cal_total("CO"), 3))
  expect_equal(result$aOH_STP_ug_m3, rep(cal_total("aOH"), 3))
  expect_equal(result$aCH_STP_ug_m3, rep(cal_total("aCH"), 3))
})

test_that("L3 organic mass (FTIR) is the sum of COOH, naCO, aOH and aCH (not CO)", {
  result <- run_acsm_l3(make_acsm_l2(frag = 1))
  expect_equal(result$organics_FTIR_STP_ug_m3,
               result$COOH_STP_ug_m3 + result$naCO_STP_ug_m3 +
                 result$aOH_STP_ug_m3 + result$aCH_STP_ug_m3)
})

test_that("L3 preserves L2 rows and columns", {
  l2 <- make_acsm_l2()
  result <- run_acsm_l3(l2)
  expect_equal(nrow(result), nrow(l2))
  expect_true(all(names(l2) %in% names(result)))
  expect_equal(result$sample_datetime_UTC, l2$sample_datetime_UTC)
})

test_that("L3 functional groups respond to fragment values", {
  a <- run_acsm_l3(make_acsm_l2(frag = 1))
  b <- run_acsm_l3(make_acsm_l2(frag = 2))
  # Not simply proportional because of the intercept, but must differ
  expect_false(isTRUE(all.equal(a$COOH_STP_ug_m3, b$COOH_STP_ug_m3)))
})

test_that("L3 errors on an empty L2 file", {
  expect_error(run_acsm_l3(make_acsm_l2(n = 0)), "No data in")
})

test_that("L3 errors on duplicate records", {
  l2 <- bind_rows(make_acsm_l2(n = 2), make_acsm_l2(n = 2))
  expect_error(run_acsm_l3(l2), "duplicate records")
})
