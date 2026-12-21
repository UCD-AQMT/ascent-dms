# acsm_autoqc() ------------------------------------------------------------

# One-row-per-sample synthetic L1a data. Defaults are all "good"; override
# individual columns per test.
make_acsm_l1a <- function(n = 1, ...) {
  df <- tibble::tibble(
    sample_analysis_id = seq_len(n),
    sample_datetime_UTC = as.POSIXct("2024-01-01 00:00:00", tz = "UTC") +
      600 * (seq_len(n) - 1),
    heater_t_degC = units::set_units(600, "degC"),
    heater_i_A = units::set_units(1.1, "A"),
    filament_emm_A = units::set_units(0.5, "A"),
    heater_pwm = 50,
    interlock = 0,
    status = 0
  )
  overrides <- list(...)
  for (nm in names(overrides)) df[[nm]] <- overrides[[nm]]
  df
}

test_that("acsm_autoqc returns no rows when all samples are good", {
  res <- acsm_autoqc(make_acsm_l1a(3))
  expect_equal(nrow(res), 0)
  expect_true(all(c("sample_datetime_UTC", "qc_outcome", "comment", "flag") %in% names(res)))
})

test_that("acsm_autoqc flags high heater temperature as invalid (659, outcome 4)", {
  res <- acsm_autoqc(make_acsm_l1a(heater_t_degC = units::set_units(630, "degC")))
  expect_equal(nrow(res), 1)
  expect_equal(res$flag, "659")
  expect_equal(res$qc_outcome, 4)
  expect_match(res$comment, "High heater temperature")
})

test_that("acsm_autoqc flags low heater temperature as questionable (660, outcome 3)", {
  res <- acsm_autoqc(make_acsm_l1a(heater_t_degC = units::set_units(570, "degC")))
  expect_equal(res$flag, "660")
  expect_equal(res$qc_outcome, 3)
  expect_match(res$comment, "Low heater temperature")
})

test_that("acsm_autoqc heater temperature limits are exclusive", {
  df <- make_acsm_l1a(
    2,
    heater_t_degC = units::set_units(c(625, 575), "degC")
  )
  expect_equal(nrow(acsm_autoqc(df)), 0)
})

test_that("acsm_autoqc flags low and high heater current", {
  low <- acsm_autoqc(make_acsm_l1a(heater_i_A = units::set_units(0.9, "A")))
  high <- acsm_autoqc(make_acsm_l1a(heater_i_A = units::set_units(1.3, "A")))
  expect_match(low$comment, "Low heater current")
  expect_match(high$comment, "High heater current")
  expect_equal(c(low$qc_outcome, high$qc_outcome), c(4, 4))
})

test_that("acsm_autoqc flags interlock errors", {
  res <- acsm_autoqc(make_acsm_l1a(interlock = 1))
  expect_equal(res$flag, "659")
  expect_match(res$comment, "Disruption in vacuum level")
})

test_that("acsm_autoqc flags zero or negative filament emission current", {
  df <- make_acsm_l1a(2, filament_emm_A = units::set_units(c(0, -0.1), "A"))
  res <- acsm_autoqc(df)
  expect_equal(nrow(res), 2)
  expect_true(all(grepl("Low filament emission current", res$comment)))
})

test_that("acsm_autoqc reports TPS failure alone and suppresses other TPS flags", {
  # -9999 sentinel in interlock would also trip the interlock check and, with
  # an out-of-range heater temperature, the temperature check.
  df <- make_acsm_l1a(
    interlock = -9999,
    heater_t_degC = units::set_units(700, "degC")
  )
  res <- acsm_autoqc(df)
  expect_equal(nrow(res), 1)
  expect_equal(res$comment, "659-TPS failure")
  expect_equal(res$qc_outcome, 4)
})

test_that("acsm_autoqc treats heater_pwm == -9999 as a TPS failure", {
  res <- acsm_autoqc(make_acsm_l1a(heater_pwm = -9999))
  expect_equal(res$comment, "659-TPS failure")
})

test_that("acsm_autoqc combines multiple issues on one sample into one row", {
  df <- make_acsm_l1a(
    heater_t_degC = units::set_units(570, "degC"),  # 660, outcome 3
    interlock = 1                                    # 659, outcome 4
  )
  res <- acsm_autoqc(df)
  expect_equal(nrow(res), 1)
  expect_equal(res$qc_outcome, 4)            # max of outcomes
  expect_equal(res$flag, "659:660")          # sorted, unique
  expect_match(res$comment, "Low heater temperature")
  expect_match(res$comment, "Disruption in vacuum level")
  expect_match(res$comment, "  :  ", fixed = TRUE)
})

test_that("acsm_autoqc returns one row per sample, sorted by sample_datetime_UTC", {
  df <- make_acsm_l1a(
    3,
    interlock = c(1, 0, 1),
    sample_datetime_UTC = as.POSIXct("2024-01-01", tz = "UTC") +
      c(1200, 600, 0)
  )
  res <- acsm_autoqc(df)
  expect_equal(nrow(res), 2)
  expect_false(is.unsorted(res$sample_datetime_UTC))
})

test_that("acsm_autoqc flags status errors", {
  res <- acsm_autoqc(make_acsm_l1a(status = 1))
  expect_equal(nrow(res), 1)
  expect_match(res$comment, "Critical operation error")
})
