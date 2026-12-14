# ae33_status_to_flags() ---------------------------------------------------

# Build an STinst value from 1-indexed bit positions (bit i has value 2^(i-1)),
# matching the indexing used in ae33_status_to_flags().
status_from_bits <- function(...) sum(2^(c(...) - 1))

dt <- as.POSIXct("2024-01-01 12:00:00", tz = "UTC")

test_that("status 0 gives no flag and qc_outcome 1", {
  res <- ae33_status_to_flags(dt, 0)
  expect_equal(nrow(res), 1)
  expect_equal(res$sample_datetime_UTC, dt)
  expect_true(is.na(res$flag))
  expect_true(is.na(res$comment))
  expect_equal(res$qc_outcome, 1)
})

test_that("operation bits map to stopped / tape advance / first measurement", {
  stopped <- ae33_status_to_flags(dt, status_from_bits(1, 2))
  expect_equal(c(stopped$flag, stopped$qc_outcome), c("659", "4"))
  expect_match(stopped$comment, "Instrument stopped")

  tape <- ae33_status_to_flags(dt, status_from_bits(2))     # "01"
  expect_equal(tape$flag, "999")
  expect_equal(tape$qc_outcome, 9)
  expect_match(tape$comment, "Tape advance")

  first <- ae33_status_to_flags(dt, status_from_bits(1))    # "10"
  expect_equal(first$flag, "999")
  expect_match(first$comment, "First measurement")
})

test_that("any flow bit gives 660 / outcome 3", {
  for (s in c(status_from_bits(3), status_from_bits(4), status_from_bits(3, 4))) {
    res <- ae33_status_to_flags(dt, s)
    expect_equal(res$flag, "660")
    expect_equal(res$qc_outcome, 3)
    expect_match(res$comment, "Flow calibration")
  }
})

test_that("optical bits distinguish calibration error from LED performance", {
  both <- ae33_status_to_flags(dt, status_from_bits(5, 6))
  expect_equal(both$flag, "659")
  expect_equal(both$qc_outcome, 4)
  expect_match(both$comment, "Calibration error")

  for (s in c(status_from_bits(5), status_from_bits(6))) {
    res <- ae33_status_to_flags(dt, s)
    expect_equal(res$flag, "660")
    expect_equal(res$qc_outcome, 3)
    expect_match(res$comment, "LED performance")
  }
})

test_that("chamber, tape (no tape) and setup errors are invalid (659 / 4)", {
  cases <- list(
    chamber = list(status_from_bits(7), "Chamber error"),
    no_tape = list(status_from_bits(8, 9), "no tape"),
    setup   = list(status_from_bits(10), "Setup error")
  )
  for (cs in cases) {
    res <- ae33_status_to_flags(dt, cs[[1]])
    expect_equal(res$flag, "659")
    expect_equal(res$qc_outcome, 4)
    expect_match(res$comment, cs[[2]])
  }
})

test_that("a single tape bit alone does not flag", {
  expect_true(is.na(ae33_status_to_flags(dt, status_from_bits(8))$flag))
  expect_true(is.na(ae33_status_to_flags(dt, status_from_bits(9))$flag))
})

test_that("clean air test bits give 686, other test bits give 999", {
  # bits 11:13 pasted in order; "010" = bit 12 only
  clean <- ae33_status_to_flags(dt, status_from_bits(12))
  expect_equal(clean$flag, "686")
  expect_equal(clean$qc_outcome, 9)
  expect_match(clean$comment, "Clean air test")

  tests <- list(
    "Stability test"        = status_from_bits(13),         # "001"
    "Change tape procedure" = status_from_bits(12, 13),     # "011"
    "Optical test"          = status_from_bits(11),         # "100"
    "Leakage test"          = status_from_bits(11, 12),     # "110"
    "Unknown test"          = status_from_bits(11, 13)      # "101"
  )
  for (nm in names(tests)) {
    res <- ae33_status_to_flags(dt, tests[[nm]])
    expect_equal(res$flag, "999", info = nm)
    expect_equal(res$qc_outcome, 9, info = nm)
    expect_match(res$comment, nm, info = nm)
  }
})

test_that("external device, failed clean air test and CF card bits give 660 / 3", {
  cases <- list(
    "Connection error"      = status_from_bits(14),
    "Failed clean air test" = status_from_bits(15),
    "CF card"               = status_from_bits(16)
  )
  for (nm in names(cases)) {
    res <- ae33_status_to_flags(dt, cases[[nm]])
    expect_equal(res$flag, "660", info = nm)
    expect_equal(res$qc_outcome, 3, info = nm)
    expect_match(res$comment, nm, info = nm)
  }
})

test_that("the database bit (17) is ignored", {
  res <- ae33_status_to_flags(dt, status_from_bits(17))
  expect_true(is.na(res$flag))
  expect_equal(res$qc_outcome, 1)
})

test_that("multiple statuses are combined: max outcome, sorted unique flags, joined comments", {
  # flow (660, 3) + chamber (659, 4) + clean air (686, 9)
  res <- ae33_status_to_flags(dt, status_from_bits(3, 7, 12))
  expect_equal(nrow(res), 1)
  expect_equal(res$flag, "659:660:686")
  expect_equal(res$qc_outcome, 9)
  expect_match(res$comment, "  :  ", fixed = TRUE)
  expect_match(res$comment, "Chamber error")
})

test_that("integer64-like input (as from influxdb) is handled", {
  skip_if_not_installed("bit64")
  res <- ae33_status_to_flags(dt, bit64::as.integer64(status_from_bits(7)))
  expect_equal(res$flag, "659")
})
