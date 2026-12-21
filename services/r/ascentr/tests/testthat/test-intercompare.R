# smps_mass() --------------------------------------------------------------

t1 <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
t2 <- as.POSIXct("2024-01-01 00:30:00", tz = "UTC")

# Mass loadings (ug/m3) in the long format returned by acsm_aggregated() /
# ae33_trace(); one value per species per timestamp.
make_rm <- function(time, org = 1.4, so4 = 1.75, nh4 = 1.75, no3 = 1.75,
                    chl = 1.52, EBC_6 = 1.8) {
  tibble::tibble(
    sample_datetime = time,
    parameter = c("org", "so4", "nh4", "no3", "chl", "EBC_6"),
    value = c(org, so4, nh4, no3, chl, EBC_6)
  )
}

make_smps <- function(time, volume) {
  tibble::tibble(sample_datetime = time, parameter = "smps_volume", value = volume)
}

test_that("smps_mass returns sample_datetime and smps_mass columns", {
  res <- smps_mass(make_smps(t1, 10), make_rm(t1))
  expect_named(res, c("sample_datetime", "smps_mass"))
  expect_equal(nrow(res), 1)
})

test_that("smps_mass equals SMPS volume times the composition-weighted density", {
  # Choosing each species mass = its density makes every vol_conc equal to 1,
  # so six species (incl. BC) give volume 6 and density = sum(densities) / 6.
  dens <- c(1.4, 1.75, 1.75, 1.75, 1.52, 1.8)
  res <- smps_mass(make_smps(t1, 10), make_rm(t1))
  expect_equal(res$smps_mass, 10 * sum(dens) / 6)
})

test_that("smps_mass collapses to a single species' density when only that species is nonzero", {
  rm <- make_rm(t1, org = 2.8, so4 = 0, nh4 = 0, no3 = 0, chl = 0, EBC_6 = 0)
  res <- smps_mass(make_smps(t1, 5), rm)
  expect_equal(res$smps_mass, 5 * 1.4)
})

test_that("smps_mass include_bc = FALSE drops black carbon from volume and density", {
  rm <- make_rm(t1)
  with_bc <- smps_mass(make_smps(t1, 10), rm, include_bc = TRUE)
  no_bc <- smps_mass(make_smps(t1, 10), rm, include_bc = FALSE)

  dens <- c(1.4, 1.75, 1.75, 1.75, 1.52)
  expect_equal(no_bc$smps_mass, 10 * sum(dens) / 5)
  # BC (density 1.8) is denser than the ACSM-only mix, so including it raises the density
  expect_gt(with_bc$smps_mass, no_bc$smps_mass)
})

test_that("smps_mass ignores parameters that are not ACSM species or BC", {
  rm <- bind_rows(make_rm(t1),
                  tibble::tibble(sample_datetime = t1, parameter = "other", value = 99))
  expect_equal(smps_mass(make_smps(t1, 10), rm)$smps_mass,
               smps_mass(make_smps(t1, 10), make_rm(t1))$smps_mass)
})

test_that("smps_mass handles multiple timestamps independently", {
  rm <- bind_rows(make_rm(t1),
                  make_rm(t2, org = 2.8, so4 = 0, nh4 = 0, no3 = 0, chl = 0, EBC_6 = 0))
  smps <- bind_rows(make_smps(t1, 10), make_smps(t2, 5))
  res <- smps_mass(smps, rm)
  expect_equal(res$sample_datetime, c(t1, t2))
  expect_equal(res$smps_mass, c(10 * sum(c(1.4, 1.75, 1.75, 1.75, 1.52, 1.8)) / 6, 5 * 1.4))
})

test_that("smps_mass only uses rows where parameter == 'smps_volume'", {
  smps <- bind_rows(make_smps(t1, 10),
                    tibble::tibble(sample_datetime = t1, parameter = "something_else", value = 1))
  expect_equal(nrow(smps_mass(smps, make_rm(t1))), 1)
})

test_that("smps_mass returns NA when no ACSM/BC data exist at the SMPS timestamp", {
  res <- smps_mass(bind_rows(make_smps(t1, 10), make_smps(t2, 10)), make_rm(t1))
  expect_equal(res$sample_datetime, c(t1, t2))
  expect_false(is.na(res$smps_mass[1]))
  expect_true(is.na(res$smps_mass[2]))
})

test_that("smps_mass returns NA when a species is missing at a timestamp", {
  rm <- make_rm(t1)
  rm$value[rm$parameter == "chl"] <- NA
  expect_true(is.na(smps_mass(make_smps(t1, 10), rm)$smps_mass))
})

# DENSITY / RURAL constants ------------------------------------------------

test_that("DENSITY covers all species used by smps_mass with plausible values", {
  expect_setequal(DENSITY$parameter, c("org", "so4", "nh4", "no3", "chl", "EBC_6"))
  expect_true(all(DENSITY$density > 1 & DENSITY$density < 2.5))
})


# acsm_aggregate_df() ------------------------------------------------------

t0 <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")

# ACSM samples every 10 minutes (6 per hour)
make_acsm_raw <- function(n = 6, org = seq_len(n), so4 = 1) {
  tibble::tibble(
    sample_datetime = t0 + 600 * (seq_len(n) - 1),
    org = org, so4 = so4, nh4 = 1, no3 = 1, chl = 1
  )
}

test_that("acsm_aggregate_df returns long format with the expected columns", {
  res <- acsm_aggregate_df(make_acsm_raw())
  expect_named(res, c("sample_datetime", "parameter", "value"))
  expect_setequal(res$parameter, c("org", "so4", "nh4", "no3", "chl"))
})

test_that("acsm_aggregate_df averages into 30-minute bins by default", {
  res <- acsm_aggregate_df(make_acsm_raw()) |>
    filter(parameter == "org") |>
    arrange(sample_datetime)
  expect_equal(res$sample_datetime, t0 + c(0, 1800))
  expect_equal(res$value, c(mean(1:3), mean(4:6)))
})

test_that("acsm_aggregate_df drops bins with too few samples", {
  # 30 min bins need >= 3 samples; second bin would only have 2 (samples 4, 5)
  res <- acsm_aggregate_df(make_acsm_raw(n = 5)) |>
    filter(parameter == "org")
  expect_equal(res$sample_datetime, t0)
  expect_equal(res$value, mean(1:3))
})

test_that("acsm_aggregate_df requires a full hour of samples at 60-minute resolution", {
  full <- acsm_aggregate_df(make_acsm_raw(6), resolution_minutes = 60)
  expect_equal(unique(full$sample_datetime), t0)
  expect_equal(full$value[full$parameter == "org"], mean(1:6))

  partial <- acsm_aggregate_df(make_acsm_raw(5), resolution_minutes = 60)
  expect_equal(nrow(partial), 0)
})

test_that("acsm_aggregate_df accepts coarser resolutions, e.g. 2 hours", {
  raw <- tibble::tibble(
    sample_datetime = t0 + 600 * (0:11),
    org = 1, so4 = 1, nh4 = 1, no3 = 1, chl = 1
  )
  res <- acsm_aggregate_df(raw, resolution_minutes = 120)
  expect_equal(unique(res$sample_datetime), t0)
  expect_equal(nrow(res), 5)
})

test_that("acsm_aggregate_df filters to the requested parameters", {
  res <- acsm_aggregate_df(make_acsm_raw(), parameters = c("org", "so4"))
  expect_setequal(res$parameter, c("org", "so4"))
})

test_that("acsm_aggregate_df ignores NAs when averaging", {
  res <- acsm_aggregate_df(make_acsm_raw(org = c(1, NA, 3, 4, 5, 6))) |>
    filter(parameter == "org", sample_datetime == t0)
  expect_equal(res$value, mean(c(1, 3)))
})

test_that("acsm_aggregate_df ignores unrelated columns", {
  raw <- make_acsm_raw() |> mutate(site_code = "A", extra = 99)
  expect_setequal(acsm_aggregate_df(raw)$parameter,
                  c("org", "so4", "nh4", "no3", "chl"))
})


# xact_aggregate_df() ------------------------------------------------------

# Hourly Xact data over 4 hours with two bulk elements (Fe, Ca) and the three
# choice elements (Al, Si, Cl).
make_xact_raw <- function(hours = 0:3) {
  tidyr::expand_grid(
    sample_datetime = t0 + 3600 * hours,
    element = c("Fe", "Ca", "Al", "Si", "Cl")
  ) |>
    mutate(value = unname(c(Fe = 1, Ca = 2, Al = 5, Si = 7, Cl = 11)[element]))
}

test_that("xact_aggregate_df returns long format with a 'parameter' column", {
  res <- xact_aggregate_df(make_xact_raw(), "SiteA")
  expect_named(res, c("sample_datetime", "parameter", "value"))
})

test_that("xact_aggregate_df sums non-choice elements into 'bulk' and keeps choice elements", {
  res <- xact_aggregate_df(make_xact_raw(), "SiteA")
  expect_setequal(res$parameter, c("bulk", "Al", "Si", "Cl"))
  expect_equal(res$value[res$parameter == "bulk"], 3)   # Fe + Ca
  expect_equal(res$value[res$parameter == "Al"], 5)
  expect_equal(res$value[res$parameter == "Cl"], 11)
})

test_that("xact_aggregate_df bins to the requested number of hours", {
  res <- xact_aggregate_df(make_xact_raw(0:7), "SiteA", resolution_hours = 4)
  expect_equal(sort(unique(res$sample_datetime)), t0 + 3600 * c(0, 4))
})

test_that("xact_aggregate_df respects custom choice_elements", {
  res <- xact_aggregate_df(make_xact_raw(), "SiteA", choice_elements = "Fe")
  expect_setequal(res$parameter, c("bulk", "Fe"))
  expect_equal(res$value[res$parameter == "bulk"], 2 + 5 + 7 + 11)
})

test_that("xact_aggregate_df requires a measurement every hour for urban sites", {
  # 4-hour bin needs >= 4 samples at an urban site; only 3 here
  res <- xact_aggregate_df(make_xact_raw(0:2), "SiteA", resolution_hours = 4)
  expect_equal(nrow(res), 0)
})

test_that("xact_aggregate_df only requires one measurement per 4 hours at rural sites", {
  res <- xact_aggregate_df(make_xact_raw(0), "JoshuaTree", resolution_hours = 4)
  expect_setequal(res$parameter, c("bulk", "Al", "Si", "Cl"))
  expect_equal(unique(res$sample_datetime), t0)

  urban <- xact_aggregate_df(make_xact_raw(0), "SiteA", resolution_hours = 4)
  expect_equal(nrow(urban), 0)
})

test_that("xact_aggregate_df treats every RURAL site as rural", {
  for (site in RURAL) {
    res <- xact_aggregate_df(make_xact_raw(0), site, resolution_hours = 4)
    expect_gt(nrow(res), 0)
  }
})

test_that("xact_aggregate_df averages choice elements within a bin", {
  raw <- make_xact_raw() |>
    mutate(value = if_else(element == "Al",
                           as.numeric(lubridate::hour(sample_datetime)), value))
  res <- xact_aggregate_df(raw, "SiteA")
  expect_equal(res$value[res$parameter == "Al"], mean(0:3))
})

test_that("xact_aggregate_df ignores NAs when summing bulk elements", {
  raw <- make_xact_raw()
  raw$value[raw$element == "Fe" & raw$sample_datetime == t0] <- NA
  res <- xact_aggregate_df(raw, "SiteA")
  # hour 0 bulk = Ca only (2); hours 1-3 bulk = 3 -> mean = (2 + 3 * 3) / 4
  expect_equal(res$value[res$parameter == "bulk"], (2 + 9) / 4)
})
