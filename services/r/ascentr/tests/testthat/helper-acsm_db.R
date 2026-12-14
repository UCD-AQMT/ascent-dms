# Fixtures for ACSM functions that query the database (acsm_metadata(),
# acsm_diagnostics(), acsm_l1a(), ...). dplyr::tbl() is mocked inside ascentr to
# return in-memory data frames keyed by table name, so the dplyr verbs run
# locally instead of against Postgres.

local_mock_tables <- function(tables, env = parent.frame()) {
  testthat::local_mocked_bindings(
    tbl = function(src, from, ...) {
      key <- as.character(from)
      if (!key %in% names(tables)) stop("unmocked table: ", key)
      tables[[key]]
    },
    .package = "ascentr", .env = env
  )
}

fake_sites <- function(site = "TestSite", site_number = 1L, elevation = 100) {
  tibble::tibble(
    site_number = site_number, site_code = site, site_name = "Test Site",
    site_contact = "Pat Example", contact_email = "pat@example.org",
    longitude = -120.5, latitude = 38.5, elevation = elevation,
    timezone = "America/Los_Angeles", gmt_offset = -8
  )
}

# Synthetic acsm.* tables for `n` consecutive 10-minute samples, with an
# optional gap (in samples) inserted after sample `gap_after`.
fake_acsm_tables <- function(n = 40, site = "TestSite", gap_after = NULL,
                             gap = 30, status = 0) {
  start <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  step <- 600 * (seq_len(n) - 1)
  if (!is.null(gap_after)) step <- step + ifelse(seq_len(n) > gap_after, gap * 600, 0)
  ids <- seq_len(n)
  i <- ids - 1
  # calibration values change every 20 samples so there are several calib periods
  calib <- ids %/% 20

  list(
    "common.sites" = fake_sites(site),
    "acsm.sample_analysis" = tibble::tibble(
      id = ids, site_record_id = ids, site_number = 1L,
      start_date = start + step, stop_date = start + step + 600,
      status = rep_len(status, n), year = 2024L, start_doy = 1, stop_doy = 1
    ),
    "acsm.tps" = tibble::tibble(
      id = ids, site_record_id = ids, sample_analysis_id = ids,
      hb = 5 + 0.01 * i, filament_emm = 0.5 + 0.001 * i,
      heater_t = 600, heater_i = 1.1, heater_pwm = 50, interlock = 0
    ),
    "acsm.mass_loadings" = tibble::tibble(
      id = ids, site_record_id = ids, sample_analysis_id = ids,
      rie_nh4 = 4 + calib * 0.1, rie_so4 = 1.15 + calib * 0.01
    ),
    "acsm.diag_calib" = tibble::tibble(
      id = ids, site_record_id = ids, sample_analysis_id = ids,
      ie_ionspg = 1e-9 * (1 + calib), abref = 1e6 * (1 + calib * 0.1),
      ab_total = 1e6 + 100 * i, flow_ccs = 1.4
    )
  )
}

# Tables for acsm_l1a()/acsm_l1b(): adds the unit-bearing columns, the params
# lookup table, and keeps the column order that acsm_l1a() relies on when it
# renames the five columns that already carry units in their names.
fake_acsm_l1a_tables <- function(n = 6, ...) {
  tabs <- fake_acsm_tables(n = n, ...)
  ids <- seq_len(n)
  tabs[["acsm.diag_calib"]] <- tabs[["acsm.diag_calib"]] |>
    dplyr::mutate(fore_pc = 50, press_ioniser = 1e-6, press_inlet = 1.5) |>
    dplyr::select(id, site_record_id, sample_analysis_id, flow_ccs, ie_ionspg,
                  fore_pc, dplyr::everything())
  tabs[["acsm.tps"]] <- tabs[["acsm.tps"]] |>
    dplyr::mutate(heater_v = 5, filament_v = 6, heater_t = 600, heater_i = 1.1) |>
    dplyr::rename(heater_t_raw = heater_t) |>
    dplyr::mutate(heater_t = heater_t_raw) |>
    dplyr::select(-heater_t_raw)
  tabs[["acsm.params"]] <- tibble::tibble(
    param = c("flow_ccs", "ie_ionspg", "fore_pc", "heater_v", "filament_v",
              "heater_t", "heater_i", "filament_emm", "press_ioniser",
              "press_inlet", "hb"),
    unit = c("cm3/s", "ions/pg", "percent", "V", "V", "degC", "A", "A",
             "mbar", "mbar", "V"),
    description = paste("Description of", param)
  )
  tabs
}
