# Fixtures for Xact functions that query the database (xact_l1a_df(),
# xact_l1b(), xact_metadata()). Use with local_mock_tables() from
# helper-acsm_db.R.

# Synthetic xact.* tables: `n_samples` hourly samples, each with the elements
# in `elements`. Raw units are mmHg for pressures and degC for temperatures.
fake_xact_tables <- function(n_samples = 3, elements = c("S", "Fe", "Nb"),
                             site = "TestSite", version = "1.3.0.0",
                             version_start = as.POSIXct("2023-01-01", tz = "UTC"),
                             base = as.POSIXct("2024-01-01 00:00:00", tz = "UTC")) {
  sa_ids <- seq_len(n_samples)
  sa <- tibble::tibble(
    id = sa_ids, site_record_id = sa_ids, site_number = 1L,
    sample_datetime = base + 3600 * (sa_ids - 1),
    sample_type = 1L, alarm = 0L,
    pump_start_time = base + 3600 * (sa_ids - 1),
    sample_time = 60L, at = 20, sample = 20,
    bp = 760, tape = 600,
    flow_25 = 16.7, flow_act = 16.7, flow_std = 16.7, volume = 1000,
    tube = 30, enclosure = 25, filament = 3, sdd = -40, dpp = 40,
    rh = 30, wind = 2, wind_dir = 180
  )
  raw <- tidyr::expand_grid(sample_analysis_id = sa_ids, element = elements) |>
    dplyr::mutate(id = dplyr::row_number(), value = 10, uncertainty = 1)

  list(
    "common.sites" = fake_sites(site),
    "xact.sample_analysis" = sa,
    "xact.raw_measurements" = raw,
    "xact.env_params" = tibble::tibble(
      param = c("sample_time", "at", "sample", "bp", "tape", "flow_25",
                "flow_act", "flow_std", "volume", "tube", "enclosure",
                "filament", "sdd", "dpp", "rh", "wind", "wind_dir"),
      unit = c("min", "degC", "degC", "mmHg", "mmHg", "L/min", "L/min",
               "L/min", "L", "degC", "degC", "V", "degC", "degC", "percent",
               "m/s", "degrees"),
      description = paste("Description of", param)
    ),
    "xact.instrument_settings" = tibble::tibble(
      site_number = 1L, name = "xc_ver", value = version,
      start_date = version_start, end_date = as.POSIXct(NA)
    )
  )
}

xact_start <- as.POSIXct("2024-01-01", tz = "UTC")
xact_end <- as.POSIXct("2024-01-02", tz = "UTC")
