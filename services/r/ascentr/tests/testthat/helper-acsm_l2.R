
# Fixture helpers for acsm_l2_from_files() / acsm_l3_from_files() tests
#
# The Igor-produced ACSM csv has 1 numeric column (timeW, seconds since
# 1904-01-01), 2 character columns (flag, comment) and 33 numeric columns.
# Org:OOA must be contiguous because acsm_l2_prepare_() uses `across(Org:OOA)`.

ACSM_ORG_FRAGS <- c("m29", "m43", "m44", "m55", "m57", "m60", "m69", "m71", "m73")

# Igor epoch is 1904-01-01 UTC
igor_time <- function(x) {
  as.numeric(difftime(x, as.POSIXct("1904-01-01", tz = "UTC"), units = "secs"))
}

# Build fixture rows, one per sample (10 minute spacing by default).
# All concentrations are constant so expected hourly means are easy to compute.
acsm_scans <- function(start, n = 6, step_min = 10,
                       flag = NA_character_, comment = NA_character_,
                       Org = 2, SO4 = 3, NO3 = 4, NH4 = 5, Chl = 6,
                       err = 0.5, frag = 1.4, no3_frag = 1.05,
                       HOA = 1, OOA = 1) {
  times <- start + 60 * step_min * (seq_len(n) - 1)
  df <- tibble::tibble(
    timeW   = igor_time(times),
    flag    = as.character(rep_len(flag, n)),
    comment = as.character(rep_len(comment, n)),
    Org = Org, SO4 = SO4, NO3 = NO3, NH4 = NH4, Chl = Chl,
    Org_err = err, SO4_err = err, NO3_err = err, NH4_err = err, Chl_err = err
  )
  for (m in ACSM_ORG_FRAGS) df[[m]] <- frag
  df$NO3_30 <- no3_frag
  df$NO3_46 <- no3_frag
  df$HOA <- HOA
  df$OOA <- OOA
  df$RIE_Org <- 1.4
  df$RIE_SO4 <- 1.15
  df$RIE_NH4 <- 4
  df$RIE_NO3 <- 1.1
  df$RIE_Chl <- 1.3
  df$AB_total <- 1e6
  df$ABref <- 1e6
  df$flowref <- 3e-6
  df$IE_ionspg <- 1e-9
  df$CE_applied <- 0.5
  df
}

write_acsm_csv <- function(path, df) {
  readr::write_csv(df, path, na = "")
  path
}

# Stand-in for the sites table. Mocks dplyr::tbl() inside ascentr so code that
# queries common.sites works without a database.
local_mock_sites <- function(elevation = 0, site = "TestSite", site_number = 7L,
                             env = parent.frame()) {
  sites <- tibble::tibble(site_code = site, site_number = site_number,
                          elevation = elevation)
  testthat::local_mocked_bindings(tbl = function(src, from, ...) sites,
                                  .package = "ascentr", .env = env)
}

# ASCENT STP factor for a given elevation, using the formula documented in
# acsm_stp(): hydrostatic pressure with a 7.4 km scale height and a 25 C trailer.
expected_acsm_stp <- function(elevation) {
  exp(elevation / 7400) * ((298.15 + 25) / 298.15)
}

# Write an L2-style data frame as a zip containing one csv (+ a txt), as
# produced by export_zip(), without the Sys.sleep() it uses.
write_acsm_l2_zip <- function(path, df) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  csv <- file.path(dir, "acsm_l2.csv")
  txt <- file.path(dir, "acsm_l2.txt")
  writeLines("metadata", txt)
  utils::write.csv(format_dates(df), csv, na = "", row.names = FALSE)
  zip::zip(zipfile = path, files = c(txt, csv), mode = "cherry-pick")
  path
}
