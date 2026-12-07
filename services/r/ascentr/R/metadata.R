# tools for producing text metadata


#' Build the basic metadata text common to all instruments
#'
#' Assembles the portion of an export's metadata text that is common across
#' instruments: site name, instrument description, data level, time period,
#' the ASCENT data policy, PI contacts, site information, and the package
#' version used for processing. Instrument-specific field descriptions are
#' added separately by each instrument's own metadata function (e.g.,
#' [acsm_metadata()], [xact_metadata()]).
#'
#' @param site ASCENT site code
#' @param instrument Instrument name: one of `"Xact"`, `"SMPS"`, `"AE33"`,
#'   or `"ACSM"`
#' @param start_dt Start date/datetime (inclusive) of the requested range
#' @param end_dt End date (inclusive) of the requested range
#' @param level Data level: one of `"0"`, `"1"`, `"1a"`, `"1b"`, `"2"`, or
#'   `"2N"`
#' @param con A database connection, as returned by [get_db_connection()]
#'
#' @returns A single string containing the formatted basic metadata text
#' @export
#'
#' @examples
basic_metadata <- function(site, instrument, start_dt, end_dt, level, con) {

  site_info <- tbl(con, I("common.sites")) |>
    filter(site_code == site) |>
    collect()
  
  if (nrow(site_info) == 0) {
    stop(site, " not found in sites table")
  }
 
  instrument_description <- switch(instrument,
                                   "Xact" = "Cooper Xact 625 Ambient Metals Monitor",
                                   "SMPS" = "TSI Scanning Mobility Particle Sizer (SMPS) Model 3938",
                                   "AE33" = "Magee Aethalometer Model AE33",
                                   "ACSM" = "Aerodyne Time-of-Flight Aerosol Chemical Speciation Monitor (TOF-ACSM)")
  
  doi <- switch(instrument,
                "Xact" = "DOI: 10.5065/52Y1-P893",
                "SMPS" = "DOI: 10.5065/14HK-Y327",
                "AE33" = "DOI: 10.5065/KAT3-2Z83",
                "ACSM" = "DOI: 10.5065/0BRS-XQ16")

  level_txt <- switch(level,
                  "0" = "Level 0. Raw instrument data",
                  "1" = "Level 1. Preliminary, unvalidated data in native time resolution as acquired in real time with automated quality control checks applied.",
                  "1a" = "Level 1a. Preliminary, unvalidated data in native time resolution as acquired in real time.",
                  "1b" = "Level 1b. Preliminary, unvalidated data in native time resolution as acquired in real time with automated quality control checks applied.",
                  "2" = "Level 2. Delivered, validated data in hourly resolution and standard atmospheric conditions.",
                  "2N" = "Level 2. Delivered, validated data in native instrument resolution and standard atmospheric conditions.",
                  "3" = "Level 3. Delivered, validated, value-added data in hourly resolution and standard atmospheric conditions.")

  policy_path <- system.file("data_policy.txt", package="ascentr")
  data_policy <- paste(readLines(policy_path), collapse = "\n")

  site_pi <- paste0(site_info$site_contact, " (", site_info$contact_email, ")")
  if (level == "3" & instrument == "ACSM") {
    contacts <- glue::glue("ASCENT PI: Nga Lee (Sally) Ng (ng@caltech.edu)\n",
                           "Site PI: {site_pi}\n",
                           "co-PI, FTIR/ACSM project: Ann Dillner (amdillner@ucdavis.edu)")    
  } else {
    contacts <- glue::glue("ASCENT PI: Nga Lee (Sally) Ng (ng@caltech.edu)\n",
                           "Site PI: {site_pi}")
  }
  
  
  # Hack to add Roya as an additional site PI for Joshua Tree
  if (site == "JoshuaTree") {
    contacts <- paste0(contacts, " and Roya Bahreini (roya.bahreini@ucr.edu)")
  }

  # Get the software version
  software_version <- paste(packageVersion('ascentr'), sep= '.')
  
  metadata_text <- glue::glue("ASCENT Site: {site_info$site_name}\n",
                        "Instrument: {instrument_description}\n",
                        "{doi}\n",
                        "Data Level: {level_txt}\n",
                        "Time Period: {start_dt} - {end_dt}\n",
                        "\n",
                        "ASCENT Data Policy\n",
                        "{data_policy}\n",
                        "\n",
                        "Contacts\n",
                        "{contacts}\n",
                        "\n",
                        "Site Information\n",
                        "ASCENT Site Code: {site_info$site_code}\n",
                        "ASCENT Site Number: {site_info$site_number}\n",
                        "Coordinates: ({site_info$longitude}, {site_info$latitude})\n",
                        "Elevation: {site_info$elevation} (m above mean sea level)\n",
                        "Time Zone: {site_info$timezone} (UTC {site_info$gmt_offset})\n",
                        "\n",
                        "ASCENT Data Processing Version\n",
                        "{software_version}\n",
                        "\n")

}

# Fields that appear on output for all instruments
common_fields <- function(level) {

  if (level == "1a") {
    df <- tibble(param = c("site_number", "site_code", "sample_datetime_UTC",
                           "sample_analysis_id",  "site_record_id"),
                 unit = c(NA, NA, "UTC", NA, NA),
                 description = c("ASCENT site number",
                                "ASCENT site code",
                                "Datetime of sample start",
                                "An id that uniquely identifies this measurement in the respective table of the ASCENT database",
                                "An id that identifies this measurement in the respective table of the local site database")
    )
  }

  if (level == "1b") {
    df <- tibble(param = c("site_number", "site_code", "sample_datetime_UTC",
                           "sample_analysis_id",  "site_record_id", "qc_outcome",
                           "flag", "comment"),
                 unit = c(NA, NA, "UTC", NA, NA, NA, NA, NA),
                 description = c("ASCENT site number",
                                 "ASCENT site code",
                                 "Datetime of sample start",
                                 "An id that uniquely identifies this measurement in the respective table of the ASCENT database",
                                 "An id that identifies this measurement in the respective table of the local site database",
                                 "A quality control outcome 1-Good, 2-Not evaluated/unknown, 3-Questionable/suspect, 4-Bad/Invalid, 9-Missing",
                                 "Data quality flag(s) as defined by EBAS (ebas.nilu.no)",
                                 "Comment describing flagging details")
    )
  }

  df

}
