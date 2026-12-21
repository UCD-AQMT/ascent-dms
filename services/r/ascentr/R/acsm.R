
#' Retrieve raw ACSM sample analysis data for a site and time range
#'
#' Joins the ACSM sample analysis, diagnostic/calibration, mass loadings, and
#' TPS tables for a single site over a date range.
#'
#' @param site ASCENT site code
#' @param start_dt Start date/datetime (inclusive) of the requested range
#' @param end_dt End date (inclusive) of the requested range
#' @param con A database connection, as returned by [get_db_connection()]
#'
#' @returns A data frame of joined ACSM sample analysis records
#' @export
#'
#' @examples
#' @examples
acsm_l1a_df <- function(site, start_dt, end_dt, con) {

  acsm_sa <- tbl(con, I("acsm.sample_analysis"))
  diag_calib <- tbl(con, I("acsm.diag_calib"))
  mass_loadings <- tbl(con, I("acsm.mass_loadings"))
  tps <- tbl(con, I("acsm.tps"))
  sites <- tbl(con, I("common.sites"))

  # make sure to get the hours from the last day
  end_dt <- as.POSIXct(as.Date(end_dt) + 1, tz = "UTC")

  df <- acsm_sa |>
    inner_join(select(sites, site_number, site_code),
               by = "site_number") |>
    inner_join(select(mass_loadings, -id, -site_record_id),
               by = c("id"="sample_analysis_id")) |>
    inner_join(select(diag_calib, -id, -site_record_id),
               by = c("id"="sample_analysis_id")) |>
    inner_join(select(tps, -id, -site_record_id),
               by = c("id"="sample_analysis_id")) |>
    filter(site_code == site,
           start_date >= start_dt,
           start_date < end_dt) |>
    arrange(start_date) |>
    collect() |>
    rename(sample_analysis_id=id)
  
  # There have been cases of true duplicates in the database - take only the highest id
  dups <- find_duplicates(df, "start_date")
  if (nrow(dups) > 0) {
    warning("Duplicate records in ACSM sample_analysis table: ", site, " - ", start_dt)
    df <- df |>
      group_by(start_date) |>
      arrange(desc(sample_analysis_id)) |>
      slice(1) |>
      ungroup()
  }
  
  return(df)

  # Get dryer stats separately

}

dryerstats_df <- function(site, start_dt, end_dt, con) {

  dryer_stats <- tbl(con, I("acsm.dryer_stats"))
  sites <- tbl(con, I("common.sites"))

  df <- dryer_stats |>
    inner_join(select(sites, site_number, site_code),
               by = "site_number") |>
    filter(site_code == site,
           datetime >= start_dt,
           datetime < end_dt) |>
    arrange(datetime) |>
    collect()


}

#' Build ACSM Level 1a data
#'
#' Retrieves raw ACSM data, attaches units, converts pressures to Pa, renames
#' fields with unit suffixes, and builds a matching metadata field
#' description table.
#'
#' @param site ASCENT site code
#' @param start_dt Start date/datetime (inclusive) of the requested range
#' @param end_dt End date (inclusive) of the requested range
#' @param con A database connection, as returned by [get_db_connection()]
#'
#' @returns A list with `df` (the Level 1a data frame) and `mdf` (a data
#'   frame of field descriptions used to build export metadata)
#' @export
#'
#' @examples
#' @examples
acsm_l1a <- function(site, start_dt, end_dt, con) {

  df <- acsm_l1a_df(site, start_dt, end_dt, con) |>
    rename(sample_datetime_UTC=start_date,
           sample_datetime_end_UTC=stop_date) |>
    select(-year, -start_doy, -stop_doy)

  params <- tbl(con, I("acsm.params")) |>
    collect()

  # Need to add some custom units if they don't already exist
  try_units <- purrr::possibly(units::set_units)
  unit_check <- try_units(1, ions)
  if (is.null(unit_check)) {
    units::install_unit("ions", def = "unitless")
  }

  # Make sure degrees and percents aren't converted to symbols
  units::units_options(auto_convert_names_to_symbols = FALSE)

  # Make df unit aware and convert to the desired units
  df_fields <- tibble(param = colnames(df)) |>
    left_join(params, by = "param")
  dfu <- purrr::map(colnames(df), \(x) attach_units(x, df, df_fields)) |>
    purrr::list_cbind()

  # Pressures to Pa
  dfu <- dfu |>
    mutate(across(c(press_ioniser, press_inlet), ~units::set_units(.x, Pa)))

  # Add units to field names
  unit_suffix <- purrr::map(dfu, get_unit_suffix)
  unit_parens <- purrr::map(dfu, get_unit_paren)
  new_colnames <- paste0(colnames(dfu), unit_suffix)

  # A few of these already have units in the name, which is awkward. Fix these here.
  replace_me <- which(new_colnames %in% c("flow_ccs_cm3_s", "ie_ionspg_ions_pg",
                                          "fore_pc_percent", "heater_v_V",
                                          "filament_v_V"))
  new_colnames <- replace(new_colnames, replace_me, c("flow_cm3_s", "ie_ions_pg",
                                                      "fore_percent", "heater_V",
                                                      "filament_V"))
  colnames(dfu) <- new_colnames

  # Create field descriptions for metadata
  common <- common_fields("1a") |>
    mutate(common_export_description = if_else(is.na(unit), description,
                                               paste0(description, " (", unit, ")"))) |>
    select(param, common_export_description)
  acsm_extra <- tibble(param = c("sample_datetime_end_UTC"),
                       common_export_description = c("End time of sample (UTC)"))
  common <- bind_rows(common, acsm_extra)

  output_fields <- tibble(param = colnames(dfu)) |>
    left_join(params, by = "param")

  metadata_fields <- df_fields |>
    left_join(common, by = "param") |>
    mutate(export_fieldname = new_colnames,
           export_description = if_else(is.na(description), common_export_description,
                                        paste0(description, unit_parens))) |>
    select(param, export_fieldname, export_description)

  # Duplicate check
  dups <- find_duplicates(dfu, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("ASCM data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }
  
  return(list(df=dfu, mdf=metadata_fields))

}

#' Build ACSM metadata text
#'
#' Assembles the text metadata file that accompanies an ACSM data export,
#' including basic site/instrument metadata and field descriptions
#' appropriate to the requested data level.
#'
#' @param site ASCENT site code
#' @param start_dt Start date/datetime (inclusive) of the requested range
#' @param end_dt End date (inclusive) of the requested range
#' @param con A database connection, as returned by [get_db_connection()]
#' @param metadata_fields Optional data frame of field descriptions (as
#'   returned in the `mdf` element of [acsm_l1a()] or [acsm_l1b()]) used for
#'   levels `"1a"` and `"1b"`. If `NULL`, it is computed from `site`,
#'   `start_dt`, and `end_dt`
#' @param level Data level: one of `"1a"`, `"1b"`, `"2"`, or `"2N"`
#'
#' @returns A single string containing the formatted metadata text
#' @export
#'
#' @examples
acsm_metadata <- function(site, start_dt, end_dt, con, metadata_fields = NULL, level) {

  if (!level %in% c("1a", "1b", "2", "2N", "3")) {
    stop("level must be one of '1a', '1b', '2', '3', or '2N'")
  }

  # basic metadata
  basic <- basic_metadata(site, "ACSM", start_dt, end_dt, level = level, con = con)

  # If the metadata fields aren't provided, get them
  if (level %in% c("2", "2N", "3")) {
    template <- switch(level,
                       "2" = "acsm_l2_field_descriptions.txt",
                       "2N" = "acsm_l2N_field_descriptions.txt",
                       "3" = "acsm_l3_field_descriptions.txt")
    fields_path <- system.file(template, package="ascentr")
    field_descriptions <- paste(readLines(fields_path), collapse = "\n")
  
  } else {
    if (is.null(metadata_fields)) {
      if (level == "1a") {
        metadata_fields <- acsm_l1a(site, start_dt, end_dt, con)$mdf
        m <- metadata_fields |>
          mutate(field_text = paste0(export_fieldname, ": ", export_description))
        field_descriptions <- paste(m$field_text, collapse = "\n")
      } else if (level == "1b") {
        metadata_fields <- acsm_l1b(site, start_dt, end_dt, con)$mdf
        m <- metadata_fields |>
          mutate(field_text = paste0(export_fieldname, ": ", export_description))
        field_descriptions <- paste(m$field_text, collapse = "\n")
      } 
    } else {
      m <- metadata_fields |>
        mutate(field_text = paste0(export_fieldname, ": ", export_description))
      field_descriptions <- paste(m$field_text, collapse = "\n")
    }
  }
  

  if (level %in% c("2", "2N", "3")) {
    # Need statement on processing. Not sure how we'll do this in the future
    statements_path <- system.file("ACSM IE_CDCE statements.csv",
                                   package = "ascentr")
    statements <- read.csv(statements_path)
    site_num <- tbl(con, I("common.sites")) |>
      filter(site_code == site) |>
      pull(site_number)
    statements <- statements |>
      filter(site_number == site_num)
  
    ie <- statements$Revised.Statement.for.IE..RIE
    ce <- statements$Revised.Statement.for.CE
  
    stp <- paste("Data converted to ASCENT STP (0 C and 101325 Pa) assuming hydrostatic pressure (scale height of 7.4 km) and sampling temperature of 25 C.\n",
                 "STP conversion factor for site = ", round(acsm_stp(site, con), 3))
    
    precision <- paste("Reported precisions for each species are the propagated",
                       "uncertainties of Poisson's counting statistics of the",
                       "corresponding open and closed spectra, as described in",
                       "Ng et al. (AST, 2011) and Ulbrich et al. (ACP, 2009).")
    
    if (level == "3") {
      
      ftir <- paste("Nine chemically relevant ACSM organics m/z values  (29, 43, 44, 55, 57, 60, 69, 71, 73)",
                    "were calibrated to five organic functional groups to predict hourly carboxylic acid (COOH),",
                    "non-acid carbonyl (naCO), total carbonyl (CO), alcohol (aOH), and alkane (aCH) from the",
                    "ACSM data in Atlanta.  The sum of COOH, naCO, aOH and aCH is reported as",
                    "organics_FTIR_STP_ug_m3.\n",
                    "Data from April 2023 through July 2024 at the Atlanta site was used for the calibration.",
                    "Functional groups were measured by Fourier Transform Infrared spectroscopy analysis of",
                    "PTFE (Teflon) filter samples collected at the Atlanta IMPROVE network",
                    "(https://vista.cira.colostate.edu/Improve/improve-program/) site which is collocated with",
                    "the ASCENT site.  The ACSM data were averaged over the 24-hours period of filter sample collection.",
                    "The resulting parameterizations will be published in the submitted manuscript",
                    "Mao et al., Organic Functional Group Measurements from TOF-ACSM Using FTIR-Calibrated Models at the Atlanta ASCENT site.")
      
      
      out <- glue::glue("{basic}\n",
                        "\n",
                        "Data Processing Details\n",
                        "{clean_paste(c(stp, precision, ie, ce), collapse = '\n')}",
                        "\n\n",
                        "Functional Group Prediction Details\n",
                        "{ftir}",
                        "\n\n",
                        "Field Descriptions\n",
                        "{field_descriptions}",
      )
    } else {
      out <- glue::glue("{basic}\n",
                        "\n",
                        "Data Processing Details\n",
                        "{clean_paste(c(stp, precision, ie, ce), collapse = '\n')}",
                        "\n\n",
                        "Field Descriptions\n",
                        "{field_descriptions}",
      )
      
    }
    
    
  } else {
    out <- glue::glue("{basic}\n",
               "\n",
               "Field Descriptions\n",
               "{field_descriptions}")
  }
  
  out  

}

#' Build ACSM Level 1b data
#'
#' Builds ACSM Level 1a data and applies automated QC checks, adding
#' `qc_outcome`, `flag`, and `comment` fields.
#'
#' @param site ASCENT site code
#' @param start_dt Start date/datetime (inclusive) of the requested range
#' @param end_dt End date (inclusive) of the requested range
#' @param con A database connection, as returned by [get_db_connection()]
#'
#' @returns A list with `df` (the Level 1b data frame) and `mdf` (a data
#'   frame of field descriptions used to build export metadata)
#' @export
#'
#' @examples
acsm_l1b <- function(site, start_dt, end_dt, con) {
  
  l1a <- acsm_l1a(site, start_dt, end_dt, con)
  df <- l1a$df
  
  # Reported start time is actually the start of the last minute-long sample in a set of
  # 10. The end time is usually more accurate, but is buggy and sometimes just wrong. For
  # 10 minute sampling, subtract 560 seconds to be more aligned to the hdf file
  df <- df |>
    mutate(sample_datetime_UTC = sample_datetime_UTC - 560)

  autoqc <- acsm_autoqc(df)
  
  res <- df |>
    left_join(autoqc, by = "sample_datetime_UTC") |>
    mutate(qc_outcome = if_else(is.na(qc_outcome), 1, qc_outcome))
  
  l1b_fields <- tibble(param = c("qc_outcome", "flag", "comment"),
                       export_fieldname = c("qc_outcome", "flag", "comment"),
                       export_description = c("A quality control outcome 1-Good, 2-Not evaluated/unknown, 3-Questionable/suspect, 4-Bad/Invalid, 9-Missing",
                                              "Data quality flag(s) as defined by EBAS (ebas.nilu.no)",
                                              "Comment describing flagging details"))
  
  mdf <- l1a$mdf |>
    bind_rows(l1b_fields)

  # Duplicate check
  dups <- find_duplicates(res, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("ASCM data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }
  
  list(df=res, mdf=mdf)
  
}

#' Apply auto-qc checks to ACSM L1a data and return a file for external merging with ACSM
#' HDF data in Igor. This process requires adjusting the time stamps to match.
#'
#' @param site ASCENT site code
#' @param start_dt Start date/datetime (inclusive) of the requested range
#' @param end_dt End date (inclusive) of the requested range
#' @param con A database connection, as returned by [get_db_connection()]
#'
#' @returns A data frame of auto-qc outcomes with an added `igor_time` column
#'   (seconds since 1904-01-01, matching Igor's time format) for merging with
#'   ACSM HDF data in Igor
#' @export
#'
#' @examples
acsm_autoqc_file <- function(site, start_dt, end_dt, con) {
  
  l1a <- acsm_l1a(site, start_dt, end_dt, con)
  df <- l1a$df
  
  # timestamp in the text file we ingest is of by 600 s because it is the start/stop time
  # of the final sample in the full 10 minute measurement so need to correct to match with
  # data we are getting from the hdf
  df <- df |>
    mutate(sample_datetime_UTC = sample_datetime_UTC - 540,
           sample_datetime_end_UTC = sample_datetime_end_UTC - 600)

  res <- acsm_autoqc(df)
  
  # Igor time format is seconds since 1904-01-01 (!?)
  res <- res |>
    mutate(igor_time = as.numeric(difftime(sample_datetime_UTC,
                                           as.Date("1904-01-01", tz = "UTC"),
                                           units = "secs")))
  
  # Duplicate check
  dups <- find_duplicates(res, c("sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("ASCM auto-qc data with duplicate records:\n",
         paste(dups$sample_datetime_UTC, collapse = ", ")
    )
  }
  
  return(res)
  
}

#' ACSM auto-qc checks
#'
#' Applies automated quality control checks to ACSM Level 1a data, flagging
#' issues such as TPS failures, out-of-range heater temperature or current,
#' status/interlock errors, and low filament emission current.
#'
#' @param df An ACSM Level 1a data frame, as returned by the `df` element of
#'   [acsm_l1a()]
#'
#' @returns A data frame with one row per `sample_datetime_UTC`,
#'   containing the combined `qc_outcome`, `flag`, and `comment` for that
#'   sample
#' @export
#'
#' @examples
acsm_autoqc <- function(df) {
  
  # 10. TPS readings bad (do not consider other TPS flags when this is triggered)
  f10 <- df |>
    filter(interlock == -9999 | heater_pwm == -9999) |>
    select(sample_analysis_id, sample_datetime_UTC) |>
    mutate(flag = "659",
           qc_outcome = 4,
           comment = "659-TPS failure")
  
  df_invalid <- f10 |>
    select(sample_analysis_id)
  
  # 1. Heater (vaporizer) temp high
  temp_high <- units::set_units(625, degC)
  f1 <- df |>
    anti_join(df_invalid, by = "sample_analysis_id") |>
    filter(heater_t_degC > temp_high) |>
    select(sample_analysis_id, sample_datetime_UTC) |>
    mutate(flag = "659",
           qc_outcome = 4,
           comment = "659-High heater temperature")
  
  # 2. Heater (vaporizer) temp low
  temp_low <- units::set_units(575, degC)
  f2 <- df |>
    anti_join(df_invalid, by = "sample_analysis_id") |>
    filter(heater_t_degC < temp_low) |>
    select(sample_analysis_id, sample_datetime_UTC) |>
    mutate(flag = "660",
           qc_outcome = 3,
           comment = "660-Low heater temperature")
  
  # 3. Heater current low
  current_low <- units::set_units(1, A)
  f3 <- df |>
    anti_join(df_invalid, by = "sample_analysis_id") |>
    filter(heater_i_A < current_low) |>
    select(sample_analysis_id, sample_datetime_UTC) |>
    mutate(flag = "659",
           qc_outcome = 4,
           comment = "659-Low heater current")
  
  # 4. Heater current high
  current_high <- units::set_units(1.2, A)
  f4 <- df |>
    anti_join(df_invalid, by = "sample_analysis_id") |>
    filter(heater_i_A > current_high) |>
    select(sample_analysis_id, sample_datetime_UTC) |>
    mutate(flag = "659",
           qc_outcome = 4,
           comment = "659-High heater current")
  
  # 5. Status error
  f5 <- df |>
    anti_join(df_invalid, by = "sample_analysis_id") |>
    filter(status != 0) |>
    select(sample_analysis_id, sample_datetime_UTC) |>
    mutate(flag = "659",
           qc_outcome = 4,
           comment = "659-Critical operation error")
  
  # 6. Interlock error
  f6 <- df |>
    anti_join(df_invalid, by = "sample_analysis_id") |>
    filter(interlock != 0) |>
    select(sample_analysis_id, sample_datetime_UTC) |>
    mutate(flag = "659",
           qc_outcome = 4,
           comment = "659-Disruption in vacuum level")
  
  # 7. Low filament emission current
  filament_low <- units::set_units(0, A)
  f7 <- df |>
    anti_join(df_invalid, by = "sample_analysis_id") |>
    filter(filament_emm_A <= filament_low) |>
    select(sample_analysis_id, sample_datetime_UTC) |>
    mutate(flag = "659",
           qc_outcome = 4,
           comment = "659-Low filament emission current")
  
  res <- bind_rows(f1, f2, f3, f4, f5, f6, f7, f10)
  if (nrow(res) == 0) {
    return(tibble::tibble(
      sample_datetime_UTC = res$sample_datetime_UTC,  # zero-length, keeps POSIXct type
      qc_outcome = numeric(0),
      comment = character(0),
      flag = character(0)
    ))
  }
  
  res |>
    summarise(qc_outcome = max(qc_outcome),
              comment = paste(comment, collapse = "  :  "),
              flag = paste(sort(unique(flag)), collapse = ":"),
              .by = sample_datetime_UTC) |>
    arrange(sample_datetime_UTC)
  
}


#' Read and prepare ACSM Level 2 data from Igor export files
#'
#' Internal helper shared by [acsm_l2_from_files()] and
#' acsm_l2_native_from_files(). Reads the Igor-produced site files, applies
#' site metadata, converts to ASCENT STP, resolves manual QC flags, and
#' applies the RIE correction. Returns a native-resolution data frame ready
#' for either hourly averaging or direct export.
#'
#' @param site ASCENT site code
#' @param site_files Character vector of paths to Igor-produced ACSM csv
#'   files
#' @param con A database connection, as returned by [get_db_connection()]
#'
#' @returns A native-resolution data frame with STP-converted, RIE-corrected
#'   concentrations and resolved QC flags
#' @export
#'
#' @examples
acsm_l2_prepare_ <- function(site, site_files, con) {

  # ACSM-specific flags
  # 460A: "interference in sulfate suspected from high organic signal, contact PI" -> suspect
  available_flags <- tibble(manual_flag = c("111", "686", "659", "664", "460A"),
                            manual_qc_outcome = c(1, 9, 4, 4, 3))

  available_flags <- bind_rows(available_flags, common_manual_flags) |>
    distinct() |>
    rename(flag = manual_flag, qc_outcome = manual_qc_outcome)

  # Read files produced by sites using Igor code
  safe_read <- function(f) {
    df <- readr::read_csv(f, col_types = "nccddddddddddddddddddddddddddddddddd")
    prb <- vroom::problems(df)
    if (nrow(prb) > 0) {
      stop("Error reading file: ", f)
    }
    return(df)
  }

  df <- purrr::map(site_files, safe_read) |>
    purrr::list_rbind()

  # Igor time format is seconds since 1904-01-01 (!?)
  # Important to specify UTC when converting from numeric
  df <- df |>
    mutate(sample_datetime_UTC = as.POSIXct(timeW, origin = "1904-01-01", tz = "UTC"))

  # Get site number and elevation from db
  site_info <- tbl(con, I("common.sites")) |>
    filter(site_code == site) |>
    select(site_number, elevation) |>
    collect()

  site_number <- site_info$site_number

  if (length(site_number) != 1) {
    stop(site, " is not a valid site_code")
  }

  # Add common fields
  df <- df |>
    mutate(site_code = site,
           site_number = site_number,
           flag = as.character(flag))

  # Convert to ASCENT STP (0 C, 101325 Pa) assuming hydrostatic pressure from
  # site altitude and trailer temp of 25 C
  stp_fact <- acsm_stp(site, con)

  df <- df |>
    mutate(stp_factor = stp_fact,
           across(Org:OOA, ~.x * stp_fact))

  # The output includes composite flags, and some are overrides. For example,
  # 659:111 means a scan flagged bad was changed to valid.
  df_flagged <- filter(df, !is.na(flag))
  df_unflagged <- setdiff(df, df_flagged)
  all_flags <- stringr::str_split(df_flagged$flag, pattern = ":")

  # Check for unexpected flag values
  flags <- unique(unlist(all_flags))
  bad_flags <- any(!flags %in% available_flags$flag)
  if (bad_flags) {
    bad <- flags[which(!flags %in% available_flags$flag)]
    msg <- paste(bad, collapse = ", ")
    stop("Unexpected flag value(s): ", msg)
  }

  # Resolve composite flags: qc_outcome is max, but 111 overrides all others.
  resolve_acsm_flags <- function(x) {
    if (length(x) == 1) {
      flag <- x
      qc_outcome <- available_flags$qc_outcome[available_flags$flag == x]
    } else {
      if (any(x == "111")) {
        flag <- "111"
        qc_outcome <- 1
      } else {
        qc_outcome <- max(available_flags$qc_outcome[available_flags$flag %in% x])
        flag <- paste0(sort(x), collapse = ":")
      }
    }
    data.frame(flag, qc_outcome)
  }

  flags_outcomes <- purrr::map(all_flags, resolve_acsm_flags) |>
    purrr::list_rbind()

  df_flagged <- df_flagged |>
    mutate(flag = flags_outcomes$flag,
           qc_outcome = flags_outcomes$qc_outcome)
  df_unflagged <- df_unflagged |>
    mutate(qc_outcome = 1)

  df <- bind_rows(df_flagged, df_unflagged) |>
    arrange(sample_datetime_UTC)

  # As of June 2026, all fragment ions have RIE applied as a correction.
  # This will possibly be done upstream in future Igor processing.
  org_rie <- 1.4
  no3_rie <- 1.05
  df <- df |>
    mutate(across(c(m29, m43, m44, m55, m57, m60, m69, m71, m73), ~ .x / org_rie),
           across(c(NO3_30, NO3_46), ~ .x / no3_rie))

  df
}

# max() that returns NA instead of warning (and returning -Inf) for empty input.
# dplyr evaluates summaries on zero-length input to determine the result type,
# so a plain max() warns whenever a set of hours is empty.
max_or_na <- function(x) {
  if (length(x) == 0) NA_real_ else max(x)
}

# Column renaming shared by both export functions
.acsm_l2_rename <- c(
  organics_STP_ug_m3        = "Org",
  sulfate_STP_ug_m3         = "SO4",
  nitrate_STP_ug_m3         = "NO3",
  ammonium_STP_ug_m3        = "NH4",
  chloride_STP_ug_m3        = "Chl",
  organics_precision_STP_ug_m3 = "Org_err",
  sulfate_precision_STP_ug_m3  = "SO4_err",
  nitrate_precision_STP_ug_m3  = "NO3_err",
  ammonium_precision_STP_ug_m3 = "NH4_err",
  chloride_precision_STP_ug_m3 = "Chl_err",
  org_mz29_STP_ug_m3  = "m29",
  org_mz43_STP_ug_m3  = "m43",
  org_mz44_STP_ug_m3  = "m44",
  org_mz55_STP_ug_m3  = "m55",
  org_mz57_STP_ug_m3  = "m57",
  org_mz60_STP_ug_m3  = "m60",
  org_mz69_STP_ug_m3  = "m69",
  org_mz71_STP_ug_m3  = "m71",
  org_mz73_STP_ug_m3  = "m73",
  no3_mz30_STP_ug_m3  = "NO3_30",
  no3_mz46_STP_ug_m3  = "NO3_46",
  hoa_STP_ug_m3       = "HOA",
  ooa_STP_ug_m3       = "OOA"
)

#' Build ACSM Level 2 hourly-averaged data from Igor export files
#'
#' Reads and prepares native-resolution ACSM data via [acsm_l2_prepare_()],
#' then averages to hourly values. ACSM samples every 10 minutes (6 per
#' hour); an hour is only reportable if at least 3 valid (QC-passing)
#' samples are available. Hours with too few valid samples, or with no
#' valid samples at all, are flagged 391 ("Data completeness less than
#' 50%"). Flags and comments across samples within an hour are recomposed
#' via [recompose_flags()], and the worst-case (max) QC outcome for the
#' hour is retained.
#'
#' @param site ASCENT site code
#' @param site_files Character vector of paths to Igor-produced ACSM csv
#'   files
#' @param con A database connection, as returned by [get_db_connection()]
#'
#' @returns An hourly-averaged data frame with STP-converted, RIE-corrected
#'   concentrations, sample counts, and resolved QC flags, ready for L2
#'   export. Returns `NULL` (with a warning) if no valid hours are found.
#' @export
#'
#' @examples
acsm_l2_from_files <- function(site, site_files, con) {

  df <- acsm_l2_prepare_(site, site_files, con)

  # Average to hourly. ACSM samples every 10 minutes (6 per hour);
  # require at least 3 valid samples for a reportable hourly value.
  df <- df |>
    mutate(sample_hour_UTC = lubridate::floor_date(sample_datetime_UTC, "1 hour"))

  samples_required <- 3
  hourly_counts <- df |>
    mutate(valid = if_else(qc_outcome < 4, "valid", "invalid")) |>
    summarise(count = n(),
              .by = c(sample_hour_UTC, valid)) |>
    tidyr::pivot_wider(names_from = valid, values_from = count)

  # pivot_wider() only creates a column for categories that occur. If no sample
  # in the data is valid there is no `valid` column, so add it (all NA).
  if (!"valid" %in% names(hourly_counts)) {
    hourly_counts$valid <- NA_integer_
  }

  valid_hours   <- hourly_counts |> filter(valid >= samples_required)
  invalid_hours <- setdiff(hourly_counts, valid_hours)

  # Summarise valid hours
  data_hourly_valid <- df |>
    filter(sample_hour_UTC %in% valid_hours$sample_hour_UTC) |>
    filter(qc_outcome < 4) |>
    summarise(across(c(Org, SO4, NH4, NO3, Chl), ~mean(.x, na.rm = TRUE)),
              across(starts_with("m"), ~mean(.x, na.rm = TRUE)),
              across(c(NO3_30, NO3_46, HOA, OOA), ~mean(.x, na.rm = TRUE)),
              across(ends_with("err"), ~sqrt(sum(.x^2))),
              .by = sample_hour_UTC)

  # recompose_flags() returns a logical NA when there are no flags; cast so the
  # column type is always character, including when there are zero rows.
  flags_hourly_valid <- df |>
    filter(sample_hour_UTC %in% valid_hours$sample_hour_UTC) |>
    filter(qc_outcome < 4) |>
    select(site_number, site_code, sample_hour_UTC, qc_outcome, flag, comment) |>
    summarise(site_number = first(site_number),
              site_code   = first(site_code),
              qc_outcome  = max_or_na(qc_outcome),
              flag        = as.character(recompose_flags(flag)),
              comment     = as.character(recompose_flags(comment)),
              .by = sample_hour_UTC)

  df_valid <- flags_hourly_valid |>
    left_join(select(valid_hours, sample_hour_UTC, sample_count = valid),
              by = "sample_hour_UTC") |>
    left_join(data_hourly_valid, by = "sample_hour_UTC")

  if (nrow(df_valid) == 0) {
    warning("No valid hours for ", site, "\nreturning null.")
    return(NULL)
  }

  # Invalid hours: hours with too few samples or all-bad QC get flagged 391
  flags_hourly_invalid <- df |>
    filter(sample_hour_UTC %in% invalid_hours$sample_hour_UTC) |>
    select(site_number, site_code, sample_hour_UTC, qc_outcome, flag, comment) |>
    summarise(site_number = first(site_number),
              site_code   = first(site_code),
              qc_outcome  = max_or_na(qc_outcome),
              flag        = as.character(recompose_flags(flag)),
              comment     = as.character(recompose_flags(comment)),
              .by = sample_hour_UTC) |>
    left_join(select(invalid_hours, sample_hour_UTC, sample_count = valid),
              by = "sample_hour_UTC")

  if (nrow(flags_hourly_invalid) > 0) {
    flags_hourly_invalid <- flags_hourly_invalid |>
      mutate(flag       = if_else(qc_outcome < 4, "391", flag),
             comment    = if_else(qc_outcome < 4, "391-Data completeness less than 50%", comment),
             qc_outcome = if_else(qc_outcome < 4, 9, qc_outcome))
  }

  result <- bind_rows(df_valid, flags_hourly_invalid) |>
    arrange(sample_hour_UTC) |>
    rename(sample_datetime_UTC = sample_hour_UTC)

  # Duplicate check
  dups <- find_duplicates(result, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("ASCM data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }
  
  # Rearrange and rename for final export
  result |>
    select(site_number, site_code, sample_datetime_UTC, sample_count,
           all_of(.acsm_l2_rename),
           qc_outcome, flag, comment)
}

#' Build ACSM Level 2 native-resolution data from Igor export files
#'
#' Reads and prepares native-resolution ACSM data via [acsm_l2_prepare_()]
#' and returns it directly, without hourly averaging. Retains additional
#' RIE and calibration columns not included in the hourly-averaged export
#' from [acsm_l2_from_files()].
#'
#' @param site ASCENT site code
#' @param site_files Character vector of paths to Igor-produced ACSM csv
#'   files
#' @param con A database connection, as returned by [get_db_connection()]
#'
#' @returns A native-resolution data frame with STP-converted, RIE-corrected
#'   concentrations, RIE and calibration columns, and resolved QC flags,
#'   ready for L2 native export.
#' @export
#'
#' @examples
acsm_l2_native_from_files <- function(site, site_files, con) {

  result <- acsm_l2_prepare_(site, site_files, con)

  # Rearrange and rename for final export
  result <- result |>
    select(site_number, site_code, sample_datetime_UTC,
           all_of(.acsm_l2_rename),
           RIE_Org, RIE_SO4, RIE_NH4, RIE_NO3, RIE_Chl,
           AB_total, ABref, flowref, IE_ionspg, CE_applied,
           qc_outcome, flag, comment)
  
  # Strip values for all invalid data
  result <- result |>
    mutate(across(organics_STP_ug_m3:ooa_STP_ug_m3, 
                  ~if_else(qc_outcome >= 4, NA, .x)))
  
  # Duplicate check
  dups <- find_duplicates(result, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("ASCM data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }
  
  return(result)
  
}


acsm_l3_from_files <- function(site = "SouthDeKalb", l2_file) {
  
  # read the zip file
  l2 <- open_zip(l2_file)
  if (nrow(l2) == 0) {
    stop("No data in ", l2_file)
  }
  
  
  # Load FG calibrations and calculate functional groups
  fg_path <- system.file("FG_calibrations.csv", package="ascentr")
  fg_cals <- read.csv(fg_path, stringsAsFactors = FALSE)
  
  fg_expressions <- fg_equation(site, fg_cals)
  
  df <- l2 |>
    mutate(!!!fg_expressions,
           .before = qc_outcome) |>
    mutate(OM = COOH + naCO + aOH + aCH,
           .before = qc_outcome)

  
  # Rename FG fields
  df <- df |>
    rename(COOH_STP_ug_m3=COOH,
           naCO_STP_ug_m3=naCO,
           CO_STP_ug_m3=CO,
           aOH_STP_ug_m3=aOH,
           aCH_STP_ug_m3=aCH,
           organics_FTIR_STP_ug_m3=OM)
  
  # Duplicate check
  dups <- find_duplicates(df, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("ASCM data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }
  
  return(df)
  

}

# Generate the calibration equation for each FG for this site
fg_equation <- function(site_in, fg_cals) {
  
  df <- filter(fg_cals, site == site_in) |>
    mutate(term = if_else(term == "int", term, 
                          paste("org", term, "STP_ug_m3", sep = "_")),
           termc = if_else(term == "int", as.character(value),
                           paste(as.character(value), term, sep = " * "))) |>
    summarise(eqn = paste(termc, collapse = " + "),
              .by = parameter)
  
  # Convert the created strings to a list of expressions
  fg_expressions <- df |>
    with(setNames(rlang::parse_exprs(eqn), parameter))
  
}



## Need to convert values to ASCENT STP (1 atm, 0C) assuming hydrostatic pressure from
## site altitude and trailer temp of 25C
# This cannot currently be done further upstream because of the external reprocessing

# This is the hydrostatic pressure equation
# P = P0 exp(-Z/H)
# Z = altitude of site
# H = scale height = RT/Mg ~ 7.4 km
acsm_stp <- function(site, con) {
  
    # Assumed scale height of 7.4 km per Seinfeld & Pandis
    H <- 7400
    Z <- tbl(con, I("common.sites")) |>
      filter(site_code == site) |>
      pull(elevation)
    
    # Standard pressure in Pa
    P_STP <- 101325
    P_sample <- P_STP * exp(-Z/H)  

    # ASCENT STP is 0 degress C
    T_STP <- 298.15
    
    # We assume a trailer temperature of 25 degrees C
    T_sample <- 298.15 + 25
    
    stp_factor <- (P_STP * T_sample) / (P_sample * T_STP)
    
}


