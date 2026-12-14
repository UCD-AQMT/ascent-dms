#' Build AE33 Level 1a data
#'
#' Retrieves raw AE33 measurements from InfluxDB, attaches units, converts BC
#' values and pressure to ASCENT standard units, attaches site info, and
#' renames fields with unit suffixes.
#'
#' @param site ASCENT site code
#' @param start_dt Start date (inclusive) of the requested range
#' @param end_dt End date (inclusive) of the requested range
#' @param con An InfluxDB client, as returned by [get_flux_client()]
#'
#' @returns A data frame of Level 1a AE33 data, or `NULL` if no data are
#'   available for the requested site and time range
#' @export
#'
#' @examples
ae33_l1a <- function(site, start_dt, end_dt, con) {

  df <- ae33_raw(site, start_dt, end_dt, con)

  if (is.null(df)) {
    warning("No AE33 data for ", site, " ", start_dt, " - ", end_dt)
    return(NULL)
  }

  # Assign units (based on what comes from the ae33_data_logger)

  # Make sure degrees and percents aren't converted to symbols
  units::units_options(auto_convert_names_to_symbols = FALSE)

  df <- df |>
    mutate(across(starts_with("EBC"), ~units::set_units(.x, μg/m3))) |>
    mutate(across(c("T_LED", "Tcntrl", "Tsupply"), ~units::set_units(.x, degC))) |>
    mutate(across(starts_with("flow"), ~units::set_units(.x, L/min))) |>
    mutate(reftemp = units::set_units(reftemp, K),
           BB = units::set_units(BB, percent),
           refpress = units::set_units(refpress, hPa))

  # Need to convert some units to ASCENT standard (ng/m3, Pa, C, LPM)
  df <- df |>
    mutate(across(starts_with("EBC"), ~units::set_units(.x, ng/m3))) |>
    mutate(refpress = units::set_units(refpress, Pa),
           reftemp = units::set_units(reftemp, degC))

  # Attach site info - hardcoded here until ae33 goes to postgres, which will require a
  # complete rewrite anyway
  sites <- tibble(site_code = c("LookRock", "Test", "DeltaJunction", "CheekaPeak",
                                "LosAngeles", "Rubidoux", "JoshuaTree", "Yellowstone",
                                "LaCasa", "Houston", "Lawrenceville", "QueensCollege",
                                "SouthDeKalb"),
                  site_number = c(12, 99, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11))
  site <- filter(sites, site_code == site)

  # Also add the fields that we will have (sample_analysis_id, site_record_id)
  df <- df |>
    mutate(site_number = site$site_number,
           site_code = site$site_code,
           sample_analysis_id = NA,
           site_record_id = NA)
  
  # In some cases, if the instrument is not running properly, some fields will be missing
  # from the output.
  if (!"att1_1" %in% names(df)) {
    df <- df |>
      mutate(att1_1 = NA,
             att1_2 = NA,
             att1_3 = NA,
             att1_4 = NA,
             att1_5 = NA,
             att1_6 = NA,
             att1_7 = NA,
             att2_1 = NA,
             att2_2 = NA,
             att2_3 = NA,
             att2_4 = NA,
             att2_5 = NA,
             att2_6 = NA,
             att2_7 = NA)
  }

  # arrange and name all fields -  Ignore unsupported EBAS flags
  df <- df |>
    select(site_number, site_code, sample_datetime_UTC=time, status=STinst,
           cont_status=STcnt, detect_status=STdet, led_status=STled, valve_status=STvalv,
           cont_temp=Tcntrl, supply_temp=Tsupply, pressure=refpress, temperature=reftemp,
           flow1, flow2, flowc=flowC, tape_adv_count=tpcnt,
           ref_1, ref_2, ref_3, ref_4, ref_5, ref_6, ref_7,
           sens1_1, sens1_2, sens1_3, sens1_4, sens1_5, sens1_6, sens1_7,
           sens2_1, sens2_2, sens2_3, sens2_4, sens2_5, sens2_6, sens2_7,
           bc_1_STP=EBC_1, bc_2_STP=EBC_2, bc_3_STP=EBC_3, bc_4_STP=EBC_4, bc_5_STP=EBC_5,
           bc_6_STP=EBC_6, bc_7_STP=EBC_7, bc1_1_STP=EBC1_1, bc1_2_STP=EBC1_2,
           bc1_3_STP=EBC1_3, bc1_4_STP=EBC1_4, bc1_5_STP=EBC1_5, bc1_6_STP=EBC1_6,
           bc1_7_STP=EBC1_7, bc2_1_STP=EBC2_1, bc2_2_STP=EBC2_2, bc2_3_STP=EBC2_3,
           bc2_4_STP=EBC2_4, bc2_5_STP=EBC2_5, bc2_6_STP=EBC2_6, bc2_7_STP=EBC2_7,
           k_1, k_2, k_3, k_4, k_5, k_6, k_7,
           # bb=BB, removing BB as a delivered parameter as of 9/18/26
           att1_1, att1_2, att1_3, att1_4, att1_5, att1_6, att1_7,
           att2_1, att2_2, att2_3, att2_4, att2_5, att2_6, att2_7,
           sample_analysis_id, site_record_id
           )

  # Add units to field names
  unit_suffix <- purrr::map(df, get_unit_suffix)
  unit_parens <- purrr::map(df, get_unit_paren)
  new_colnames <- paste0(colnames(df), unit_suffix)
  colnames(df) <- new_colnames

  # Convert to reasonable significant digits
  df <- df |>
    mutate(across(where(is.numeric) & !c(sample_analysis_id, site_record_id),
                  \(x) signif(x, digits = 6)))

  # Duplicate check
  dups <- find_duplicates(df, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("AE33 data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }

  df


}

#' Build AE33 metadata text
#'
#' Assembles the text metadata file that accompanies an AE33 data export,
#' including basic site/instrument metadata, per-channel wavelength and mass
#' absorption cross-section values, and field descriptions appropriate to
#' the requested data level.
#'
#' @param site ASCENT site code
#' @param start_dt Start date (inclusive) of the requested range
#' @param end_dt End date (inclusive) of the requested range
#' @param level Data level: one of `"1a"`, `"1b"`, `"2"`, or `"2N"`
#' @param con A database connection, as returned by [get_db_connection()]
#'
#' @returns A single string containing the formatted metadata text
#' @export
#'
#' @examples
ae33_metadata <- function(site, start_dt, end_dt, level = "1a", con) {

  # basic metadata
  basic <- basic_metadata(site, "AE33", start_dt, end_dt, level = level, con = con)

  channels <- tibble(channel = 1:7,
                     wavelength = c(370, 470, 520, 590, 660, 880, 950),
                     MAC = c(18.47, 14.54, 13.14, 11.58, 10.35, 7.77, 7.19)) |>
    tidyr::unite("line", channel, wavelength, MAC, sep = ", ")
  channels <- paste(channels$line, collapse = "\n")

  # field definitions
  template <- switch(level,
                     "1a" = "ae33_l1a_field_descriptions.txt",
                     "1b" = "ae33_l1b_field_descriptions.txt",
                     "2" = "ae33_l2_field_descriptions.txt",
                     "2N" = "ae33_l2N_field_descriptions.txt")
  fields_path <- system.file(template, package="ascentr")
  fields <- paste(readLines(fields_path), collapse = "\n")

  glue::glue("{basic}\n",
             "Channel #, Measurement wavelength (nm), Mass absorption cross-section (m2/g):\n",
             "{channels}\n",
             "Data Processing Details\n",
             "Data are obtained with C = 1.39, Zeta = 0.01, corresponding to tape model 8060.\n",
             "\n",
             "Field Descriptions\n",
             "{fields}")

}

# Level 0 for AE33 is the dat format used by the Magee CAAT software
ae33_l0 <- function(site, start_dt, end_dt, con) {

  df <- ae33_raw(site, start_dt, end_dt, con)

  # split date and time into two fields, plus another field for timebase (always 60?)
  df <- df |>
    mutate(Date = format(time, "%Y/%m/%d"),
           Time = format(time, "%T"),
           Timebase = 60)

  # Valve status seems to be a five digit record in the dat output
  df <- df |>
    mutate(STvalv = formatC(STvalv, width = 5, format = "d", flag = "0"))

  # Convert int64 to int
  classes <- sapply(df, class)
  df <- df |>
    mutate(across(which(classes == "integer64"), as.integer))

  # ACTRIS applied unit conversions to get to SI units (I guess). Need to
  # convert them back for the CAAT software expectations.
  # All EBC values ug -> ng
  # pressure hPa -> Pa
  # temperature K -> C
  # flows L -> ml
  df <- df |>
    mutate(across(starts_with("EBC"), ~ .x * 1000)) |>
    mutate(refpress = refpress * 100,
           reftemp = reftemp - 273.15) |>
    mutate(across(starts_with("flow"), ~ .x * 1000))

  # Need to arrange exactly as file
  df <- df |>
    select(Date, Time, Timebase,
           ref_1, sens1_1, sens2_1,
           ref_2, sens1_2, sens2_2,
           ref_3, sens1_3, sens2_3,
           ref_4, sens1_4, sens2_4,
           ref_5, sens1_5, sens2_5,
           ref_6, sens1_6, sens2_6,
           ref_7, sens1_7, sens2_7,
           flow1, flow2, flowC, refpress, reftemp,
           BB, Tcntrl, Tsupply,
           STinst, STcnt, STdet, STled, STvalv, T_LED,
           EBC1_1, EBC2_1, EBC_1,
           EBC1_2, EBC2_2, EBC_2,
           EBC1_3, EBC2_3, EBC_3,
           EBC1_4, EBC2_4, EBC_4,
           EBC1_5, EBC2_5, EBC_5,
           EBC1_6, EBC2_6, EBC_6,
           EBC1_7, EBC2_7, EBC_7,
           k_1, k_2, k_3, k_4, k_5, k_6, k_7,
           tpcnt)

  # Make space delimited lines
  lines <- purrr::map(1:nrow(df), \(x) paste(df[x, ], collapse = " "))

  sn <- ae33_serial_number(site)

  metadata <- glue::glue("AETHALOMETER\n",
                         "Serial number = {sn}\n",
                         "Application version = 1.7.0.0\n",
                         "Number of channels = 7\n\n")

  header <- "Date(yyyy/MM/dd); Time(hh:mm:ss); Timebase; RefCh1; Sen1Ch1; Sen2Ch1; RefCh2; Sen1Ch2; Sen2Ch2; RefCh3; Sen1Ch3; Sen2Ch3; RefCh4; Sen1Ch4; Sen2Ch4; RefCh5; Sen1Ch5; Sen2Ch5; RefCh6; Sen1Ch6; Sen2Ch6; RefCh7; Sen1Ch7; Sen2Ch7; Flow1; Flow2; FlowC; Pressure(Pa); Temperature(°C); BB(%); ContTemp; SupplyTemp; Status; ContStatus; DetectStatus; LedStatus; ValveStatus; LedTemp; BC11; BC12; BC1; BC21; BC22; BC2; BC31; BC32; BC3; BC41; BC42; BC4; BC51; BC52; BC5; BC61; BC62; BC6; BC71; BC72; BC7; K1; K2; K3; K4; K5; K6; K7; TapeAdvCount;\n\n"

  c(metadata, header, lines)


}

ae33_trace <- function(site, start_dt, end_dt, parameter = "EBC_6", resolution = 1, client) {
  
  flux_query <- glue::glue('from(bucket: "measurements") |> ',
                           'range(start: {start_dt}T00:00:00Z,',
                           'stop: {end_dt}T23:59:59Z) |> ',
                           'filter(fn: (r) => r._measurement == "ae33_{site}_raw"', 
                           'and r._field == "{parameter}") |> ',
                           'aggregateWindow(every: {resolution}m, fn: mean) |> ',
                           'sort(columns: ["_time"])')
  df <- client$query(flux_query)
  df <- df[[1]] |>
    select(sample_datetime = time, parameter=`_field`, value=`_value`) |>
    filter(!is.na(value))

}

ae33_raw <- function(site, start_dt, end_dt, client) {

  flux_query <- glue::glue('from(bucket: "measurements") |> ',
                           'range(start: {start_dt}T00:00:00Z,',
                           'stop: {end_dt}T23:59:59Z) |> ',
                           'filter(fn: (r) => r._measurement == "ae33_{site}_raw") |>',
                           'drop(columns: ["_start", "_stop"])')
  df <- client$query(flux_query)

  if (is.null(df)) {
    warning("No AE33 data for ", site, " ", start_dt, " - ", end_dt)
    return(NULL)
  }

  # Create a wide format (because _value field may be of different data type)
  process_frame <- function(df) {
    param <- df$`_field`[1]
    df <- df |>
      select(time, `_value`)
    colnames(df)[2] <- param
    df
  }
  reformed <- purrr::map(df, process_frame) |>
    purrr::reduce(full_join, by = "time")

}

# Until we get into postgres
ae33_serial_number <- function(site) {
  tibble::tibble(
    site_code = c("DeltaJunction", "CheekaPeak", "LosAngeles", "Rubidoux",
                  "JoshuaTree", "Yellowstone", "LaCasa", "Houston",
                  "Lawrenceville", "QueensCollege", "SouthDeKalb", "LookRock"),
    serial_number = c("AE33-S10-01278", "AE33-S10-01288", "AE33-S10-01281", "AE33-S10-01276",
                      "AE33-S10-01275", "AE33-S10-01284", "AE33-S10-01283", "AE33-S10-01277",
                      "AE33-S10-01286", "AE33-S10-01287", "AE33-S10-01282", "AE33-S10-01322")
  ) |>
    filter(site_code == site) |>
    pull(serial_number)
}

#' Build AE33 Level 1b data
#'
#' Builds AE33 Level 1a data, applies the historical C-value correction
#' factor for periods prior to each site's C-value update, and derives
#' automated QC flags from the instrument status bits.
#'
#' @param site ASCENT site code
#' @param start_dt Start date (inclusive) of the requested range
#' @param incon An InfluxDB client, as returned by [get_flux_client()]
#' @param dbcon A database connection, as returned by [get_db_connection()]
#' @param end_dt End date (inclusive) of the requested range
#'
#' @returns A data frame of Level 1b AE33 data with `qc_outcome`, `flag`, and
#'   `comment` columns, or `NULL` if no Level 1a data are available
#' @export
#'
#' @examples
ae33_l1b <- function(site, start_dt, end_dt, incon, dbcon) {

  df <- ae33_l1a(site, start_dt, end_dt, incon)

  if (is.null(df)) {
    return(NULL)
  }
  
  
  # Make sure data are arranged
  df <- arrange(df, sample_datetime_UTC)
  
  # Settings changes happened a bunch of times. Our only recourse is to unwind them where
  # they occurred. These include C value, STP temp, and time stamp start vs. end.
  
  settings_path <- system.file("ae33_settings_history.csv", package="ascentr")
  # The settings history contains exact duplicate rows, which would multiply data rows
  # in the join below, so drop them.
  settings <- read.csv(settings_path, stringsAsFactors = FALSE) |>
    distinct() |>
    mutate(set_time = as.POSIXct(SetupStartTime, format = "%m/%d/%Y %H:%M", tz = "utc"))
  
  df <- df |>
    left_join(settings, by = join_by(site_number==Site, closest(sample_datetime_UTC >= set_time)))

  if (any(is.na(df$set_time))) {
    warning("Missing updated AE33 settings information for ", site, " ", start_dt,
            " - no updates applied")
  } else {
    
    df <- df |>
      # adjust for the correct C value
      mutate(across(starts_with("bc"), ~.x * C / 1.39)) |>
      # adjust timestamp if it is set to end instead of begin (0 is begin, 1 is end)
      mutate(sample_datetime_UTC = if_else(TimeStamp != 0, sample_datetime_UTC - 60,
                                           sample_datetime_UTC))
    
      # adjust concentrations if STP temperature is not 0
    df <- df |>
      mutate(across(starts_with("bc"), ~.x * (273.15 / (273.15 + T)) ))
    
    # remove joined fields
    df <- select(df, site_number:site_record_id)
  }
  

  #### Auto-qc --


  # parse the statuses into flags.
  statuses <- df |>
    select(sample_datetime_UTC, status)

  status_flags <- purrr::map2(statuses$sample_datetime_UTC, statuses$status,
                              ae33_status_to_flags) |>
    purrr::list_rbind()
  
  # Status for RH check comes from dryerstats, which is an entirely different data stream
  RH_THRESHOLD <- 40 
  end_dt <- as.Date(end_dt) + 1
  rh <- tbl(dbcon, I("acsm.dryer_stats")) |>
    inner_join(select(tbl(dbcon, I("common.sites")), site_number, site_code), 
               by = "site_number") |>
    select(datetime, site_code, rh_3) |>
    filter(site_code == site,
           datetime >= start_dt,
           datetime <= end_dt) |>
    arrange(datetime) |>
    collect() |>
    mutate(datetime_next = lead(datetime)) |>
    filter(rh_3 > RH_THRESHOLD) |>
    mutate(flag = "640A",
           qc_outcome = 3,
           comment = "640A-Inlet RH > 40%") |>
    select(datetime, flag, qc_outcome, comment, datetime_next)
  
  # Put in same time base as ae33 data
  rh_status <- select(df, sample_datetime_UTC) |>
    left_join(rh, by = join_by(between(sample_datetime_UTC, datetime, datetime_next,
                                       bounds = "[)"))) |>
    filter(!is.na(qc_outcome)) |>
    select(sample_datetime_UTC, flag, qc_outcome, comment)

  statuses <- bind_rows(status_flags, rh_status) |>
    summarise(qc_outcome = max(qc_outcome, na.rm = TRUE),
              comment = clean_paste(comment, collapse = "  :  "),
              flag = paste(sort(unique(flag)), collapse = ":"),
              .by = sample_datetime_UTC) 
  
  df <- df |>
    left_join(statuses, by = "sample_datetime_UTC")

  # Duplicate check
  dups <- find_duplicates(df, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("AE33 data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }
  
  df
  
}

# Convert the AE33 STinst field from decimal to bits and return the statuses. These are
# described in the AE33 user's manual ver 1.59, page 53
ae33_status_to_flags <- function(dt, status) {

  flag <- character()
  qc_outcome <- numeric()
  comment <- character()

  # Have to convert to int first because influxdb returns an int64 which is not properly
  # converted by intToBits
  bits <- as.integer(intToBits(as.integer(status)))

  # The mapping to specific ebas flags, outcomes and comments may not be final here

  # Operation
  chunk <- paste0(bits[1:2], collapse = "")
  if (chunk == "11") {
    flag <- c(flag, "659")
    qc_outcome <- c(qc_outcome, 4)
    comment <- c(comment, "659-Instrument stopped")
  }
  if (chunk == "01") {
    flag <- c(flag, "999")
    qc_outcome <- c(qc_outcome, 9)
    comment <- c(comment, "999-Tape advance (fast cal., warm-up)")
  }
  if (chunk == "10") {
    flag <- c(flag, "999")
    qc_outcome <- c(qc_outcome, 9)
    comment <- c(comment, "999-First measurement - obtaining ATN0")
  }

  # Flow
  chunk <- paste0(bits[3:4], collapse = "")
  if (chunk != "00") {
    flag <- c(flag, "660")
    qc_outcome <- c(qc_outcome, 3)
    comment <- c(comment, "660-Verify operation and make final determination of data quality. Flow calibration may be needed.")
  }

  # Optical
  chunk <- paste0(bits[5:6], collapse = "")
  if (chunk == "11") {
    flag <- c(flag, "659")
    qc_outcome <- c(qc_outcome, 4)
    comment <- c(comment, "659-Calibration error, all channels")
  } else if (chunk %in% c("01", "10")) {
    flag <- c(flag, "660")
    qc_outcome <- c(qc_outcome, 3)
    comment <- c(comment, "660-Verify LED performance")
  }

  # Chamber
  chunk <- as.character(bits[7])
  if (chunk == "1") {
    flag <- c(flag, "659")
    qc_outcome <- c(qc_outcome, 4)
    comment <- c(comment, "659-Chamber error")
  }

  # Tape
  chunk <- paste0(bits[8:9], collapse = "")
  if (chunk == "11") {
    flag <- c(flag, "659")
    qc_outcome <- c(qc_outcome, 4)
    comment <- c(comment, "659-Instrument stopped - no tape")
  }

  # Setup
  chunk <- as.character(bits[10])
  if (chunk == "1") {
    flag <- c(flag, "659")
    qc_outcome <- c(qc_outcome, 4)
    comment <- c(comment, "659-Setup error")
  }

  # Tests
  chunk <- paste0(bits[11:13], collapse = "")
  if (chunk == "010") {
    flag <- c(flag, "686")
    qc_outcome <- c(qc_outcome, 9)
    comment <- c(comment, "686-Clean air test")
  } else if (chunk != "000") {
    flag <- c(flag, "999")
    qc_outcome <- c(qc_outcome, 9)
    comment <- c(comment, case_match(chunk,
                                     "001" ~ "999-Stability test",
                                     "011" ~ "999-Change tape procedure",
                                     "100" ~ "999-Optical test",
                                     "110" ~ "999-Leakage test",
                                     .default = "999-Unknown test"
    ))
  }

  # External device
  chunk <- as.character(bits[14])
  if (chunk == "1") {
    flag <- c(flag, "660")
    qc_outcome <- c(qc_outcome, 3)
    comment <- c(comment, "660-Connection error")
  }

  # Auto clean air test
  chunk <- as.character(bits[15])
  if (chunk == "1") {
    flag <- c(flag, "660")
    qc_outcome <- c(qc_outcome, 3)
    comment <- c(comment, "660-Failed clean air test")
  }

  # CF card failure
  chunk <- as.character(bits[16])
  if (chunk == "1") {
    flag <- c(flag, "660")
    qc_outcome <- c(qc_outcome, 3)
    comment <- c(comment, "660-Problem while saving or retrieving files to/from CF card")
  }

  # Database
  chunk <- as.character(bits[17])
  # no test needed

  # Combine all statuses
  if (length(qc_outcome) == 0) {
    df <- tibble(sample_datetime_UTC = dt,
                 flag = NA_character_,
                 qc_outcome = 1,
                 comment = NA_character_)
  } else {
    df <- tibble(sample_datetime_UTC = dt,
                 flag = paste(sort(unique(flag)), collapse = ":"),
                 qc_outcome = max(qc_outcome),
                 comment = paste(comment, collapse = "  :  "))
  }

  df
}

#' Read and prepare an AE33 L1b file for L2 processing, common to both the
#' hourly and native L2 outputs. Reads the L1b file and manual qc file,
#' resolves and coalesces flags, and optionally limits to after start_datetime.
#'
#' @param l1b_file Path to a Level 1b AE33 csv file
#' @param manual_qc_file Path to a csv file of manual QC flags with columns
#'   `sample_datetime_UTC_start`, `sample_datetime_UTC_end`, `flag`, and
#'   `comment`
#' @param start_datetime Optional datetime; if provided, records before this
#'   time are excluded
#'
#' @returns A data frame of native-resolution AE33 data with manual and
#'   automated QC flags resolved and coalesced
#' @export
#'
#' @examples
ae33_l2_prepare_df <- function(l1b_file, manual_qc_file, start_datetime = NULL) {

  # AE33 specific list
  available_flags <- tibble(manual_flag = c("111", "686", "683", "659", "644A", "659"),
                            manual_qc_outcome = c(1, 9, 9, 4, 3, 4))

  available_flags <- bind_rows(available_flags, common_manual_flags) |>
    distinct()

  # Increasing guess_max here to make sure that some tape advances are caught
  l1b <- readr::read_csv(l1b_file, guess_max = 50000, show_col_types = FALSE)
  if (nrow(l1b) == 0) {
    stop("No data in ", l1b_file)
  }
  
  qc <- readr::read_csv(manual_qc_file, col_types = "TTcc")
  prb <- vroom::problems(qc)
  if (nrow(prb) > 0) {
    # Handle errors
    stop("Error reading qc file: ", manual_qc_file)
  }

  # Limit to after start_datetime if provided
  if (!is.null(start_datetime)) {
    l1b <- l1b |>
      filter(sample_datetime_UTC >= start_datetime)
  }
  
  qc <- qc |>
    mutate(flag = as.character(flag),
           sample_datetime_UTC_end = if_else(is.na(sample_datetime_UTC_end),
                                             sample_datetime_UTC_start,
                                             sample_datetime_UTC_end)) |>
    rename(manual_flag=flag, manual_comment=comment)

  # Row id is the join key; overlapping manual QC periods are collapsed into
  # composite (colon-separated) flags so each L1b row appears exactly once
  l1b <- l1b |>
    mutate(.row_id = row_number())

  resolve_df <- l1b |>
    select(.row_id, sample_datetime_UTC) |>
    left_join(qc, by = join_by(between(sample_datetime_UTC,
                                       sample_datetime_UTC_start,
                                       sample_datetime_UTC_end))) |>
    summarise(manual_flag = clean_paste(manual_flag, collapse = ":"),
              manual_comment = clean_paste(manual_comment, collapse = " : "),
              .by = .row_id)
  if (nrow(resolve_df) != nrow(l1b)) {
    stop("Manual flag join not resolved!")
  }

  df <- l1b |>
    left_join(resolve_df, by = ".row_id") |>
    select(-.row_id) |>
    mutate(flag = as.character(flag),
           manual_flag = if_else(nchar(manual_flag) == 0, NA_character_, manual_flag),
           manual_comment = if_else(nchar(manual_comment) == 0, NA_character_, manual_comment))

  df <- resolve_composite_flags(df, available_flags) |>
    arrange(sample_datetime_UTC)

  # Coalesce flags and comments
  df <- df |>
    coalesce_flags()

  return(df)
}

#' Build AE33 Level 2 hourly-averaged data from L1b and manual QC files
#'
#' Reads and prepares native-resolution AE33 data via
#' [ae33_l2_prepare_df()], then averages to hourly values. AE33 samples
#' every 1 minute (60 per hour); an hour is only reportable if at least 30
#' valid (QC-passing) samples are available. Hourly black carbon (BC),
#' absorption coefficient ("k_"), and attenuation ("att") columns are
#' averaged, and biomass burning percent (`bb_percent`) is derived from the
#' hourly BC values at 470 nm and 950 nm following Zotter et al. (2017) Eq
#' 13. Hours with too few valid samples, or with no valid samples at all,
#' are flagged 391 ("Data completeness less than 50%"). Flags and comments
#' across samples within an hour are recomposed via [recompose_flags()],
#' and the worst-case (max) QC outcome for the hour is retained.
#'
#' @param l1b_file Path to a Level 1b AE33 csv file
#' @param manual_qc_file Path to a csv file of manual QC flags with columns
#'   `sample_datetime_UTC_start`, `sample_datetime_UTC_end`, `flag`, and
#'   `comment`
#' @param start_datetime Optional datetime; if provided, records before this
#'   time are excluded
#'
#' @returns An hourly-averaged data frame with BC, absorption, attenuation,
#'   biomass-burning percent, sample counts, and resolved QC flags, ready
#'   for L2 export. Returns `NULL` (with a warning) if no valid hours are
#'   found.
#' @export
#'
#' @examples
ae33_l2_from_files <- function(l1b_file, manual_qc_file, start_datetime = NULL) {

  # Calculate the base hour
  df <- ae33_l2_prepare_df(l1b_file, manual_qc_file, start_datetime) |>
    mutate(sample_hour_UTC = lubridate::floor_date(sample_datetime_UTC, "1 hour"),
           .after = site_code)

  # AE33 sampling is every 1 minute - 60 samples per hour
  # Require 30 samples for a valid hourly measurement
  samples_required <- 30
  hourly_counts <- df |>
    mutate(valid = if_else(qc_outcome < 4, "valid", "invalid")) |>
    summarise(count = n(),
              .by = c(sample_hour_UTC, valid)) |>
    tidyr::pivot_wider(names_from = valid, values_from = count)
  
  if (!"valid" %in% names(hourly_counts)) {
    warning("No valid data in time period!")
    valid_hours <- hourly_counts |>
      mutate(valid = 0) |>
      slice(0)
    invalid_hours <- hourly_counts
  
  } else {
    
    valid_hours <- hourly_counts |>
      filter(valid >= samples_required)
    invalid_hours <- setdiff(hourly_counts, valid_hours)    
    
  }
  
  # Process hourly results for valid samples
  data_hourly_valid <- df |>
    filter(sample_hour_UTC %in% valid_hours$sample_hour_UTC) |> # only valid hours
    filter(qc_outcome < 4) |> # within those hours only process valid observations
    summarise(across(starts_with("bc"), ~mean(.x, na.rm = TRUE)),
              across(starts_with("k_"), ~mean(.x, na.rm = TRUE)),
              across(starts_with("att"), ~mean(.x, na.rm = TRUE)),
              .by = sample_hour_UTC)

  
  ## Removing bb% as a delivered parameter as of 9/18/26
  
  # rejoin with flags and other info
  flags_hourly_valid <- df |>
    filter(sample_hour_UTC %in% valid_hours$sample_hour_UTC) |>
    filter(qc_outcome < 4) |>
    select(site_number, site_code, sample_hour_UTC, qc_outcome, flag, comment) |>
    summarise(site_number = first(site_number),
              site_code = first(site_code),
              qc_outcome = empty_max(qc_outcome),
              flag = recompose_flags(flag),
              comment =recompose_flags(comment),
              .by = sample_hour_UTC)
  
  df_valid <- flags_hourly_valid |>
    left_join(select(valid_hours, sample_hour_UTC, sample_count=valid), 
              by = "sample_hour_UTC") |>
    left_join(data_hourly_valid, by = "sample_hour_UTC")
  
  if (nrow(df_valid) == 0) {
    warning("No valid hours for ", l1b_file, "\nreturning null.")
    return(NULL)
  } 

  # Get the flags and associated data for the invalid time periods, which will be filled
  # with nulls
  # Some may be invalid because not enough samples but no bad qc_outcome. If so, downgrade
  flags_hourly_invalid <- df |>
    filter(sample_hour_UTC %in% invalid_hours$sample_hour_UTC)

  if (nrow(flags_hourly_invalid) > 0) {
    flags_hourly_invalid <- flags_hourly_invalid |>
      select(site_number, site_code, sample_hour_UTC, qc_outcome, flag, comment) |>
      summarise(site_number = first(site_number),
                site_code = first(site_code),
                qc_outcome = max(qc_outcome),
                flag = recompose_flags(flag),
                comment = recompose_flags(comment),
                .by = sample_hour_UTC) |>
      left_join(select(invalid_hours, sample_hour_UTC, sample_count=valid),
                by = "sample_hour_UTC") |>
      mutate(flag = if_else(qc_outcome < 4, "391", flag),
             comment = if_else(qc_outcome < 4, "391-Data completeness less than 50%", comment),
             qc_outcome = if_else(qc_outcome < 4, 9, qc_outcome))
    
    result <- bind_rows(df_valid, flags_hourly_invalid) |>
      arrange(sample_hour_UTC) |>
      rename(sample_datetime_UTC=sample_hour_UTC)  
    
  } else {
    result <- df_valid |>
      arrange(sample_hour_UTC) |>
      rename(sample_datetime_UTC=sample_hour_UTC) 
  }
  
  # Rearrange to final field order
  result <- result |>
    select(site_number, site_code, sample_datetime_UTC, sample_count:att2_7,
           qc_outcome, flag, comment) |>
    mutate()
  
  # Duplicate check
  dups <- find_duplicates(result, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("AE33 data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }

  return(result)
  
}

#' Build AE33 Level 2 native-resolution data from L1b and manual QC files
#'
#' Reads and prepares native-resolution AE33 data via
#' [ae33_l2_prepare_df()] and returns it directly, without hourly
#' averaging.
#'
#' @param l1b_file Path to a Level 1b AE33 csv file
#' @param manual_qc_file Path to a csv file of manual QC flags with columns
#'   `sample_datetime_UTC_start`, `sample_datetime_UTC_end`, `flag`, and
#'   `comment`
#' @param start_datetime Optional datetime; if provided, records before this
#'   time are excluded
#'
#' @returns A native-resolution data frame with resolved and coalesced
#'   manual and automated QC flags, ready for L2 native export.
#' @export
#'
#' @examples
ae33_l2_native_from_files <- function(l1b_file, manual_qc_file, start_datetime = NULL) {

  df <- ae33_l2_prepare_df(l1b_file, manual_qc_file, start_datetime)
  
  # strip invalid values
  df <- df |>
    mutate(across(bc_1_STP_ng_m3:att2_7, 
                  ~if_else(qc_outcome >= 4, NA, .x)))
  
  # Duplicate check
  dups <- find_duplicates(df, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("AE33 data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }
  
  return(df)
}

# Mass Absorption Cross-sections from Magee manual (ver 1.59, pg 22)
ae33_MAC <- tibble(channel = 1:7,
                   wavelength = c(370, 470, 520, 590, 660, 880, 950),
                   MAC = c(18.47, 14.54, 13.14, 11.58, 10.35, 7.77, 7.19))

# calculate max but don't error if length = 0
empty_max <- function(x) {
  if (length(x) == 0) {
    return(NA)
  }
  if (all(is.na(x))) {
    return(NA)
  }
  return(max(x, na.rm = TRUE))
}
