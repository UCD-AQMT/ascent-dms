# SMPS L2 data - hourly and validated for delivery
# Initial version uses L1b files as input. Later versions will be built from database.

#' Read and prepare an SMPS L1b file for L2 processing, common to both the
#' hourly and native L2 outputs. Reads the L1b file and manual qc file,
#' resolves and coalesces flags, and optionally limits to after
#' start_datetime.
#'
#' @param l1b_file Path to a Level 1b SMPS csv file
#' @param manual_qc_file Path to a csv file of manual QC flags with columns
#'   `sample_datetime_UTC_start`, `sample_datetime_UTC_end`, `flag`, and
#'   `comment`
#' @param start_datetime Optional datetime; if provided, records before this
#'   time are excluded
#'
#' @returns A data frame of native-resolution SMPS data with manual and
#'   automated QC flags resolved and coalesced
#' @export
#'
#' @examples
smps_l2_prepare_df <- function(l1b_file, manual_qc_file, start_datetime = NULL) {

  # SMPS specific flags
  available_flags <- tibble(manual_flag = c("111", "686", "683", "458A", "659"),
                            manual_qc_outcome = c(1, 9, 9, 1, 4))

  available_flags <- bind_rows(available_flags, common_manual_flags) |>
    distinct()

  l1b <- readr::read_csv(l1b_file, show_col_types = FALSE, guess_max = 50000)
  if (nrow(l1b) == 0) {
    stop("No data in ", l1b_file)
  }

  qc <- readr::read_csv(manual_qc_file, col_types = "TTcc")

  prb <- vroom::problems(qc)
  if (nrow(prb) > 0) {
    # Handle errors
    stop("Error reading qc file: ", manual_qc_file)
  }

  qc <- qc |>
    mutate(flag = as.character(flag),
           sample_datetime_UTC_end = if_else(is.na(sample_datetime_UTC_end),
                                             sample_datetime_UTC_start,
                                             sample_datetime_UTC_end)) |>
    rename(manual_flag=flag, manual_comment=comment)

  df <- l1b |>
    left_join(qc, by = join_by(between(sample_datetime_UTC,
                                       sample_datetime_UTC_start,
                                       sample_datetime_UTC_end))) |>
    mutate(flag = as.character(flag))

  if (nrow(df) != nrow(l1b)) {
    cat("Flag join produced incorrect number of rows - resolving\n")
    resolve_df <- df |>
      select(sample_analysis_id, manual_flag, manual_comment) |>
      summarise(manual_flag = clean_paste(manual_flag, collapse = ":"),
                manual_comment = clean_paste(manual_comment, collapse = " : "),
                .by = sample_analysis_id)
    if (nrow(resolve_df) != nrow(l1b)) {
      stop("Manual flag join not resolved!")
    }

    df <- l1b |>
      left_join(resolve_df, by = "sample_analysis_id") |>
      mutate(flag = as.character(flag),
             manual_flag = if_else(nchar(manual_flag) == 0, NA_character_, flag),
             manual_comment = if_else(nchar(manual_comment) == 0 , NA_character_, comment))
    
    
  }

  # Limit to after start_datetime if provided
  if (!is.null(start_datetime)) {
    df <- df |>
      filter(sample_datetime_UTC >= start_datetime)
  }

  df <- resolve_composite_flags(df, available_flags)

  # Coalesce flags and comments
  df <- df |>
    coalesce_flags()

  return(df)
}

#' Build hourly SMPS Level 2 data from a Level 1b file
#'
#' Reads and prepares native-resolution SMPS Level 1b data, then aggregates
#' to hourly resolution (requiring at least 12 of the expected 24 scans per
#' hour to be valid), computing number and volume concentration, mean,
#' geometric mean, median, and mode diameter, and geometric standard
#' deviation from the averaged size distribution.
#'
#' @param l1b_file Path to a Level 1b SMPS csv file
#' @param manual_qc_file Path to a csv file of manual QC flags with columns
#'   `sample_datetime_UTC_start`, `sample_datetime_UTC_end`, `flag`, and
#'   `comment`
#' @param start_datetime Optional datetime; if provided, records before this
#'   time are excluded
#'
#' @returns A data frame of hourly SMPS Level 2 data with one row per hour
#'   in the input data
#' @export
#'
#' @examples
smps_l2_from_files <- function(l1b_file, manual_qc_file, start_datetime = NULL) {

  # Calculate the base hour
  df <- smps_l2_prepare_df(l1b_file, manual_qc_file, start_datetime) |>
    mutate(sample_hour_utc = lubridate::floor_date(sample_datetime_UTC, "1 hour"),
           .after = site_code)
  
  calc_mean_scan <- function(x) {
    if (typeof(x) != "character") {
      return(NA)
    }
    purrr::map(x, \(x) as_tibble(yyjsonr::read_json_str(x))) |>
      purrr::list_rbind() |>
      summarise(across(everything(), \(x) mean(x, na.rm = TRUE)))
  }

  calc_n_conc <- function(midpoints, vals) {
    dNdlogDp <- vals
    dlogDp <- calc_dlogDp(midpoints)
    dN <- dNdlogDp * dlogDp
    N <- sum(dN)
  }

  calc_v_conc <- function(midpoints, vals) {
    dNdlogDp <- vals
    dlogDp <- calc_dlogDp(midpoints)
    vol_convert <- (pi / 6) * (midpoints / 1000)^3
    dVdlogDp <-  dNdlogDp * vol_convert #um3/cm3
    dV <- dVdlogDp * dlogDp
    V <- sum(dV)

  }

  # These are from SO
  weighted.geomean <- function(x, w, ...) {
    exp(weighted.mean(log(x), w, ...))
  }

  weighted.median <- function(x, w) {
    w <- w[order(x)]
    x <- x[order(x)]

    prob <- cumsum(w)/sum(w)
    ps <- which(abs(prob - .5) == min(abs(prob - .5)))
    if (length(ps) == 0) {
      return(NaN)
    }
    
    if (length(ps) > 1) {
      return(mean(x[ps]))      
    } 
    return(x[ps])
  }

  # From https://en.wikipedia.org/wiki/Geometric_standard_deviation
  calc_geosd <- function(x, n, geo_mean) {
    inner_term <- log(x / geo_mean)^2
    count <- sum(n)
    all_values <- inner_term * n
    exp(sqrt(sum(all_values) / count))
  }
  
  calc_mode <- function(name, value) {
    
    # If all values are 0, return NaN
    if (max(value) == 0) {
      return(NaN)
    } else {
      return(name[which.max(value)])  
    }
  }

  # SMPS sampling is every 2.5 minutes - 24 samples per hour
  # Require 12 samples for a valid hourly measurement
  samples_required <- 12
  hourly_counts <- df |>
    mutate(valid = if_else(qc_outcome < 4, "valid", "invalid")) |>
    summarise(count = n(),
              .by = c(sample_hour_utc, valid)) |>
    tidyr::pivot_wider(names_from = valid, values_from = count)
  
  hourly_record_count <- nrow(hourly_counts)

  if (!"valid" %in% names(hourly_counts)) {
    warning("No valid data in time period!")
    valid_hours <- hourly_counts |>
      mutate(valid = 0) |>
      slice(0)
    invalid_hours <- hourly_counts
  
    hour_scans <- df |>
      filter(sample_hour_utc %in% valid_hours$sample_hour_utc) |> # only process valid hours
      filter(qc_outcome < 4) |> # within those hours, only process valid scans
      group_by(sample_hour_utc) |>
      summarise(mean_scan = calc_mean_scan(concentration_json)) |>
      ungroup()
    
    hour_stats <- tibble(sample_hour_utc = lubridate::POSIXct(0),
                         number_concentration_1_cm3 = numeric(0),
                         volume_concentration_um3_cm3 = numeric(0),
                         mean_nm = numeric(0),
                         geo_mean_nm = numeric(0),
                         median_nm = numeric(0),
                         mode_nm = numeric(0),
                         geo_std_dev = numeric(0))
    
  } else {
    valid_hours <- hourly_counts |>
      filter(valid >= samples_required)
    
    if (nrow(valid_hours) == 0) {
      warning("No hours with enough valid data")
      invalid_hours <- setdiff(hourly_counts, valid_hours)
      
      hour_scans <- df |>
        filter(sample_hour_utc %in% valid_hours$sample_hour_utc) |> # only process valid hours
        filter(qc_outcome < 4) |> # within those hours, only process valid scans
        group_by(sample_hour_utc) |>
        summarise(mean_scan = calc_mean_scan(concentration_json)) |>
        ungroup()
      
      hour_stats <- tibble(sample_hour_utc = lubridate::POSIXct(0),
                           number_concentration_1_cm3 = numeric(0),
                           volume_concentration_um3_cm3 = numeric(0),
                           mean_nm = numeric(0),
                           geo_mean_nm = numeric(0),
                           median_nm = numeric(0),
                           mode_nm = numeric(0),
                           geo_std_dev = numeric(0))
      
    } else {
      invalid_hours <- setdiff(hourly_counts, valid_hours)
    
      # Process scan statistics by hour for valid samples
      hour_scans <- df |>
        filter(sample_hour_utc %in% valid_hours$sample_hour_utc) |> # only process valid hours
        filter(qc_outcome < 4) |> # within those hours, only process valid scans
        group_by(sample_hour_utc) |>
        summarise(mean_scan = calc_mean_scan(concentration_json)) |>
        ungroup()
      
      # Put columns in numerical order and replace NA w/ zero, then calculate stats
      hour_stats <- hour_scans |>
        tidyr::unnest(cols = mean_scan) |>
        tidyr::pivot_longer(-sample_hour_utc) |>
        mutate(name = as.numeric(name)) |>
        arrange(name) |>
        tidyr::replace_na(list(value = 0)) |>
        summarise(number_concentration_1_cm3 = calc_n_conc(name, value),
                  volume_concentration_um3_cm3 = calc_v_conc(name, value),
                  mean_nm = weighted.mean(name, value),
                  geo_mean_nm = weighted.geomean(name, value),
                  median_nm = weighted.median(name, value),
                  mode_nm = calc_mode(name, value),
                  geo_std_dev = calc_geosd(name, value, geo_mean_nm),
                  .by = sample_hour_utc)  
    }
    
  }

  # rejoin with flags and other info
  flags_hourly_valid <- df |>
    filter(qc_outcome < 4) |>
    filter(sample_hour_utc %in% valid_hours$sample_hour_utc) |>
    select(site_number, site_code, sample_hour_utc, stp_factor, qc_outcome, flag, comment) |>
    summarise(site_number = first(site_number),
              site_code = first(site_code),
              stp_factor = mean(stp_factor, na.rm = TRUE),
              qc_outcome = max(qc_outcome),
              flag = recompose_flags(flag),
              comment =recompose_flags(comment),
              .by = sample_hour_utc)

  df_valid <- flags_hourly_valid |>
    left_join(select(valid_hours, sample_hour_utc, sample_count=valid), 
              by = "sample_hour_utc") |>
    left_join(hour_stats, by = "sample_hour_utc") |>
    mutate(number_concentration_stp_1_cm3 = number_concentration_1_cm3 * stp_factor,
           volume_concentration_stp_um3_cm3 = volume_concentration_um3_cm3 * stp_factor) |>
    left_join(hour_scans, by = "sample_hour_utc") |>
    mutate(flag = as.character(flag),
           comment = as.character(comment))

  # Need to convert to lists to convince yyjsonr that these are not arrays   
  # Add scans
  df_valid <- df_valid |>
    rowwise() |>
    mutate(concentration_json = write_atomic_json(mean_scan),
           .keep = "unused") |>
    ungroup()

  # If we were unable to calculate statistics for some hours, they need to be invalidated
  no_stats <- df_valid |>
    filter(is.na(mean_nm)) |>
    pull(sample_hour_utc)
  
  df_valid <- df_valid |>
    mutate(qc_outcome = if_else(sample_hour_utc %in% no_stats, 4, qc_outcome),
           flag = if_else(sample_hour_utc %in% no_stats, "659", flag),
           comment = if_else(sample_hour_utc %in% no_stats, "659-Unspecified sampling anomaly", comment))
  
  # Get the flags and associated data for the invalid time periods, which will be filled with nulls
  flags_hourly_invalid <- df |>
    filter(sample_hour_utc %in% invalid_hours$sample_hour_utc)
  
  if (nrow(flags_hourly_invalid) > 0) {
    flags_hourly_invalid <- flags_hourly_invalid |>
      select(site_number, site_code, sample_hour_utc, stp_factor, qc_outcome, flag, comment) |>
      summarise(site_number = first(site_number),
                site_code = first(site_code),
                stp_factor = mean(stp_factor, na.rm = TRUE),
                qc_outcome = max(qc_outcome),
                flag = recompose_flags(flag),
                comment = recompose_flags(comment),
                .by = sample_hour_utc) |>
      mutate(flag = if_else(qc_outcome < 4, "391", flag),
             comment = if_else(qc_outcome < 4, "391-Data completeness less than 50%", comment),
             qc_outcome = if_else(qc_outcome < 4, 9, qc_outcome))
    
    result <- bind_rows(df_valid, flags_hourly_invalid) |>
      arrange(sample_hour_utc) |>
      rename(sample_datetime_UTC=sample_hour_utc) |>
      relocate(sample_datetime_UTC, .after = site_code)
    
  } else {
    result <- df_valid |>
      arrange(sample_hour_utc) |>
      rename(sample_datetime_UTC=sample_hour_utc) |>
      relocate(sample_datetime_UTC, .after = site_code) 
  }

  # Confirm that the result has the same number of rows as first calculated
  if (nrow(result) != hourly_record_count) {
    stop(paste0("Number of hourly records returned (", nrow(result), 
               ") does not equal number of records input (", hourly_record_count, ")"))
  }
  
  # Duplicate check, just in case
  dups <- find_duplicates(result, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("SMPS data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }
  
  return(result)
  
  
}

smps_l2_native_from_files <- function(l1b_file, manual_qc_file, start_datetime = NULL) {

  df <- smps_l2_prepare_df(l1b_file, manual_qc_file, start_datetime)
  
  # strip invalid values
  df <- df |>
    mutate(across(median_nm:raw_concentration_json, 
                  ~if_else(qc_outcome >= 4, NA, .x)))

  
  # Duplicate check, just in case
  dups <- find_duplicates(df, c("site_code", "sample_datetime_UTC"))
  if (nrow(dups) > 0) {
    stop("SMPS data with duplicate records:\n",
         paste(dups$site_code, dups$sample_datetime_UTC, collapse = ", ")
    )
  }

  return(df)
}
