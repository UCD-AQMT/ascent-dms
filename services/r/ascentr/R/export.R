
# Some functions for exporting delivery files, ensuring proper formatting

export_acsm_l2_monthly <- function(site, start_date, end_date, site_files, out_folder, con) {
  
  # First process all of the data into a single data frame, then split by month for export
  df <- acsm_l2_from_files(site, site_files, con)
  start_dates <- seq.Date(as.Date(start_date), as.Date(end_date), by = "month")
  end_dates <- lubridate::rollforward(start_dates, roll_to_first = TRUE)
  end_string <- lubridate::rollforward(start_dates)

  one_month <- function(start_date, end_date, end_string) {
  
    df <- filter(df, sample_datetime_UTC >= start_date,
                 sample_datetime_UTC < end_date)
    if (nrow(df) == 0) {
      message("No data for this month: ", start_date)
      return()
    }
    m <- acsm_metadata(site, start_date, end_string, con, level = "2")
    fname <- glue::glue("ASCENT_ACSM_{site}_{start_date}_{end_string}_L2")
    export_zip(df, m, out_folder, fname)
  }
  
  params <- tibble(start_date = start_dates,
                   end_date = end_dates,
                   end_string = end_string)
  purrr::pwalk(params, one_month)
  
}

export_acsm_l2_native_monthly <- function(site, start_date, end_date, site_files, out_folder, con) {
  
  # First process all of the data into a single data frame, then split by month for export
  df <- acsm_l2_native_from_files(site, site_files, con)
  start_dates <- seq.Date(as.Date(start_date), as.Date(end_date), by = "month")
  end_dates <- lubridate::rollforward(start_dates, roll_to_first = TRUE)
  end_string <- lubridate::rollforward(start_dates)
  
  one_month <- function(start_date, end_date, end_string) {
    
    df <- filter(df, sample_datetime_UTC >= start_date,
                 sample_datetime_UTC < end_date)
    if (nrow(df) == 0) {
      message("No data for this month: ", start_date)
      return()
    }
    
    m <- acsm_metadata(site, start_date, end_string, con, level = "2N")
    fname <- glue::glue("ASCENT_ACSM_{site}_{start_date}_{end_string}_L2_native")
    export_zip(df, m, out_folder, fname)
  }
  
  params <- tibble(start_date = start_dates,
                   end_date = end_dates,
                   end_string = end_string)
  purrr::pwalk(params, one_month)
  
}

export_acsm_l3_monthly <- function(site, l2_file, out_folder, con) {
  
  df <- acsm_l3_from_files(site, l2_file)
  
  # Pull dates from data - not sure if this is the better way
  start_date <- strftime(min(df$sample_datetime_UTC), "%Y-%m-%d", tz = "UTC")
  end_date <- strftime(max(df$sample_datetime_UTC), "%Y-%m-%d", tz = "UTC")
  
  m <- acsm_metadata(site, start_date, end_date, con, level = "3")
  fname <- glue::glue("ASCENT_ACSM_{site}_{start_date}_{end_date}_L3")
  export_zip(df, m, out_folder, fname)
 
}


export_smps_l2_from_l1b <- function(l1b_zip, start_date, end_date, site, manual_qc_file, 
                                    level = "2", out_folder, con) {
  
  # Open L1b zip file
  Sys.sleep(1)
  temp_dir <- file.path(tempdir(), as.integer(Sys.time()))
  dir.create(temp_dir)
  zipfile <- unzip(l1b_zip, exdir = temp_dir)
  l1b_csv <- fs::dir_ls(temp_dir, glob = "*.csv")
  
  # Pass csv to smps_l2_from_files
  if (level == "2") {
    df <- smps_l2_from_files(l1b_csv, manual_qc_file, start_datetime = start_date)
    m <- smps_metadata(site, start_date, end_date, con = con, level = "2")
    fname <- glue::glue("ASCENT_SMPS_{site}_{start_date}_{end_date}_L2")
  } else if (level == "2N") {
    df <- smps_l2_native_from_files(l1b_csv, manual_qc_file, start_datetime = start_date)
    m <- smps_metadata(site, start_date, end_date, con = con, level = "2N")
    fname <- glue::glue("ASCENT_SMPS_{site}_{start_date}_{end_date}_L2_native")
  }
  export_zip(df, m, out_folder, fname)

}

export_ae33_l2_from_l1b <- function(l1b_zip, start_date, end_date, site, manual_qc_file, 
                                    level = "2", out_folder, con) {
  
  # Open L1b zip file
  Sys.sleep(1)
  temp_dir <- file.path(tempdir(), as.integer(Sys.time()))
  dir.create(temp_dir)
  zipfile <- unzip(l1b_zip, exdir = temp_dir)
  l1b_csv <- fs::dir_ls(temp_dir, glob = "*.csv")
  
  # Pass csv to ae33_l2_from_files
  if (level == "2") {
    df <- ae33_l2_from_files(l1b_csv, manual_qc_file, start_datetime = start_date)
    m <- ae33_metadata(site, start_date, end_date, con = con, level = "2")
    fname <- glue::glue("ASCENT_AE33_{site}_{start_date}_{end_date}_L2")
  } else if (level == "2N") {
    df <- ae33_l2_native_from_files(l1b_csv, manual_qc_file, start_datetime = start_date)
    m <- ae33_metadata(site, start_date, end_date, con = con, level = "2N")
    fname <- glue::glue("ASCENT_AE33_{site}_{start_date}_{end_date}_L2_native")
  }
  export_zip(df, m, out_folder, fname)
  
}

#' Export a monthly Level 1b delivery zip for a single instrument
#'
#' Builds Level 1b data and its metadata text for the calendar month
#' containing `month_date`, then writes a zip file (csv + metadata txt)
#' named `ASCENT_{instrument}_{site}_{start}_{end}_L1b.zip` into `folder`.
#'
#' @param site ASCENT site code
#' @param month_date A date within the month to export
#' @param instrument One of `"AE33"`, `"SMPS"`, `"Xact"`, or `"ACSM"`
#' @param folder Output folder for the exported zip file
#' @param con A database connection, as returned by [get_db_connection()]
#' @param influx_con An InfluxDB client, as returned by [get_flux_client()];
#'   required when `instrument` is `"AE33"`
#'
#' @returns Invisibly returns `NULL`; called for its side effect of writing
#'   a zip file to `folder`. Returns `NULL` (with a warning) if no data are
#'   available for the requested month
#' @export
#'
#' @examples
monthly_l1b <- function(site, month_date, instrument, folder, con, influx_con = NULL) {

  end_date <- lubridate::rollforward(as.Date(month_date))
  
  fname <- paste("ASCENT", instrument, site, strftime(month_date, format = "%Y%m%d"),
                 strftime(end_date, format = "%Y%m%d"), "L1b", sep = "_")
  
  if (instrument == "AE33") {
    if (is.null(influx_con)) {
      stop("influx_con must be provided to process AE33")
    }
    df <- ae33_l1b(site, month_date, end_date, influx_con, con)
    if (is.null(df)) {
      warning("No AE33 data for ", site, " ", month_date, " - ", end_date)
      return(NULL)
    }
    meta <- ae33_metadata(site, month_date, end_date, level = "1b", con = con)
  } else if (instrument == "SMPS") {
    df <- smps_l1b_df(site, month_date, end_date, con)
    if (is.null(df)) {
      warning("No SMPS data for ", site, " ", month_date, " - ", end_date)
      return(NULL)
    }
    meta <- smps_metadata(site, month_date, end_date, level = "1b", con = con)
  } else if (instrument == "Xact") {
    df <- xact_l1b(site, month_date, end_date, con)
    if (is.null(df)) {
      warning("No Xact data for ", site, " ", month_date, " - ", end_date)
      return(NULL)
    }
    meta <- xact_metadata(site, month_date, end_date, level = "1b", con = con)
  } else if (instrument == "ACSM") {
    result <- acsm_l1b(site, month_date, end_date, con)
    df <- result$df
    mdf <- result$mdf
    if (is.null(df)) {
      warning("No Xact data for ", site, " ", month_date, " - ", end_date)
      return(NULL)
    }
    meta <- acsm_metadata(site, month_date, end_date, level = "1b", con = con, metadata_fields = mdf)
  } else {
    stop("Cannot export instrument named ", instrument)
  }
  
  
  export_zip(df, meta, folder, fname)
  
}


#' Title
#'
#' @param df 
#' @param outfile 
#'
#' @returns
#' @export
#'
#' @examples
export_csv <- function(df, outfile) {
  
  # Convert all POSIX to formatted strings
  df <- format_dates(df)
  write.csv(df, outfile, na = "", row.names = FALSE)
  invisible(outfile)
  
}

export_zip <- function(df, meta, folder, fname) {

  Sys.sleep(1)
  temp_dir <- file.path(tempdir(), as.integer(Sys.time()))
  dir.create(temp_dir)
  txt_file <- file.path(temp_dir, paste0(fname, ".txt"))
  writeLines(meta, txt_file)
  csv_file <- file.path(temp_dir, paste0(fname, ".csv"))
  # Convert all POSIX to formatted strings
  df <- format_dates(df)
  write.csv(df, csv_file, na = "", row.names = FALSE)
  zip_file <- file.path(folder, paste0(fname, ".zip"))
  zip::zip(zipfile = zip_file, files = c(txt_file, csv_file), mode = "cherry-pick")
   
}


#' Title
#'
#' @param df 
#' @param meta 
#' @param fname 
#' @param temp_file 
#'
#' @returns
#' @export
#'
#' @examples
#' Read the data csv from a zip file created by [export_zip()]
#'
#' @param filename Path to a zip file containing one csv (data) and one txt
#'   (metadata) file
#'
#' @returns A data frame with the contents of the csv. Datetimes are returned
#'   as POSIXct (UTC). Character columns are treated as datetimes when every
#'   non-missing value matches `"YYYY-MM-DD HH:MM:SS"`.
open_zip <- function(filename) {

  contents <- zip::zip_list(filename)$filename
  csv_name <- contents[grepl("\\.csv$", contents, ignore.case = TRUE)]
  if (length(csv_name) != 1) {
    stop("Expected exactly one csv in ", filename, ", found ", length(csv_name))
  }
  temp_dir <- tempfile("open_zip_")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
  zip::unzip(filename, files = csv_name, exdir = temp_dir)
  df <- utils::read.csv(file.path(temp_dir, csv_name), na.strings = "",
                        check.names = FALSE)

  # Columns written by format_dates() match "%F %T"; convert them back
  is_datetime <- function(x) {
    if (!is.character(x)) return(FALSE)
    x <- x[!is.na(x)]
    length(x) > 0 && all(grepl("^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}$", x))
  }
  dt_cols <- vapply(df, is_datetime, logical(1))
  df[dt_cols] <- lapply(df[dt_cols], as.POSIXct, tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
  df

}

export_zip_shiny <- function(df, meta, fname, temp_file) {
  
  temp_dir <- file.path(tempdir(), as.integer(Sys.time()))
  dir.create(temp_dir)
  txt_file <- file.path(temp_dir, paste0(fname, ".txt"))
  writeLines(meta, txt_file)
  csv_file <- file.path(temp_dir, paste0(fname, ".csv"))
  # Convert all POSIX to formatted strings
  df <- format_dates(df)
  write.csv(df, csv_file, na = "", row.names = FALSE)
  zip::zip(
    zipfile = temp_file,
    files = c(txt_file, csv_file),
    mode = "cherry-pick"
  )
  
}

format_dates <- function(df) {
  mutate(df, across(where(lubridate::is.POSIXt), 
                    ~strftime(.x, format = "%F %T", tz = "UTC")))
}