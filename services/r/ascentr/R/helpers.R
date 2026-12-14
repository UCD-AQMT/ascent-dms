
# Given a column name, the data frame, and a data frame describing units, attach the units
# to the column
attach_units <- function(col, df, df_fields) {

  unit_str <- df_fields$unit[df_fields$param == col]
  vec <- pull(df, col)

  if (!is.na(unit_str) & unit_str != "" & !lubridate::is.POSIXct(vec)) {

    with_units <- units::set_units(vec, unit_str, mode = "standard")

    this_row <- df[,col]
    this_row[,1] <- with_units
    ret <- this_row

  } else {
    ret <- df[,col]
  }
  ret
}


# Given a column, return a unit suffix to append to the field name
get_unit_suffix <- function(x) {

  # if this is not a field with a units class, skip
  if (is(x, "units")) {

    u <- units(x)

    # Separate any compounds units with dashes (e.g., Pa-s)
    if (length(u$numerator) > 0 & length(u$denominator) > 0) {
      suffix <- paste0("_", paste(u$numerator, collapse = "-"), "_",
                       paste(u$denominator, collapse = "-"))
    } else if (length(u$numerator) > 0) {
      suffix <- paste0("_", paste(u$numerator, collapse = "-"))
    } else if (length(u$denominator) > 0) {
      suffix <- paste0("_1_", paste(u$denominator, collapse = "-"))
    } else {
      suffix <- ""
    }
  } else {
    suffix <- ""
  }
  return(suffix)

}

# given a column, return units text within parantheses for metadata
get_unit_paren <- function(x) {


  # if this is not a field with a units class, skip
  if (is(x, "units")) {

    u <- units(x)

    # Separate any compounds units with dashes (e.g., Pa-s)
    if (length(u$numerator) > 0 & length(u$denominator) > 0) {
      suffix <- paste0(" (", paste(u$numerator, collapse = "-"), "/",
                       paste(u$denominator, collapse = "-"), ")")
    } else if (length(u$numerator) > 0) {
      suffix <- paste0(" (", paste(u$numerator, collapse = "-"), ")")
    } else {
      suffix <- paste0(" (1/", paste(u$denominator, collapse = "-"), ")")
    }
  } else {
    suffix <- ""
  }
  return(suffix)

}

# Take all the flag/comment strings apart and put them back together with unique flags only
recompose_flags <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(NA)
  } else {
    y <- strsplit(x, ":", fixed = TRUE) |>
      purrr::list_c() |>
      unique() |>
      sort()
    if (length(y) > 1) {
      paste(y, collapse = ":")
    } else {
      return(y)
    }
  }
}

# Resolve composite manual flags (colon-separated) and apply the 111 override.
# Expects df to have `manual_flag` (character), `qc_outcome` (numeric), and
# `flag` (character) columns. `available_flags` must have `manual_flag` and
# `manual_qc_outcome` columns.
resolve_composite_flags <- function(df, available_flags) {
  df_manual_flagged <- filter(df, !is.na(manual_flag))
  df_manual_unflagged <- setdiff(df, df_manual_flagged)

  all_flags <- stringr::str_split(df_manual_flagged$manual_flag, pattern = ":")

  # Validate all flag values
  flags <- unique(unlist(all_flags))
  bad_flags <- any(!flags %in% available_flags$manual_flag)
  if (bad_flags) {
    bad <- flags[which(!flags %in% available_flags$manual_flag)]
    stop("Unexpected flag value(s): ", paste(bad, collapse = ", "))
  }

  # Resolve each flag set: 111 overrides all; otherwise take the max qc_outcome
  resolve_flags <- function(x) {
    if (length(x) == 1) {
      manual_flag <- x
      manual_qc_outcome <- available_flags$manual_qc_outcome[available_flags$manual_flag == x]
    } else {
      if (any(x == "111")) {
        manual_flag <- "111"
        manual_qc_outcome <- 1
      } else {
        manual_qc_outcome <- max(available_flags$manual_qc_outcome[available_flags$manual_flag %in% x])
        manual_flag <- paste0(sort(x), collapse = ":")
      }
    }
    data.frame(manual_flag, manual_qc_outcome)
  }

  flags_outcomes <- purrr::map(all_flags, resolve_flags) |>
    purrr::list_rbind()

  df_manual_flagged <- df_manual_flagged |>
    mutate(manual_flag = flags_outcomes$manual_flag,
           manual_qc_outcome = flags_outcomes$manual_qc_outcome)
  df_manual_unflagged <- df_manual_unflagged |>
    mutate(manual_qc_outcome = 1)

  # 111 is a manual override: reset qc_outcome to valid and clear the auto-QC flag
  bind_rows(df_manual_flagged, df_manual_unflagged) |>
    mutate(
      qc_outcome = if_else(!is.na(manual_flag) & manual_flag == "111", 1, qc_outcome),
      flag = if_else(!is.na(manual_flag) & manual_flag == "111", NA_character_, flag)
    )
}

# Coalesce manual and automated QC flags and comments
coalesce_flags <- function(df) {
  df |>
    mutate(final_flag = if_else(is.na(manual_flag), flag,
                              if_else(is.na(flag), manual_flag,
                                      paste(manual_flag, flag, sep = ":"))),
           final_qc_outcome = pmax(qc_outcome, manual_qc_outcome, na.rm = TRUE),
           final_comment = if_else(is.na(manual_comment), comment,
                                   if_else(is.na(comment), manual_comment,
                                           paste(manual_comment, comment, sep = " : ")))) |>
    select(-flag, -comment, -qc_outcome, -manual_flag, -manual_comment, -manual_qc_outcome) |>
    rename(flag=final_flag, qc_outcome=final_qc_outcome, comment=final_comment)

}

# taken from SO: https://stackoverflow.com/questions/13673894/suppress-nas-in-paste
clean_paste <- function(x, collapse) {
  paste(x[!is.na(x)], collapse = collapse)
}

clean_paste_sep <- function(x, sep) {
  paste(x[!is.na(x)], sep = sep)
}


#' find_duplicates
#'
#' Takes a data frame with potential duplicate records and finds them.
#' Duplicates are determined based on the key fields you provide.
#'
#' @param x data.frame A data frame with potential duplicates you want to check
#' @param keys Character vector of field names that will be used to determine if a record is duplicate
#'
#' @return data.frame The duplicate rows.  If empty, then you have no duplicates with the given keys.
#' @export
#'
#' @examples dups <- find_duplicates(df, c('AqsSiteId', 'POC', 'SampleStartDate', 'Parameter'))
find_duplicates <- function(x, keys) {
  dups <- x[duplicated(x[,keys]),]
}
