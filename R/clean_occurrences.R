#' Clean the raw occurrence data
#'
#' Reads the raw occurrences CSV with every column as text, except columns
#' whose name contains "decimal" (the coordinates), which are numbers. Then:
#'
#' 1. Removes occurrences whose `status` is one of `remove_status`.
#'    Rows with a missing `status` are kept.
#' 2. Renames `date` to `Date` and converts it to a date. A missing day is
#'    set to the 1st of the month; a missing month is set to January. Dates
#'    in any other format are set to `NA` and reported in a warning. The
#'    `year`, `month` and `day` columns (as text, after filling) are kept.
#' 3. Writes province codes in full: codes (all capitals) starting with "O"
#'    become "Ontario", and those starting with "Q" become "Quebec".
#' 4. Removes duplicates: rows with the same coordinates and `Date` as an
#'    earlier row are removed, keeping the first.
#'
#' The number of rows is reported after reading, after the status filter,
#' and after removing duplicates.
#'
#' @param path Path to the raw CSV, relative to the project root.
#' @param remove_status Status values to remove.
#'
#' @return A tibble of the cleaned occurrences.
clean_occurrences <- function(
    path = "data-raw/occurrences.csv",
    remove_status = c("failed", "extirpated", "eradicated")
) {

  # Read every column as text
  occurrences <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character())
  )

  # Convert columns whose name contains "decimal" to numbers
  occurrences <- dplyr::mutate(
    occurrences,
    dplyr::across(
      dplyr::contains("decimal"),
      readr::parse_double
    )
  )

  # Count 1: rows read
  n_read <- nrow(occurrences)

  message(
    "clean_occurrences(): read ",
    n_read,
    " rows"
  )


  # Remove occurrences with an unwanted status (missing status is kept)
  occurrences <- dplyr::filter(
    occurrences,
    !status %in% remove_status
  )

  # Count 2: rows after the status filter
  n_status <- nrow(occurrences)

  message(
    "clean_occurrences(): removed ",
    n_read - n_status,
    " rows by status, ",
    n_status,
    " remain"
  )


  # Rename date to Date (kept as the original text)
  occurrences <- dplyr::rename(
    occurrences,
    Date = date
  )

  # Split Date into year, month and day (missing parts become NA)
  occurrences <- tidyr::separate_wider_delim(
    occurrences,
    cols = Date,
    delim = "-",
    names = c("year", "month", "day"),
    too_few = "align_start",
    too_many = "merge",
    cols_remove = FALSE
  )

  # Corrected month and day: missing month -> January, missing day -> 1st
  occurrences <- dplyr::mutate(
    occurrences,
    month_cor = dplyr::coalesce(month, "1"),
    day_cor = dplyr::coalesce(day, "1"),
    .after = day
  )

  # Corrected date, only for text in the format YYYY, YYYY-M or YYYY-M-D
  occurrences <- dplyr::mutate(
    occurrences,
    Date1 = dplyr::if_else(
      stringr::str_detect(Date, "^[0-9]{4}(-[0-9]{1,2}){0,2}$"),
      lubridate::ymd(
        stringr::str_c(year, month_cor, day_cor, sep = "-"),
        quiet = TRUE
      ),
      lubridate::NA_Date_
    ),
    .after = Date
  )

  # Report any dates that could not be handled (the rows are kept)
  unhandled <- dplyr::filter(
    occurrences,
    is.na(Date1)
  )

  if (nrow(unhandled) > 0) {
    warning(
      "clean_occurrences(): ",
      nrow(unhandled),
      " rows have a date that could not be handled: ",
      stringr::str_flatten(unique(unhandled$Date), collapse = ", ")
    )
  }


  # Write province codes in full (codes only, so "Ohio" is unchanged)
  occurrences <- dplyr::mutate(
    occurrences,
    state = dplyr::case_when(
      stringr::str_detect(state, "^O[A-Z]*$") ~ "Ontario",
      stringr::str_detect(state, "^Q[A-Z]*$") ~ "Quebec",
      .default = state
    )
  )


  # Remove rows with the same coordinates and date as an earlier row
  occurrences <- dplyr::distinct(
    occurrences,
    decimalLatitude,
    decimalLongitude,
    Date,
    .keep_all = TRUE
  )

  # Count 3: rows after removing duplicates
  n_distinct <- nrow(occurrences)

  message(
    "clean_occurrences(): removed ",
    n_status - n_distinct,
    " duplicate rows, ",
    n_distinct,
    " remain"
  )

  occurrences
}
