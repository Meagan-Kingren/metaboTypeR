#===========================================================
# QC Helper Functions for metaboTypeR
#===========================================================

#' Check Required Columns
#'
#' Verify that required columns exist in a dataframe.
#'
#' @param data A dataframe.
#' @param cols Character vector of required column names.
#'
#' @return TRUE if all columns exist, FALSE otherwise.
#'
#' @keywords internal

check_columns <- function(data, cols) {

  missing_cols <- setdiff(cols, names(data))

  if (length(missing_cols) > 0) {

    warning(
      paste(
        "Missing required columns:",
        paste(missing_cols, collapse = ", ")
      ),
      call. = FALSE
    )

    return(FALSE)
  }

  TRUE
}


#' Detect Cumulative Counter Resets
#'
#' Promethion counters occasionally reset to zero after
#' software interruptions or instrument restarts.
#'
#' This function reconstructs a continuous cumulative
#' variable from a reset-containing counter.
#'
#' @param x Numeric cumulative vector.
#'
#' @return Corrected cumulative vector.
#'
#' @keywords internal

fix_cumulative_resets <- function(x) {

  x <- as.numeric(x)

  if(length(x) <= 1) {
    return(x)
  }

  corrected <- x

  running_offset <- 0

  for(i in seq.int(2, length(x))) {

    if(
      !is.na(x[i]) &&
      !is.na(x[i - 1]) &&
      x[i] < x[i - 1]
    ) {

      running_offset <-
        running_offset + x[i - 1]

    }

    corrected[i] <-
      x[i] + running_offset

  }

  corrected

}



#' Calculate Event Values From Cumulative Data
#'
#' Converts cumulative Promethion measurements into
#' interval events.
#'
#' @param cumulative Numeric cumulative vector.
#'
#' @return Event vector.
#'
#' @keywords internal

calculate_events <- function(cumulative) {

  cumulative <- fix_cumulative_resets(cumulative)

  if(length(cumulative) == 0) {
    return(numeric())
  }

  events <- c(
    0,
    diff(cumulative)
  )

  events

}


#' Append QC Log Entry
#'
#' Store QC statistics as an attribute.
#'
#' @param data Dataframe.
#' @param variable Variable name.
#' @param removed Logical vector of removed rows.
#'
#' @return Dataframe containing updated qc_log attribute.
#'
#' @keywords internal

append_qc_log <- function(
    data,
    variable,
    removed
) {

  n_removed <- sum(removed, na.rm = TRUE)

  log_entry <-
    data.frame(
      variable = variable,
      rows_removed = n_removed,
      rows_total = length(removed),
      pct_removed =
        round(
          100 * n_removed /
            length(removed),
          2
        )
    )

  old_log <- attr(data, "qc_log")

  if(is.null(old_log)) {

    attr(data, "qc_log") <- log_entry

  } else {

    attr(data, "qc_log") <-
      rbind(old_log, log_entry)

  }

  data

}


#' Retrieve QC Log
#'
#' @param data QC-processed data.
#'
#' @return QC summary table.
#'
#' @export

get_qc_log <- function(data) {

  log <- attr(data, "qc_log")

  if(is.null(log)) {

    return(
      data.frame(
        message = "No QC log present."
      )
    )

  }

  log

}
