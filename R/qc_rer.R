#' Quality Control for RER
#'
#' Removes physiologically implausible RER values.
#'
#' @param data Data frame.
#' @param config metabo_config object.
#' @param rer_col RER column.
#'
#' @return Data frame.
#'
#' @export

qc_rer <- function(
    data,
    config,
    rer_col = "RER_M"
) {

  validate_config(config)

  if (!check_columns(
    data,
    rer_col
  )) {
    return(data)
  }

  min_rer <- config$rer_min
  max_rer <- config$rer_max

  removed <-
    data[[rer_col]] < min_rer |
    data[[rer_col]] > max_rer

  removed[is.na(removed)] <- FALSE

  data[[rer_col]][removed] <- NA

  append_qc_log(
    data,
    variable = "RER",
    removed = removed
  )

}
