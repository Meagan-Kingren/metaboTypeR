#' Align Experimental Timeline
#'
#' Create standardized experimental time variables.
#'
#' @param data Data frame.
#' @param start_time Experimental start time.
#' @param datetime_col Datetime column.
#'
#' @return Data frame.
#'
#' @export

align_experiment <- function(
    data,
    start_time,
    datetime_col = "DateTime"
) {

  if (!check_columns(
    data,
    datetime_col
  )) {
    return(data)
  }

  data <- data |>
    dplyr::filter(
      .data[[datetime_col]] >= start_time
    )

  data <- data |>
    dplyr::mutate(

      exp.hour =

        as.numeric(

          difftime(

            .data[[datetime_col]],

            start_time,

            units = "hours"

          )

        ),

      exp.day =

        floor(
          exp.hour / 24
        ) + 1,

      exp.min =

        exp.hour * 60

    )

  data

}
