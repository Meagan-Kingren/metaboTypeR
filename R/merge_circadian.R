#' Merge Circadian and Time-Series Data
#'
#' Merge Promethion time-series data with circadian
#' summary outputs.
#'
#' @param ts_data Time-series dataframe.
#' @param circadian_data Circadian summary dataframe.
#'
#' @return Merged dataframe.
#'
#' @export

merge_circadian <- function(
    ts_data,
    circadian_data
) {

  circadian_data <-

    circadian_data |>

    dplyr::rename(
      subject.id = Animal,
      exp.day = Day
    ) |>

    dplyr::mutate(

      exp.day = floor(exp.day)

    )

  dplyr::left_join(

    ts_data,

    circadian_data,

    by = c(
      "subject.id",
      "exp.day",
      "Cycle"
    )

  )

}
