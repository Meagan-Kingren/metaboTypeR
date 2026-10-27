#' Merge Circadian and Time-Series Data
#'
#' Merge time-series Promethion data with
#' circadian summaries.
#'
#' @param ts_data Time-series dataset.
#' @param circadian_data Circadian summary dataset.
#' @param ts_id_col Subject identifier in TS data.
#' @param circadian_id_col Subject identifier in circadian data.
#' @param ts_day_col Day column in TS data.
#' @param circadian_day_col Day column in circadian data.
#' @param cycle_col Cycle variable.
#'
#' @return Data frame.
#'
#' @export

merge_circadian <- function(

  ts_data,

  circadian_data,

  ts_id_col = "subject.id",

  circadian_id_col = "Animal",

  ts_day_col = "exp.day_merge",

  circadian_day_col = "exp.day",

  cycle_col = "Cycle"

) {

  ts_data <-

    ts_data |>

    dplyr::rename(

      merge_id =
        dplyr::all_of(
          ts_id_col
        ),

      merge_day =
        dplyr::all_of(
          ts_day_col
        )

    )

  circadian_data <-

    circadian_data |>

    dplyr::rename(

      merge_id =
        dplyr::all_of(
          circadian_id_col
        ),

      merge_day =
        dplyr::all_of(
          circadian_day_col
        )

    )

  ts_data$merge_id <-

    as.character(
      ts_data$merge_id
    )

  circadian_data$merge_id <-

    as.character(
      circadian_data$merge_id
    )

  merged <-

    dplyr::left_join(

      ts_data,

      circadian_data,

      by = c(

        "merge_id",

        "merge_day",

        cycle_col

      )

    )

  n_unmatched <-

    sum(
      is.na(
        merged$Tot_EE
      )
    )

  attr(
    merged,
    "unmatched_rows"
  ) <-

    n_unmatched

  merged

}
