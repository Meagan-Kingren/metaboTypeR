#' Align Multiple Experimental Runs
#'
#' Align multiple Promethion runs to user-defined
#' experimental start times.
#'
#' Each run can have an independent experiment
#' start time corresponding to injury, surgery,
#' acclimation completion, or any other user-defined
#' biological reference point.
#'
#' @param data Combined Promethion dataset.
#' @param run_start Data frame containing:
#'   run_id and start_time.
#' @param datetime_col DateTime column.
#' @param run_col Run identifier column.
#'
#' @return Data frame containing:
#' \itemize{
#' \item exp.min
#' \item exp.hour
#' \item exp.day
#' }
#'
#' @export

align_experiment_runs <- function(

  data,

  run_start,

  datetime_col = "DateTime",

  run_col = "run_id"

) {

  # ------------------------------------------
  # Validate metadata
  # ------------------------------------------

  required_cols <- c(
    run_col,
    "start_time"
  )

  if(
    !all(
      required_cols %in%
      names(run_start)
    )
  ) {

    stop(
      "run_start must contain columns: run_id and start_time."
    )

  }

  # ------------------------------------------
  # Merge start times
  # ------------------------------------------

  data <-

    dplyr::left_join(

      data,

      run_start,

      by =
        stats::setNames(
          run_col,
          run_col
        )

    )

  # ------------------------------------------
  # Check missing run mappings
  # ------------------------------------------

  missing_runs <-

    data |>

    dplyr::filter(
      is.na(start_time)
    ) |>

    dplyr::distinct(
      .data[[run_col]]
    )

  if(
    nrow(missing_runs) > 0
  ) {

    stop(
      "One or more runs are missing start_time values."
    )

  }

  # ------------------------------------------
  # Parse Promethion timestamps
  # ------------------------------------------

  parsed_dates <-

    suppressWarnings(

      lubridate::parse_date_time(

        data[[datetime_col]],

        orders = c(

          # m/d/yy 14:30
          "mdy HM",

          # m/d/yy 14:30:15
          "mdy HMS",

          # 2023-06-28 18:28
          "ymd HM",

          # 2023-06-28 18:28:49
          "ymd HMS",

          # 2023/06/28 18:28
          "Y/m/d HM",

          # 2023/06/28 18:28:49
          "Y/m/d HMS"

        ),

        tz = "UTC"

      )

    )

  failed_datetimes <-

    sum(
      is.na(parsed_dates)
    )

  if(
    failed_datetimes > 0
  ) {

    warning(

      failed_datetimes,

      " DateTime values could not be parsed and were removed."

    )

  }

  data[[datetime_col]] <-

    parsed_dates

  # ------------------------------------------
  # Remove unusable rows
  # ------------------------------------------

  data <-

    data |>

    dplyr::filter(
      !is.na(
        .data[[datetime_col]]
      )
    )

  # ------------------------------------------
  # Parse run start times
  # ------------------------------------------

  data$start_time <-

    suppressWarnings(

      lubridate::ymd_hms(

        data$start_time,

        tz = "UTC"

      )

    )

  if(
    any(
      is.na(
        data$start_time
      )
    )
  ) {

    stop(
      "One or more start_time values could not be parsed."
    )

  }

  # ------------------------------------------
  # Construct alignment variables
  # ------------------------------------------

  data <-

    dplyr::mutate(

      data,

      exp.min =

        as.numeric(

          difftime(

            .data[[datetime_col]],

            start_time,

            units = "mins"

          )

        ),

      exp.hour =

        exp.min / 60,

      exp.day =

        floor(
          exp.hour / 24
        ) + 1

    )

  # ------------------------------------------
  # Save audit trail
  # ------------------------------------------

  attr(
    data,
    "failed_datetime_rows"
  ) <-

    failed_datetimes

  data

}
