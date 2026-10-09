#' Quality Control for Activity Variables
#'
#' Performs QC on PedMeters and AllMeters.
#'
#' @param data Data frame.
#' @param config metabo_config object.
#' @param ped_col PedMeters column.
#' @param all_col AllMeters column.
#' @param subject_col Subject identifier.
#' @param datetime_col Datetime column.
#'
#' @return Data frame.
#'
#' @export

qc_activity <- function(
    data,
    config,
    ped_col = "PedMeters_M",
    all_col = "AllMeters_M",
    subject_col = "subject.id",
    datetime_col = "DateTime"
) {

  validate_config(config)

  req <- c(
    ped_col,
    all_col,
    subject_col,
    datetime_col
  )

  if (!check_columns(data, req)) {
    return(data)
  }

  min_ped_event <- config$min_ped_event
  min_all_event <- config$min_all_event

  max_ped_event <- config$max_ped_event
  max_all_event <- config$max_all_event

  data <- data |>

    dplyr::arrange(
      .data[[subject_col]],
      .data[[datetime_col]]
    ) |>

    dplyr::group_by(
      .data[[subject_col]]
    ) |>

    dplyr::mutate(

      PedMeters_corrected =
        fix_cumulative_resets(
          .data[[ped_col]]
        ),

      AllMeters_corrected =
        fix_cumulative_resets(
          .data[[all_col]]
        ),

      PedMeters_event =
        calculate_events(
          PedMeters_corrected
        ),

      AllMeters_event =
        calculate_events(
          AllMeters_corrected
        )

    ) |>

    dplyr::ungroup()

  ped_removed <-

    data$PedMeters_event <
    min_ped_event |

    data$PedMeters_event >
    max_ped_event

  ped_removed[is.na(ped_removed)] <- FALSE

  all_removed <-

    data$AllMeters_event <
    min_all_event |

    data$AllMeters_event >
    max_all_event

  all_removed[is.na(all_removed)] <- FALSE

  data$PedMeters_event[
    ped_removed
  ] <- NA

  data$AllMeters_event[
    all_removed
  ] <- NA

  data <- data |>

    dplyr::group_by(
      .data[[subject_col]]
    ) |>

    dplyr::mutate(

      PedMeters_QC =
        cumsum(
          tidyr::replace_na(
            PedMeters_event,
            0
          )
        ),

      AllMeters_QC =
        cumsum(
          tidyr::replace_na(
            AllMeters_event,
            0
          )
        )

    ) |>

    dplyr::ungroup()

  data <- append_qc_log(
    data,
    "PedMeters",
    ped_removed
  )

  data <- append_qc_log(
    data,
    "AllMeters",
    all_removed
  )

  data

}
